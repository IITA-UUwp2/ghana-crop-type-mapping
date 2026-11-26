# Candidate inner support BEFORE selecting CV. No sampling, predictors or fits.
# Reproduce 06's inner rule: reuse other outer-fold labels and reapply full-group gap.
library(data.table)
library(sf)
library(ggplot2)
project_dir <- getwd()
tag <- "block_5000m_test_30pct_gap_250m_Seed_123_v1"
evidence_path <- file.path(project_dir,"data/interim",paste0("Development_CV_Design_Evidence_",tag,".rds"))
e <- readRDS(evidence_path)
stopifnot(identical(e$settings$allocation_population,"post_buffer_eligible_fields"))
split <- readRDS(e$split_path)
dev <- as.data.table(split$field_assignments)[partition=="development"]
fields <- st_read(file.path(project_dir,"data/raw/CropLabels_QC/CropLabels_QC_Extraction_Source.geojson"),quiet=TRUE)
ids <- e$comparison$design_id
stopifnot(all(ids %in% names(e$designs)))
geom <- st_transform(fields[match(dev$sample_id,fields$sample_id),],e$designs[[ids[1]]]$settings$spatial_crs)
groups <- aggregate(geom["geometry"],by=list(location_group=dev$location_group),FUN=st_union)
maximum_gap <- max(e$comparison$separation_m)
near <- st_intersects(st_buffer(st_geometry(groups),maximum_gap*1.01+1),st_geometry(groups))
pairs <- rbindlist(lapply(seq_along(near),function(i) {
  j<-near[[i]]; j<-j[j>i]; data.table(first=rep.int(i,length(j)),second=j)
}))
pairs[,distance_m:=as.numeric(st_distance(st_geometry(groups)[first],st_geometry(groups)[second],by_element=TRUE))]
pairs[,`:=`(group_1=groups$location_group[first],group_2=groups$location_group[second])]
classes <- sort(unique(dev$Classname))
buffers <- readRDS(e$buffer_diagnostics_path)
eligibility <- buffers$field_retention[
  buffer_m==e$settings$buffer_distances_m &
  coverage_threshold_pct==e$settings$coverage_thresholds_pct,
  .(sample_id,eligible_pixels)]
summary_list<-list(); support_list<-list(); membership_list<-list()
for(id in ids) {
  design <- e$designs[[id]]
  gap <- design$settings$train_validation_separation_m
  allocation <- e$allocations[[design$settings$allocation_id]]$assignment
  allocation <- merge(allocation,eligibility,by="sample_id",all.x=TRUE)
  stopifnot(!anyNA(allocation$eligible_pixels))
  for(outer in names(design$cv_runs)) {
    pool <- allocation[sample_id %in% design$cv_runs[[outer]]$training_sample_ids]
    labels <- sort(unique(pool$fold))
    stopifnot(length(labels)==design$settings$n_spatial_folds-1L)
    for(j in seq_along(labels)) {
      va <- pool[fold==labels[j]]; before <- pool[fold!=labels[j]]
      vg <- va$location_group
      crossing <- pairs[distance_m<=gap & xor(group_1 %in% vg,group_2 %in% vg)]
      excluded <- unique(c(crossing[!group_1 %in% vg,group_1],crossing[!group_2 %in% vg,group_2]))
      tr <- before[!location_group %in% excluded]
      stopifnot(!any(tr$sample_id %in% va$sample_id),!any(tr$location_group %in% va$location_group))
      support <- rbindlist(lapply(list(training=tr,validation=va),function(z) {
        counts <- z[,.(fields=.N,pixels=sum(eligible_pixels),location_groups=uniqueN(location_group),
                       occupied_blocks=uniqueN(block_id)),by=Classname]
        counts <- merge(data.table(Classname=classes),counts,by="Classname",all.x=TRUE)
        counts[is.na(fields),`:=`(fields=0L,pixels=0,location_groups=0L,occupied_blocks=0L)]
        counts
      }),idcol="role")
      key <- paste(id,outer,j)
      support[,`:=`(design_id=id,outer_round=as.integer(outer),inner_round=j)]
      support_list[[key]] <- support
      summary_list[[key]] <- data.table(design_id=id,gap_m=gap,
        block_size_m=design$settings$spatial_block_size_m,folds=design$settings$n_spatial_folds,
        outer_round=as.integer(outer),
        inner_round=j,validation_fold_label=labels[j],training_fields=nrow(tr),validation_fields=nrow(va),
        gap_excluded_fields=nrow(before)-nrow(tr),
        candidate_training_fields=nrow(before),
        candidate_training_pixels=sum(before$eligible_pixels),
        training_pixels=sum(tr$eligible_pixels),validation_pixels=sum(va$eligible_pixels),
        field_loss_pct=100*(nrow(before)-nrow(tr))/nrow(before),
        pixel_loss_pct=100*(sum(before$eligible_pixels)-sum(tr$eligible_pixels))/sum(before$eligible_pixels),
        minimum_training_class_fields=min(support[role=="training",fields]),
        minimum_validation_class_fields=min(support[role=="validation",fields]),
        missing_training_classes=sum(support[role=="training",fields]==0),
        missing_validation_classes=sum(support[role=="validation",fields]==0))
      membership_list[[key]]<-list(training=tr$sample_id,validation=va$sample_id)
    }
  }
  message("Checked inner splits: ",id)
}
summary <- rbindlist(summary_list); support <- rbindlist(support_list)
expected <- sum(e$comparison$folds*(e$comparison$folds-1L))
stopifnot(nrow(summary)==expected,uniqueN(summary$design_id)==nrow(e$comparison))
out <- file.path(project_dir,"output/development_cv",tag)
dir.create(out,recursive=TRUE,showWarnings=FALSE)
fwrite(summary,file.path(out,"Candidate_Inner_Split_Summary.csv"))
fwrite(support,file.path(out,"Candidate_Inner_Class_Support.csv"))
saveRDS(list(summary=summary,class_support=support,membership=membership_list,
  source_md5=tools::md5sum(evidence_path),status="field_support_only_no_sampling_or_models"),
  file.path(project_dir,"data/interim",paste0("Candidate_Inner_Split_Check_",tag,".rds")))
writeLines(c("# Candidate inner split check", "",
  paste(length(ids),"designs checked across all saved block sizes, fold counts and gaps;",expected,"inner splits."),
  "Reuse other outer fold labels after outer gap removal; apply inner gap to full inherited group footprints.",
  "These are field-support diagnostics before predictor completeness and training sampling, not model results.",
  "No automatic final selection. Temporal/spatio-temporal designs require separate checks.",
  "",capture.output(print(summary,nrows=Inf)),"", "## Cowpea support",
  capture.output(print(support[Classname=="Cowpea"],nrows=Inf))),
  file.path(out,"Candidate_Inner_Split_Check.md"))
comparison <- summary[,.(inner_splits=.N,
  minimum_training_class_fields=min(minimum_training_class_fields),
  minimum_validation_class_fields=min(minimum_validation_class_fields),
  missing_training_class_splits=sum(missing_training_classes>0),
  missing_validation_class_splits=sum(missing_validation_classes>0),
  mean_field_loss_pct=mean(field_loss_pct),sd_field_loss_pct=sd(field_loss_pct),
  mean_pixel_loss_pct=mean(pixel_loss_pct),sd_pixel_loss_pct=sd(pixel_loss_pct)),
  by=.(design_id,block_size_m,folds,gap_m)]
fwrite(comparison,file.path(out,"Candidate_Inner_Design_Comparison.csv"))
# Separate outer and inner panels; never pool their distributions as replicates.
outer <- copy(e$per_run)
outer[,`:=`(stage="Outer",gap_m=separation_m,
  field_loss_pct=100*embargo_fields/candidate_training_fields,
  pixel_loss_pct=100*embargo_pixels/candidate_training_pixels,
  minimum_training_class_fields=minimum_training_fields_per_class,
  minimum_validation_class_fields=minimum_validation_fields_per_class)]
inner <- copy(summary)[,stage:="Inner"]
metrics <- c("field_loss_pct","pixel_loss_pct","minimum_training_class_fields","minimum_validation_class_fields")
plot_data <- rbindlist(list(outer,inner),use.names=TRUE,fill=TRUE)
plot_data <- plot_data[,c("design_id","stage","block_size_m","folds","gap_m",metrics),with=FALSE]
for(n in metrics) set(plot_data,j=n,value=as.numeric(plot_data[[n]]))
long <- melt(plot_data,id.vars=c("design_id","stage","block_size_m","folds","gap_m"),
             measure.vars=metrics,variable.name="metric",value.name="value")
long[,block:=factor(block_size_m,levels=c(1000,2000,5000,10000),labels=c("1 km","2 km","5 km","10 km"))]
long[,metric:=factor(metric,levels=metrics,labels=c("Training fields excluded (%)","Training pixels excluded (%)",
  "Fewest training fields in any class","Fewest validation fields in any class"))]
long[,stage:=factor(stage,levels=c("Outer","Inner"))]
stats <- long[,.(mean=mean(value),sd=sd(value),observations=.N),by=.(stage,block,folds,gap_m,metric)]
fwrite(stats,file.path(out,"Outer_Inner_Plot_Mean_SD.csv"))
pdf(file.path(out,"All_Outer_Inner_Design_Boxplots.pdf"),width=15,height=10)
tryCatch({
  for(k in sort(unique(long$folds))) for(st in levels(long$stage)) {
    d<-long[folds==k & stage==st]; s<-stats[folds==k & stage==st]
    p<-ggplot(d,aes(factor(gap_m),value))+
      geom_boxplot(fill=if(st=="Outer") "#DFF0E4" else "#EEE6FA",width=.5,outlier.shape=NA)+
      geom_point(position=position_jitter(width=.06,height=0,seed=123),size=1.2,alpha=.65)+
      geom_errorbar(data=s,aes(x=factor(gap_m),ymin=mean-sd,ymax=mean+sd),
                    inherit.aes=FALSE,width=.16,colour="#B85025",linewidth=.6)+
      geom_point(data=s,aes(x=factor(gap_m),y=mean),inherit.aes=FALSE,shape=18,size=2.5,colour="#B85025")+
      facet_grid(metric~block,scales="free_y")+expand_limits(y=0)+theme_minimal(base_size=11)+
      labs(title=paste(st,"design diagnostics |",k,"outer folds"),
        subtitle="Boxes and dots: split observations. Orange diamonds and bars: mean +/- sample SD (not confidence intervals).",
        x="Separation gap (m)",y=NULL,
        caption="Saved post-buffer geographic designs; no model accuracy. Splits share fields and are dependent; SD is descriptive. Error bars can extend below zero.")
    print(p)
    ggsave(file.path(out,paste0(st,"_",k,"_Folds_All_Blocks_Gaps.png")),p,width=15,height=10,dpi=150)
  }
},finally=dev.off())
writeLines(c("# All-design outer/inner comparison", "",
  paste(length(ids),"designs;",expected,"inner splits. Every saved block size, fold count and gap included."),
  "PDF: separate outer and inner page for each fold count (8 pages). Columns are block sizes, x-axis is gap.",
  "Each point is a split-level quantity, not a class or an independent replicate.",
  "Orange diamond = mean; orange bar = mean +/- sample SD. Negative lower ends are descriptive arithmetic, not possible negative losses.",
  "Minimum class support is the smallest count among all 11 classes in each split. Zeros are retained and reported.",
  "Eligibility/pixel counts precede predictor completeness and sampling. This evaluates geographic designs, not temporal/spatio-temporal ones.",
  "No design is automatically selected. Read losses, class support, missing classes and computational workload together."),
  file.path(out,"All_Outer_Inner_Plots_README.md"))
print(comparison,nrows=Inf)
message("Candidate checks saved. No model fitted; no CV selection changed.")
