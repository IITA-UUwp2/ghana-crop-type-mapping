# Development partitions only. No predictors, sampling, tuning, model fits or test scoring.
library(data.table)
project_dir <- getwd()
tag <- "block_5000m_test_30pct_gap_250m_Seed_123_v1"
evidence_path <- file.path(project_dir,"data/interim",paste0("Development_CV_Design_Evidence_",tag,".rds"))
e <- readRDS(evidence_path)
if(is.null(e$selection$design_id)) stop("Record the reviewed spatial design first.")
cv_path <- file.path(project_dir,"data/interim",paste0("Development_CV_",tag,"_",e$selection$design_id,".rds"))
cv <- readRDS(cv_path)
buffers <- readRDS(cv$buffer_diagnostics_path)
split <- readRDS(e$split_path)
stopifnot(identical(cv$split_md5,tools::md5sum(e$split_path)),
          identical(cv$buffer_diagnostics_md5,tools::md5sum(cv$buffer_diagnostics_path)))
f <- copy(cv$field_fold_assignments)
retention <- buffers$field_retention[
  buffer_m==cv$settings$buffer_distance_m & coverage_threshold_pct==cv$settings$minimum_coverage_pct,
  .(sample_id,eligible_pixels)]
f <- merge(f,retention,by="sample_id",all.x=TRUE)
stopifnot(!anyNA(f$eligible_pixels),all(f$eligible_pixels>0),!anyDuplicated(f$sample_id),
  all(f$sample_id %in% split$field_assignments[partition=="development",sample_id]))
years <- sort(unique(f$Year)); classes <- sort(unique(f$Classname))
shared <- Reduce(intersect,lapply(years,function(y)unique(f[Year==y,Classname])))
runs <- list(); summaries <- list(); supports <- list()
add_partition <- function(id,type,tr,va,train_year=NA_integer_,validation_year=NA_integer_,outer_fold=NA_integer_,excluded=character()) {
  stopifnot(length(tr)>0,length(va)>0,!any(tr %in% va))
  training <- f[sample_id %in% tr]; validation <- f[sample_id %in% va]
  if(type!="spatial") stopifnot(all(training$Year==train_year),all(validation$Year==validation_year),train_year!=validation_year)
  if(type=="spatio_temporal") stopifnot(!any(training$spatial_group %in% validation$spatial_group),
    !any(training$fold==outer_fold),all(validation$fold==outer_fold))
  support <- rbindlist(lapply(list(training=training,validation=validation),function(z) {
    a <- z[,.(fields=.N,pixels=sum(eligible_pixels),location_groups=uniqueN(spatial_group)),by=Classname]
    a <- merge(data.table(Classname=classes),a,by="Classname",all.x=TRUE)
    a[is.na(fields),`:=`(fields=0L,pixels=0,location_groups=0L)]
    a
  }),idcol="role")
  tc <- unique(training$Classname); vc <- unique(validation$Classname)
  support[,`:=`(partition_id=id,evaluation_type=type,
    absent_from_training=!Classname %in% tc,shared_seven_class=Classname %in% shared)]
  runs[[id]] <<- list(evaluation_type=type,training_sample_ids=tr,validation_sample_ids=va,
    embargo_sample_ids=excluded,training_year=train_year,validation_year=validation_year,
    outer_fold=outer_fold,training_classes=sort(tc),validation_classes=sort(vc),
    validation_classes_unseen_in_training=setdiff(vc,tc),shared_classes=shared,
    tuning_policy="Use training partition and training year(s) only; spatial inner partitions with gap; recompute sampling/weights/preprocessing inside each fit.",
    tuning_partitions_ready=FALSE)
  summaries[[id]] <<- data.table(partition_id=id,evaluation_type=type,training_year=train_year,
    validation_year=validation_year,outer_fold=outer_fold,training_fields=nrow(training),
    validation_fields=nrow(validation),training_pixels=sum(training$eligible_pixels),
    validation_pixels=sum(validation$eligible_pixels),embargo_fields=length(excluded),
    training_classes=length(tc),validation_classes=length(vc),
    unseen_validation_classes=paste(setdiff(vc,tc),collapse="; "),
    missing_shared_training=paste(setdiff(shared,tc),collapse="; "),
    missing_shared_validation=paste(setdiff(shared,vc),collapse="; "))
  supports[[id]] <<- support
}
for(k in names(cv$cv_runs)) {
  z <- cv$cv_runs[[k]]
  add_partition(paste0("spatial_fold_",k),"spatial",z$training_sample_ids,z$validation_sample_ids,
    outer_fold=as.integer(k),excluded=z$embargo_sample_ids)
}
for(ty in years) for(vy in setdiff(years,ty)) {
  add_partition(paste0("temporal_",ty,"_to_",vy),"temporal",
    f[Year==ty,sample_id],f[Year==vy,sample_id],ty,vy)
  for(k in names(cv$cv_runs)) {
    z <- cv$cv_runs[[k]]
    # Reuse the SAME geographic exclusions as spatial development. They are
    # conservative: all-year validation footprints define the protected fold.
    add_partition(paste0("spatiotemporal_",ty,"_to_",vy,"_fold_",k),"spatio_temporal",
      f[Year==ty & sample_id %in% z$training_sample_ids,sample_id],
      f[Year==vy & sample_id %in% z$validation_sample_ids,sample_id],ty,vy,as.integer(k),
      f[Year==ty & sample_id %in% z$embargo_sample_ids,sample_id])
  }
}
summary <- rbindlist(summaries); support <- rbindlist(supports)
stopifnot(nrow(summary)==27L,length(shared)==7L)
out <- file.path(project_dir,"output/development_transfer",tag)
dir.create(out,recursive=TRUE,showWarnings=FALSE)
fwrite(summary,file.path(out,"Development_Transfer_Partition_Summary.csv"))
fwrite(support,file.path(out,"Development_Transfer_Class_Support.csv"))
year_support <- f[,.(fields=.N,pixels=sum(eligible_pixels)),by=.(Year,Classname)]
fwrite(year_support,file.path(out,"Development_Year_Class_Support.csv"))
dest <- file.path(project_dir,"data/interim",paste0("Development_Evaluation_Partitions_",tag,".rds"))
saveRDS(list(partitions=runs,summary=summary,class_support=support,shared_classes=shared,
  field_metadata=f,cv_path=cv_path,split_path=e$split_path,
  input_md5=tools::md5sum(c(cv_path,e$split_path,cv$buffer_diagnostics_path)),
  status="outer_partitions_defined_inner_tuning_and_sampling_not_yet_updated"),dest)
writeLines(c("# Development spatial and year-transfer partitions", "",
  "3 spatial partitions, 6 temporal directions, 18 spatio-temporal partitions. No model fitted.",
  "Temporal: train on one year; evaluate each other year separately; locations may recur.",
  "Spatio-temporal: same year pairs with held-out 10 km blocks / three fold labels / 250 m gap.",
  "Reuse full all-year geographic exclusions from selected spatial design. These can exclude more training fields than a target-year-only gap.",
  "Reserved geographic test fields never enter any of these partitions.",
  "Tune using the source year only. One temporal source-year model may serve both target years; target-year scores must not choose its parameters.",
  "Spatio-temporal source-year fits differ by outer fold; target years can share fits only when training IDs and tuning policy match.",
  paste("Shared seven classes:",paste(shared,collapse=", ")),
  "Full available-class view: keep unseen validation classes explicit; model cannot learn absent training labels.",
  "Shared-class view: restrict reference observations to these classes, retaining original predictions; other-class predictions remain errors.",
  "Even shared classes can be missing in a particular geographic fold; report support, not invented observations.",
  "CAUTION: these are outer partitions. Source-year-only inner feasibility, learner-compatible class handling, sampling and training integration remain to be implemented.",
  "Validation class support is never used to manufacture training samples. No sampling or learner is run here.",
  "",capture.output(print(summary,nrows=Inf))),file.path(out,"Development_Transfer_Partitions.md"))
print(summary[,.(partitions=.N),by=evaluation_type])
message("Saved development partitions: ",dest,". Do not train until inner/sampling integration is complete.")
