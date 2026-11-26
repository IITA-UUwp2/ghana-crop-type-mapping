# Spatial, temporal and spatio-temporal development. USER starts model fitting.
# Read docs/Model_Run_Guide.md before changing run_mode. Source from the project root.
# Every model fit gets its OWN training-only sampling, weights and preprocessing.
library(data.table)
library(sf)
library(mlr3)
library(mlr3learners)
library(ggplot2)
source(file.path(getwd(),"scripts/lib/Mlr3_Training_Engine.R"))
source(file.path(getwd(),"scripts/lib/Predictor_Cache.R"))

# ---------------- Editable settings ----------------
run_mode <- "check" # check: no fits; smoke: small debugging run; train: full experiment.
experiment_name <- "sentinel1" # sentinel2 / sentinel1_sentinel2 / sentinel1_sentinel2_embeddings
run_version <- "v1" # Use a new version if changing the budget or other scientific settings.
run_label <- paste0("nested_",experiment_name,"_",run_version)
term_evals <- 20L # Candidate configurations per learner/feature/budget/training pool.
smoke_term_evals <- 2L # Debugging only; smoke results are NOT final evidence.
learner_names <- c("random_forest","xgboost","svm_linear")
include_radial_svm <- FALSE # Compatibility flag; keep FALSE for this three-learner workflow.
experiment_names <- experiment_name # One predictor experiment at a time; all three learners.
learning_curve_experiments <- experiment_names # Used only if explicitly running learning_curve.
selected_class_budget <- 1000L # Same as completed embeddings benchmark; final-fit budget is separate.
weighting_modes <- c("inverse_frequency") # Agreed weighted class-budget comparisons.
random_seed <- 123L
# Threads INSIDE RF/XGBoost fits. Outer jobs remain sequential to limit memory.
available_cores <- as.integer(parallelly::availableCores())
n_threads <- max(1L,min(4L,available_cores-1L)) # Editable; this machine reports 12 cores.
prediction_batch_size <- 5000L
rf_num_trees <- 500L
multinom_maxit <- 3000L # Earlier 500-iteration fits failed to converge; not a guarantee.
resume_completed_cells <- TRUE # Fingerprints must match; no silent reuse.
save_visualizations <- TRUE
# Inner folds reuse the OTHER outer fold labels, NOT random pixels. With three
# outer folds there are two inner validation rounds per outer training pool.
# Gap comes from the selected CV settings. No automatic inner relaxation.

# ---------------- Pure preparation/evaluation helpers ----------------
allocate_budget <- function(counts,budget) {
  x<-copy(counts);setorder(x,sample_id)
  stopifnot(nrow(x)>0,budget>=nrow(x),budget<=sum(x$available_pixels))
  capacity<-x$available_pixels-1L;remaining<-budget-nrow(x)
  extra<-integer(nrow(x))
  if(remaining>0) {
    shares<-remaining*capacity/sum(capacity);extra<-as.integer(floor(shares))
    left<-as.integer(remaining-sum(extra))
    if(left>0) {
      order_rows<-order(-(shares-extra),x$sample_id)
      add<-order_rows[capacity[order_rows]>extra[order_rows]][seq_len(left)]
      extra[add]<-extra[add]+1L
    }
  }
  x[,allocated_pixels:=1L+extra]
  stopifnot(sum(x$allocated_pixels)==budget,all(x$allocated_pixels<=x$available_pixels))
  x
}
sample_inner_training <- function(raw,rows,classes,settings,seed) {
  pool<-raw[rows,.(observation_id,sample_id,Classname)]
  setorder(pool,Classname,sample_id,observation_id)
  counts<-pool[,.(pixels=.N,fields=uniqueN(sample_id)),by=Classname]
  if(!setequal(counts$Classname,classes)) stop("An inner training partition loses a class.")
  cap<-if(is.null(settings$fixed_class_cap)) max(min(counts$pixels),max(counts$fields)) else
    settings$fixed_class_cap
  if(cap<max(counts$fields)) stop("Configured cap cannot give every inner field a pixel.")
  set.seed(seed)
  allocations<-rbindlist(lapply(classes,function(label) {
    fc<-pool[Classname==label,.(available_pixels=.N),by=sample_id]
    a<-allocate_budget(fc,min(cap,counts[Classname==label,pixels]))
    a[,Classname:=label];a
  }))
  indices<-pool[,.(indices=list(.I)),by=sample_id]
  positions<-match(allocations$sample_id,indices$sample_id)
  chosen<-unlist(lapply(seq_len(nrow(allocations)),function(i) {
    choices<-indices$indices[[positions[i]]]
    choices[sample.int(length(choices),allocations$allocated_pixels[i],replace=FALSE)]
  }),use.names=FALSE)
  ids<-pool$observation_id[chosen]
  stopifnot(!anyDuplicated(ids),setequal(pool$sample_id,pool$sample_id[chosen]))
  list(rows=match(ids,raw$observation_id),allocations=allocations,cap=cap)
}
fit_preprocessing <- function(training,features,scale_features) {
  # Training ONLY. Drop all-missing/constant features, impute by training median,
  # and (where requested) centre/scale with training mean/SD after imputation.
  medians<-vapply(features,function(f) {
    z<-training[[f]];z<-z[is.finite(z)]
    if(length(z)) median(z) else NA_real_
  },numeric(1))
  available<-features[is.finite(medians)]
  if(!length(available)) stop("No finite training predictors.")
  x<-as.matrix(training[,available,with=FALSE]);storage.mode(x)<-"double"
  for(j in seq_along(available)) x[!is.finite(x[,j]),j]<-medians[available[j]]
  sds<-apply(x,2,sd)
  keep<-available[is.finite(sds)&sds>0]
  if(!length(keep)) stop("No nonconstant training predictors.")
  means<-if(scale_features) colMeans(x[,keep,drop=FALSE]) else setNames(rep(0,length(keep)),keep)
  scales<-if(scale_features) sds[keep] else setNames(rep(1,length(keep)),keep)
  list(features=keep,requested_features=features,medians=medians[keep],
       centres=means,scales=scales,scaled=scale_features,
       dropped_all_missing=setdiff(features,available),
       dropped_constant=setdiff(available,keep))
}
apply_preprocessing <- function(data,preprocessing) {
  x<-as.matrix(data[,preprocessing$features,with=FALSE]);storage.mode(x)<-"double"
  for(j in seq_along(preprocessing$features)) {
    x[!is.finite(x[,j]),j]<-preprocessing$medians[j]
  }
  x<-sweep(sweep(x,2,preprocessing$centres,"-"),2,preprocessing$scales,"/")
  stopifnot(all(is.finite(x)))
  as.data.frame(x,check.names=FALSE)
}
class_weights <- function(labels,classes,mode) {
  counts<-table(factor(labels,levels=classes))
  if(any(counts==0)) stop("Training partition lacks a target class.")
  weights<-if(mode=="inverse_frequency") length(labels)/(length(classes)*as.numeric(counts)) else
    rep(1,length(classes))
  setNames(weights,classes)
}
make_learner <- function(name,params,weights,mode,seed,settings) {
  learner<-switch(name,
    random_forest=lrn("classif.ranger",predict_type="prob",
      num.trees=settings$rf_num_trees,num.threads=settings$n_threads,
      oob.error=FALSE,seed=as.integer(seed)),
    xgboost=lrn("classif.xgboost",predict_type="prob",
      nthread=settings$n_threads,seed=as.integer(seed),verbosity=0),
    multinomial_logistic=lrn("classif.multinom",predict_type="prob",
      maxit=settings$multinom_maxit,MaxNWts=100000L,trace=FALSE),
    svm_linear=lrn("classif.svm",predict_type="prob",type="C-classification",kernel="linear",scale=FALSE),
    svm_radial=lrn("classif.svm",predict_type="prob",type="C-classification",kernel="radial",scale=FALSE),
    stop("Unknown learner: ",name))
  learner$param_set$values<-modifyList(learner$param_set$values,params)
  # RF uses cost-sensitive splitting; SVM uses class-specific penalties.
  # Do NOT pass RF task weights as well: these would alter bootstrap sampling.
  if(mode=="inverse_frequency" && name=="random_forest")
    learner$param_set$values$class.weights<-unname(weights)
  if(mode=="inverse_frequency" && name %in% c("svm_linear","svm_radial"))
    learner$param_set$values$class.weights<-weights
  learner
}
fit_one <- function(raw,rows,features,learner_name,params,mode,classes,seed,settings) {
  training<-raw[rows]
  pp<-fit_preprocessing(training,features,
    learner_name %in% c("multinomial_logistic","svm_linear","svm_radial"))
  x<-as.data.table(apply_preprocessing(training,pp))
  x[,Classname:=factor(training$Classname,levels=classes)]
  weights<-class_weights(training$Classname,classes,mode)
  row_weighted<-mode=="inverse_frequency" && learner_name %in% c("xgboost","multinomial_logistic")
  if(row_weighted) x[,case_weight:=unname(weights[training$Classname])]
  task<-TaskClassif$new("training",backend=x,target="Classname")
  if(row_weighted) task$set_col_roles("case_weight",roles="weights_learner")
  stopifnot(setequal(task$feature_names,pp$features))
  learner<-make_learner(learner_name,params,weights,mode,seed,settings)
  set.seed(seed);learner$train(task)
  if(learner_name=="multinomial_logistic" && !is.null(learner$model$convergence) &&
     learner$model$convergence!=0) stop("Multinomial optimisation did not converge; increase maxit/review decay.")
  list(learner=learner,preprocessing=pp,class_weights=weights,classes=classes,
       learner_name=learner_name,weighting=mode,params=params)
}
predict_one <- function(fitted,raw,rows,batch_size) {
  probs<-matrix(NA_real_,nrow=length(rows),ncol=length(fitted$classes),
                dimnames=list(NULL,fitted$classes))
  for(start in seq.int(1L,length(rows),by=batch_size)) {
    part<-seq.int(start,min(start+batch_size-1L,length(rows)))
    if(!is.null(fitted$autotuner)) {
      x<-as.data.frame(raw[rows[part],fitted$features,with=FALSE])
      for(n in names(x)) x[[n]][!is.finite(x[[n]])]<-NA_real_
      p<-fitted$autotuner$predict_newdata(x)$prob
    } else {
      x<-apply_preprocessing(raw[rows[part]],fitted$preprocessing)
      p<-fitted$learner$predict_newdata(x)$prob
    }
    stopifnot(all(fitted$classes %in% colnames(p)))
    probs[part,]<-p[,fitted$classes,drop=FALSE]
  }
  stopifnot(all(is.finite(probs)),all(probs>=-1e-8),
            all(abs(rowSums(probs)-1)<1e-5))
  probs
}
prediction_tables <- function(raw,rows,probs,classes) {
  pixel<-copy(raw[rows,.(observation_id,sample_id,Year,reference_class=Classname)])
  pixel[,predicted_class:=classes[max.col(probs,ties.method="first")]]
  pixel[,confidence:=apply(probs,1,max)]
  prob_names<-paste0("prob_",seq_along(classes))
  pixel[, (prob_names):=as.data.table(probs)]
  stopifnot(all(pixel[,uniqueN(reference_class),by=sample_id]$V1==1))
  field<-pixel[,c(list(Year=first(Year),reference_class=first(reference_class),
                      pixel_count=.N),lapply(.SD,mean)),
    by=sample_id,.SDcols=prob_names]
  field_probs<-as.matrix(field[,..prob_names])
  field[,predicted_class:=classes[max.col(field_probs,ties.method="first")]]
  field[,confidence:=apply(field_probs,1,max)]
  list(pixel=pixel,field=field,probability_columns=setNames(prob_names,classes))
}
metrics_from_confusion <- function(cm) {
  tp<-diag(cm);reference<-rowSums(cm);predicted<-colSums(cm)
  pa<-ifelse(reference>0,tp/reference,NA_real_)
  ua<-ifelse(predicted>0,tp/predicted,NA_real_)
  f1<-ifelse(reference+predicted>0,2*tp/(reference+predicted),NA_real_)
  list(confusion=cm,accuracy=sum(tp)/sum(cm),macro_f1=mean(f1,na.rm=TRUE),
       balanced_accuracy=mean(pa,na.rm=TRUE),
       per_class=data.table(Classname=rownames(cm),reference_records=reference,
         predicted_records=predicted,correct_records=tp,
         producer_accuracy=pa,user_accuracy=ua,f1=f1))
}
score_predictions <- function(predictions,classes) metrics_from_confusion(
  table(factor(predictions$reference_class,levels=classes),
        factor(predictions$predicted_class,levels=classes),
        dnn=c("Reference","Predicted")))
draw_parameters <- function(learner,n,seed) {
  set.seed(seed)
  # First configuration is a reproducible baseline; others are random draws.
  out<-lapply(seq_len(n),function(i) switch(learner,
    random_forest=list(mtry.ratio=if(i==1) .5 else runif(1,.1,1),
      min.node.size=if(i==1) 5L else sample(c(1L,3L,5L,10L,20L),1),
      sample.fraction=if(i==1) .8 else runif(1,.6,1)),
    xgboost=list(eta=if(i==1) .05 else exp(runif(1,log(.01),log(.2))),
      max_depth=if(i==1) 4L else sample(2:8,1),
      min_child_weight=if(i==1) 1 else runif(1,1,10),
      subsample=if(i==1) .8 else runif(1,.6,1),
      colsample_bytree=if(i==1) .8 else runif(1,.6,1),
      nrounds=if(i==1) 250L else sample(c(100L,250L,500L),1)),
    multinomial_logistic=list(decay=if(i==1) .01 else exp(runif(1,log(1e-6),log(1)))),
    svm_linear=list(cost=if(i==1) 1 else exp(runif(1,log(.01),log(100)))),
    svm_radial=list(cost=if(i==1) 1 else exp(runif(1,log(.01),log(100))),
      gamma=if(i==1) .01 else exp(runif(1,log(1e-4),log(1)))),stop("Unknown learner")))
  out
}

# ---------------- Visual evidence (never fits models) ----------------
write_design_plots <- function(model,source_fields,cv,inner,directory) {
  fields<-source_fields[match(model$field_metadata$sample_id,source_fields$sample_id),]
  xy<-st_coordinates(st_point_on_surface(st_geometry(st_transform(fields,cv$settings$spatial_crs))))
  points<-copy(model$field_metadata)
  points[,`:=`(easting_km=xy[,1]/1000,northing_km=xy[,2]/1000)]
  p<-ggplot(points,aes(easting_km,northing_km,color=factor(outer_fold)))+
    geom_point(size=.8,alpha=.75)+coord_equal()+theme_bw()+
    labs(title="Eligible development fields assigned to outer folds",
      subtitle="One representative point per field; final test and gap-excluded fields absent",
      x="Projected easting (km)",y="Projected northing (km)",color="Outer fold")
  counts<-points[,.(fields=.N),by=.(Classname,outer_fold)]
  q<-ggplot(counts,aes(Classname,fields,fill=factor(outer_fold)))+
    geom_col(position="dodge")+coord_flip()+theme_bw()+
    labs(title="Eligible development fields by class and outer fold",fill="Outer fold",x=NULL)
  u<-ggplot(inner$class_support,aes(Classname,fields,fill=role))+
    geom_col(position="dodge")+coord_flip()+facet_grid(outer_fold~inner_round)+theme_bw()+
    labs(title="Inner spatial splits: class support",subtitle="Training is sampled; validation is unsampled",
      x=NULL,y="Fields",fill="Role")
  grDevices::pdf(file.path(directory,"Design_Diagnostics.pdf"),width=12,height=9)
  tryCatch({print(p);print(q);print(u)},finally=grDevices::dev.off())
  ggsave(file.path(directory,"Outer_Fold_Field_Map.png"),p,width=8,height=10,dpi=180)
}
confusion_plot <- function(cm,title) {
  x<-as.data.table(as.table(cm));setnames(x,c("Reference","Predicted","records"))
  x[,row_pct:=if(sum(records)>0)100*records/sum(records) else NA_real_,by=Reference]
  x[,Reference:=factor(Reference,levels=rev(rownames(cm)))]
  x[,label:=ifelse(is.na(row_pct),paste0(records,"\nNA"),sprintf("%d\n%.1f%%",records,row_pct))]
  ggplot(x,aes(Predicted,Reference,fill=row_pct))+geom_tile(color="white")+
    geom_text(aes(label=label),size=2.3)+
    scale_fill_gradient(low="#f7fcf5",high="#238b45",limits=c(0,100),na.value="grey90")+
    theme_bw()+theme(axis.text.x=element_text(angle=45,hjust=1),plot.title=element_text(size=11))+
    labs(title=title,subtitle="Cell labels: records and reference-row percentage",fill="Row %")
}
write_result_plots <- function(scores,summary,pooled,cell_paths,directory,mode) {
  label<-if(mode=="smoke") "SMOKE TEST ONLY" else "Spatial development evaluation"
  grDevices::pdf(file.path(directory,"Benchmark_Plots.pdf"),width=13,height=8)
  tryCatch({
    for(scope in c("field","pixel")) for(metric in c("macro_f1","accuracy")) {
      x<-copy(summary[level==scope]);x[,mean_score:=get(paste0("mean_",metric))]
      x[,sd_score:=get(paste0("sd_",metric))]
      dots<-copy(scores[level==scope]);dots[,score:=get(metric)]
      p<-ggplot(x,aes(learner,mean_score,color=weighting,group=weighting))+
        geom_point(position=position_dodge(width=.45),size=2.3)+
        geom_errorbar(aes(ymin=pmax(0,mean_score-sd_score),ymax=pmin(1,mean_score+sd_score)),
          position=position_dodge(width=.45),width=.15,na.rm=TRUE)+
        geom_point(data=dots,aes(y=score),position=position_jitterdodge(
          jitter.width=.08,dodge.width=.45,seed=123),alpha=.35,size=1.3)+
        facet_wrap(~experiment)+coord_cartesian(ylim=c(0,1))+theme_bw()+
        theme(axis.text.x=element_text(angle=35,hjust=1))+
        labs(title=paste(label,scope,metric,sep=" — "),
          subtitle="Large points: mean; small points: outer rounds; bars: ±1 SD, not confidence intervals",
          x="Learner",y=metric,color="Weighting")
      print(p)
      if(scope=="field" && metric=="macro_f1")
        ggsave(file.path(directory,"Field_Macro_F1_Comparison.png"),p,width=13,height=8,dpi=180)
    }
  },finally=grDevices::dev.off())
  grDevices::pdf(file.path(directory,"Confusion_Matrices_Pooled.pdf"),width=12,height=9)
  tryCatch({for(key in names(pooled)) print(confusion_plot(pooled[[key]]$confusion,
    paste(label,"pooled out-of-fold",gsub("__"," / ",key),sep="\n")))},
    finally=grDevices::dev.off())
  grDevices::pdf(file.path(directory,"Confusion_Matrices_By_Fold.pdf"),width=12,height=9)
  tryCatch({for(path in cell_paths) {
    cell<-readRDS(path)
    for(scope in c("field","pixel")) print(confusion_plot(cell$metrics[[scope]]$confusion,
      paste(label,paste("Outer fold",cell$outer_fold,scope),
        paste(cell$experiment,cell$learner,cell$weighting,sep=" / "),sep="\n")))
    rm(cell)
  }},finally=grDevices::dev.off())
  class_tables<-rbindlist(lapply(names(pooled),function(key) {
    ids<-strsplit(key,"__",fixed=TRUE)[[1]]
    x<-copy(pooled[[key]]$per_class)
    x[,`:=`(experiment=ids[1],learner=ids[2],weighting=ids[3],level=ids[4])];x
  }))
  grDevices::pdf(file.path(directory,"Class_F1_Comparison.pdf"),width=13,height=9)
  tryCatch({for(scope in unique(class_tables$level)) for(experiment_id in unique(class_tables$experiment)) {
    x<-class_tables[level==scope & experiment==experiment_id]
    p<-ggplot(x,aes(learner,f1,color=weighting,group=weighting))+
      geom_point(position=position_dodge(width=.4),size=2)+facet_wrap(~Classname)+
      coord_cartesian(ylim=c(0,1))+theme_bw()+theme(axis.text.x=element_text(angle=45,hjust=1))+
      labs(title=paste(label,"pooled class F1",scope,experiment_id,sep=" — "),
        x="Learner",y="Class F1",color="Weighting")
    print(p)
  }},finally=grDevices::dev.off())
}

# ---------------- Spatial inner design: full footprints, training only ----------------
build_inner_design <- function(model,cv,split,source_fields,seed) {
  dev<-split$field_assignments[partition=="development"]
  geom<-source_fields[match(dev$sample_id,source_fields$sample_id),]
  stopifnot(!anyNA(geom$sample_id))
  geom<-st_transform(geom,cv$settings$spatial_crs)
  groups<-aggregate(geom["geometry"],by=list(location_group=dev$location_group),FUN=st_union)
  gap<-cv$settings$train_validation_separation_m
  near<-st_intersects(st_buffer(st_geometry(groups),gap*1.01+1),st_geometry(groups))
  pairs<-rbindlist(lapply(seq_along(near),function(i) {
    j<-near[[i]];j<-j[j>i]
    data.table(first=rep.int(i,length(j)),second=j)
  }))
  if(nrow(pairs)) {
    pairs[,distance_m:=NA_real_]
    for(start in seq.int(1L,nrow(pairs),by=10000L)) {
      ii<-seq.int(start,min(start+9999L,nrow(pairs)))
      dd<-as.numeric(st_distance(st_geometry(groups)[pairs$first[ii]],
        st_geometry(groups)[pairs$second[ii]],by_element=TRUE))
      set(pairs,ii,"distance_m",dd)
    }
    pairs<-pairs[distance_m<=gap]
  } else pairs[,distance_m:=numeric()]
  pairs[,`:=`(group_1=groups$location_group[first],group_2=groups$location_group[second])]
  all_classes<-sort(unique(model$raw_predictors$Classname))
  result<-list();summary<-list();support<-list()
  for(outer_name in names(model$cv_runs)) {
    outer<-model$cv_runs[[outer_name]]
    pool<-model$raw_predictors[outer$training_candidate_rows,
      .(sample_id,Classname,observation_id)]
    metadata<-model$field_metadata[sample_id %in% pool$sample_id]
    labels<-sort(unique(metadata$outer_fold))
    if(length(labels)<2) stop("Insufficient geographic inner partitions.")
    inner<-list()
    for(j in seq_along(labels)) {
      val_meta<-metadata[outer_fold==labels[j]]
      train_meta<-metadata[outer_fold!=labels[j]]
      vg<-unique(val_meta$location_group)
      crossing<-pairs[xor(group_1 %in% vg,group_2 %in% vg)]
      excluded<-unique(c(crossing[!group_1 %in% vg,group_1],crossing[!group_2 %in% vg,group_2]))
      train_meta<-train_meta[!location_group %in% excluded]
      tr<-model$raw_predictors[sample_id %in% train_meta$sample_id,which=TRUE]
      va<-model$raw_predictors[sample_id %in% val_meta$sample_id,which=TRUE]
      stopifnot(!any(tr %in% va),all(tr %in% outer$training_candidate_rows),
        all(va %in% outer$training_candidate_rows),
        !any(train_meta$location_group %in% val_meta$location_group),
        !any(crossing[(group_1 %in% train_meta$location_group)|
                     (group_2 %in% train_meta$location_group),distance_m<=gap]))
      if(!setequal(model$raw_predictors$Classname[tr],all_classes)||
         !setequal(model$raw_predictors$Classname[va],all_classes))
        stop("Inner split loses a class in outer round ",outer_name,"; review inner spatial design.")
      sampled<-sample_inner_training(model$raw_predictors,tr,all_classes,model$settings,
        seed+100L*as.integer(outer_name)+j)
      inner[[as.character(j)]]<-list(training_candidate_rows=tr,
        sampled_training_rows=sampled$rows,validation_rows=va,
        field_allocations=sampled$allocations,class_cap=sampled$cap,
        validation_outer_fold_label=labels[j])
      key<-paste(outer_name,j)
      summary[[key]]<-data.table(outer_fold=as.integer(outer_name),inner_round=j,
        validation_outer_fold_label=labels[j],training_fields=nrow(train_meta),
        validation_fields=nrow(val_meta),training_candidate_pixels=length(tr),
        sampled_training_pixels=length(sampled$rows),validation_pixels=length(va),
        gap_excluded_fields=nrow(metadata)-nrow(val_meta)-nrow(train_meta),class_cap=sampled$cap)
      support[[key]]<-rbindlist(lapply(list(training=sampled$rows,validation=va),
        function(rows)model$raw_predictors[rows,.(pixels=.N,fields=uniqueN(sample_id)),by=Classname]),
        idcol="role")[,`:=`(outer_fold=as.integer(outer_name),inner_round=j)]
    }
    vv<-unlist(lapply(inner,function(z)z$validation_rows),use.names=FALSE)
    stopifnot(!anyDuplicated(vv),setequal(vv,outer$training_candidate_rows))
    result[[outer_name]]<-inner
  }
  list(runs=result,summary=rbindlist(summary),class_support=rbindlist(support),gap_m=gap,
    rule="Other outer block allocations within outer-training pool; full-footprint gap; sample inner training only")
}

# ---------------- Native spatial and year-transfer development ----------------
source(file.path(getwd(),"scripts/lib/Development_Training_Workflow.R"))
evaluation_types <- c("spatial","temporal","spatio_temporal")
allow_unsupported_pools <- FALSE # Do not silently omit year directions.
save_pixel_predictions <- FALSE # Metrics/confusions and field predictions are saved.

main <- function() {
  stopifnot(run_mode %in% c("check","smoke","learning_curve","train"),
    all(learner_names %in% c("random_forest","xgboost","svm_linear")),
    !include_radial_svm,identical(weighting_modes,"inverse_frequency"),
    term_evals>=1L,smoke_term_evals>=1L,n_threads>=1L,
    all(evaluation_types %in% c("spatial","temporal","spatio_temporal")),
    grepl("^[A-Za-z0-9_-]+$",run_label))
  run_native_development(list(mode=run_mode,label=run_label,
    learners=learner_names,experiments=experiment_names,
    curve_experiments=learning_curve_experiments,selected_budget=selected_class_budget,
    evaluation_types=evaluation_types,allow_unsupported_pools=allow_unsupported_pools,
    term_evals=term_evals,smoke_evals=smoke_term_evals,seed=random_seed,
    threads=n_threads,rf_trees=rf_num_trees,
    prediction_batch_size=prediction_batch_size,
    save_pixel_predictions=save_pixel_predictions,plots=save_visualizations,
    resume=resume_completed_cells))
}
main()
