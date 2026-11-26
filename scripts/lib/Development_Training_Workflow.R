# Native mlr3 development workflow. Definitions only; the user runs Script 06.
build_pool_inner_partitions <- function(model,cv,split,source_fields) {
  dev<-as.data.table(split$field_assignments)[partition=="development"]
  geom<-sf::st_transform(source_fields[match(dev$sample_id,source_fields$sample_id),],cv$settings$spatial_crs)
  stopifnot(!anyNA(geom$sample_id))
  groups<-aggregate(geom["geometry"],by=list(location_group=dev$location_group),FUN=sf::st_union)
  gap<-cv$settings$train_validation_separation_m
  near<-sf::st_intersects(sf::st_buffer(sf::st_geometry(groups),gap*1.01+1),sf::st_geometry(groups))
  pairs<-rbindlist(lapply(seq_along(near),function(i) {
    j<-near[[i]];j<-j[j>i];data.table(first=rep.int(i,length(j)),second=j)
  }))
  if(nrow(pairs)) pairs[,distance_m:=as.numeric(sf::st_distance(
    sf::st_geometry(groups)[first],sf::st_geometry(groups)[second],by_element=TRUE))]
  else pairs[,distance_m:=numeric()]
  pairs<-pairs[distance_m<=gap]
  pairs[,`:=`(group_1=groups$location_group[first],group_2=groups$location_group[second])]
  result<-list();summaries<-list();supports<-list()
  raw<-model$raw_predictors
  for(pool_id in names(model$training_pools)) {
    p<-model$training_pools[[pool_id]]
    rows<-p$training_candidate_rows
    meta<-model$field_metadata[sample_id %in% raw$sample_id[rows]]
    labels<-sort(unique(meta$outer_fold));splits<-list()
    for(j in seq_along(labels)) {
      va<-meta[outer_fold==labels[j]];before<-meta[outer_fold!=labels[j]]
      vg<-va$location_group
      crossing<-pairs[xor(group_1 %in% vg,group_2 %in% vg)]
      excluded<-unique(c(crossing[!group_1 %in% vg,group_1],crossing[!group_2 %in% vg,group_2]))
      tr<-before[!location_group %in% excluded]
      # Local task row positions, not global raw-table rows.
      train_positions<-which(raw$sample_id[rows] %in% tr$sample_id)
      val_positions<-which(raw$sample_id[rows] %in% va$sample_id)
      stopifnot(!any(train_positions %in% val_positions),
        !any(tr$location_group %in% va$location_group),!any(tr$block_id %in% va$block_id))
      if(length(unique(raw$Year[rows]))==1L && length(train_positions)>0 && length(val_positions)>0)
        stopifnot(setequal(raw$Year[rows[train_positions]],raw$Year[rows[val_positions]]))
      counts<-rbindlist(lapply(list(training=rows[train_positions],validation=rows[val_positions]),function(rr) {
        z<-raw[rr,.(fields=uniqueN(sample_id),pixels=.N),by=Classname]
        z<-merge(data.table(Classname=p$source_classes),z,by="Classname",all.x=TRUE)
        z[is.na(fields),`:=`(fields=0L,pixels=0L)];z
      }),idcol="role")
      counts[,`:=`(training_pool_id=pool_id,inner_round=j,validation_fold_label=labels[j])]
      key<-paste(pool_id,j)
      supports[[key]]<-counts
      summaries[[key]]<-data.table(training_pool_id=pool_id,inner_round=j,
        validation_fold_label=labels[j],training_fields=nrow(tr),validation_fields=nrow(va),
        training_pixels=length(train_positions),validation_pixels=length(val_positions),
        gap_excluded_fields=nrow(before)-nrow(tr),
        minimum_training_class_fields=min(counts[role=="training",fields]),
        minimum_validation_class_fields=min(counts[role=="validation",fields]),
        missing_training_classes=sum(counts[role=="training",fields]==0),
        missing_validation_classes=sum(counts[role=="validation",fields]==0),
        observed_training_classes=sum(counts[role=="training",fields]>0))
      splits[[as.character(j)]]<-list(train=train_positions,validation=val_positions)
    }
    ss<-rbindlist(summaries)[training_pool_id==pool_id]
    usable<-length(labels)>=2L && nrow(ss)>0 &&
      all(ss$training_pixels>0 & ss$validation_pixels>0 & ss$observed_training_classes>=2L)
    incomplete<-any(ss$missing_training_classes>0 | ss$missing_validation_classes>0)
    result[[pool_id]]<-list(splits=splits,usable=usable,
      reason=if(!usable) "empty_inner_partition_or_fewer_than_two_training_classes" else
        if(incomplete) "ready_with_missing_inner_classes_reported" else "ready",
      source_years=sort(unique(raw$Year[rows])))
  }
  list(pools=result,summary=rbindlist(summaries),class_support=rbindlist(supports),gap_m=gap)
}

transfer_prediction_tables <- function(raw,rows,prob) {
  classes<-colnames(prob)
  stopifnot(nrow(prob)==length(rows),all(is.finite(prob)),all(abs(rowSums(prob)-1)<1e-5))
  pixel<-raw[rows,.(observation_id,sample_id,Year,reference_class=Classname)]
  pixel[,predicted_class:=classes[max.col(prob,ties.method="first")]]
  prob_names<-paste0("prob_",seq_along(classes))
  temp<-cbind(pixel,as.data.table(prob));setnames(temp,classes,prob_names)
  stopifnot(all(temp[,uniqueN(reference_class),by=sample_id]$V1==1L))
  field<-temp[,c(list(Year=Year[1],reference_class=reference_class[1],pixel_count=.N),lapply(.SD,mean)),
    by=sample_id,.SDcols=prob_names]
  field[,predicted_class:=classes[max.col(as.matrix(field[,prob_names,with=FALSE]),ties.method="first")]]
  list(pixel=pixel,field=field,probability_columns=setNames(prob_names,classes))
}
score_transfer_view <- function(predictions,universe,reference_classes) {
  d<-predictions[reference_class %in% reference_classes]
  stopifnot(all(d$reference_class %in% universe),all(d$predicted_class %in% universe))
  cm<-table(factor(d$reference_class,levels=universe),factor(d$predicted_class,levels=universe))
  stopifnot(sum(cm)==nrow(d)) # Never drop an unseen truth or out-of-view prediction.
  tp<-diag(cm);nr<-rowSums(cm);np<-colSums(cm)
  per<-data.table(Classname=universe,reference_records=as.integer(nr),predicted_records=as.integer(np),
    correct_records=as.integer(tp),producer_accuracy=ifelse(nr>0,tp/nr,NA_real_),
    user_accuracy=ifelse(np>0,tp/np,NA_real_),f1=ifelse(nr+np>0,2*tp/(nr+np),NA_real_))
  scored<-per[Classname %in% reference_classes & reference_records>0]
  list(confusion=cm,accuracy=if(nrow(d)) sum(tp)/nrow(d) else NA_real_,
    macro_f1=if(nrow(scored)) mean(scored$f1) else NA_real_,
    balanced_accuracy=if(nrow(scored)) mean(scored$producer_accuracy) else NA_real_,
    records=nrow(d),scored_classes=nrow(scored),per_class=per)
}
evaluate_pool_fit <- function(learner,model,run,features,universe,batch_size,save_pixel_predictions) {
  rows<-run$validation_rows;classes<-learner$model$classes
  prob<-matrix(NA_real_,nrow=length(rows),ncol=length(classes),dimnames=list(NULL,classes))
  for(start in seq.int(1L,length(rows),by=batch_size)) {
    ii<-seq.int(start,min(start+batch_size-1L,length(rows)))
    d<-as.data.frame(model$raw_predictors[rows[ii],features,with=FALSE])
    for(n in names(d)) d[[n]][!is.finite(d[[n]])]<-NA_real_
    pp<-learner$predict_newdata(d)$prob
    prob[ii,]<-pp[,classes,drop=FALSE]
  }
  tables<-transfer_prediction_tables(model$raw_predictors,rows,prob)
  metrics<-list()
  for(level in c("pixel","field")) for(view in c("full","shared_seven")) {
    refs<-if(view=="full") sort(unique(tables[[level]]$reference_class)) else run$shared_classes
    metrics[[paste(level,view,sep="__")]]<-score_transfer_view(tables[[level]],universe,refs)
  }
  list(metrics=metrics,field_predictions=tables$field,
    pixel_predictions=if(save_pixel_predictions) tables$pixel else NULL,
    probability_columns=tables$probability_columns,
    unseen_validation_classes=run$validation_classes_unseen_in_training)
}

write_development_reports <- function(fit_paths,evaluation_paths,directory,mode,make_plots=TRUE) {
  dir.create(directory,recursive=TRUE,showWarnings=FALSE)
  dir.create(file.path(directory,"evidence"),recursive=TRUE,showWarnings=FALSE)
  curves<-list();scores<-list();per_class<-list();cms<-list()
  for(path in fit_paths) {
    z<-readRDS(path)
    curves[[path]]<-data.table(training_pool_id=z$training_pool_id,experiment=z$experiment,learner=z$learner,
      budget_label=z$budget_label,class_budget=z$class_budget,training_pixels=length(z$training_observation_ids),
      inner_field_macro_f1=z$inner_field_macro_f1,elapsed_seconds=z$elapsed_seconds)
  }
  curve<-rbindlist(curves)
  curve[,curve_points:=.N,by=.(training_pool_id,experiment,learner)]
  for(path in evaluation_paths) {
    z<-readRDS(path)
    for(key in names(z$result$metrics)) {
      m<-z$result$metrics[[key]];parts<-strsplit(key,"__",fixed=TRUE)[[1]]
      row<-data.table(partition_id=z$partition_id,evaluation_type=z$evaluation_type,
        training_year=z$training_year,validation_year=z$validation_year,outer_fold=z$outer_fold,
        training_pool_id=z$training_pool_id,experiment=z$experiment,learner=z$learner,
        chosen_budget=z$chosen_budget,level=parts[1],view=parts[2],accuracy=m$accuracy,
        macro_f1=m$macro_f1,balanced_accuracy=m$balanced_accuracy,records=m$records,scored_classes=m$scored_classes)
      scores[[paste(path,key)]]<-row
      pc<-copy(m$per_class);pc[,`:=`(partition_id=z$partition_id,experiment=z$experiment,learner=z$learner,
        level=parts[1],view=parts[2],absent_from_training=Classname %in% z$result$unseen_validation_classes)]
      per_class[[paste(path,key)]]<-pc
      group<-paste(z$evaluation_type,z$training_year,z$validation_year,z$experiment,z$learner,key,sep="__")
      if(is.null(cms[[group]])) cms[[group]]<-m$confusion else cms[[group]]<-cms[[group]]+m$confusion
    }
  }
  score<-rbindlist(scores);pc<-rbindlist(per_class)
  benchmark<-score[,.(mean_macro_f1=mean(macro_f1),sd_macro_f1=sd(macro_f1),
    mean_accuracy=mean(accuracy),sd_accuracy=sd(accuracy),evaluation_partitions=.N),
    by=.(evaluation_type,training_year,validation_year,experiment,learner,level,view)]
  fwrite(curve,file.path(directory,"evidence","Learning_Curve_Inner_Scores.csv"))
  fwrite(curve[,.(training_pool_id,experiment,learner,budget_label,training_pixels,elapsed_seconds)],
    file.path(directory,"evidence","Fit_Timing.csv"))
  fwrite(score,file.path(directory,"evidence","Evaluation_Metrics.csv"))
  fwrite(pc,file.path(directory,"evidence","Class_Metrics.csv"))
  fwrite(benchmark,file.path(directory,"evidence","Benchmark_Comparison.csv"))
  saveRDS(list(curves=curve,metrics=score,per_class=pc,benchmark=benchmark,
    confusion=cms,fit_paths=fit_paths,evaluation_paths=evaluation_paths,run_mode=mode),file.path(directory,"Evaluation_Results.rds"))
  if(!make_plots) return(invisible(benchmark))
  prefix<-if(mode=="smoke") "SMOKE TEST ONLY | " else ""
  if(any(curve$curve_points>1L)) {
  pdf(file.path(directory,"evidence","Learning_Curves.pdf"),width=15,height=10)
  tryCatch(for(ex in unique(curve$experiment)) print(
    ggplot(curve[experiment==ex],aes(training_pixels,inner_field_macro_f1,colour=learner,group=learner))+
      geom_line(data=curve[experiment==ex & curve_points>1])+geom_point()+facet_wrap(~training_pool_id,scales="free_x",ncol=3)+theme_minimal()+
      labs(title=paste0(prefix,"Class-budget learning curves | ",ex),
        subtitle="X = actual outer-training sample size. Y = best mean inner field macro-F1. Outer/target-year scores never select the budget.",
        x="Selected training pixels",y="Inner field macro-F1")),finally=dev.off())
  }
  pdf(file.path(directory,"evidence","Performance_Overview.pdf"),width=15,height=9)
  tryCatch(for(v in c("full","shared_seven")) print(
    ggplot(score[level=="field" & view==v],aes(learner,macro_f1,colour=evaluation_type))+
      geom_point(position=position_jitter(width=.08,height=0,seed=123))+
      facet_grid(evaluation_type~experiment)+theme_minimal()+
      theme(axis.text.x=element_text(angle=35,hjust=1),legend.position="none")+
      labs(title=paste0(prefix,"Field performance | ",v),
        subtitle="Each point is a held-out development evaluation. Year directions are separate in the CSV; do not treat points as independent.",
        x=NULL,y="Field macro-F1")),finally=dev.off())
  pdf(file.path(directory,"evidence","Confusion_Matrices_All_Levels_And_Views.pdf"),width=10,height=9)
  tryCatch(for(key in names(cms)) {
    cm<-cms[[key]];d<-as.data.table(as.table(cm));setnames(d,c("Reference","Predicted","count"))
    d[,pct:=if(sum(count)>0)100*count/sum(count) else NA_real_,by=Reference]
    print(ggplot(d,aes(Predicted,Reference,fill=pct))+
      geom_tile(colour="white")+geom_text(aes(label=ifelse(count>0,paste0(count,"\n",round(pct),"%"),"")),size=2.4)+
      scale_fill_gradient(low="white",high="#205B75",na.value="#EEEEEE",limits=c(0,100))+
      theme_minimal()+theme(axis.text.x=element_text(angle=45,hjust=1))+
      labs(title=paste0(prefix,"Confusion counts and row percentages"),subtitle=key,fill="Row %"))
  },finally=dev.off())
  if(mode=="train" && length(fit_paths)==45L && length(evaluation_paths)==81L) {
    source(file.path(getwd(),"scripts/lib/Development_Result_Plots.R"))
    write_development_result_pdf(directory)
  }
  invisible(benchmark)
}

run_native_development <- function(config) {
  root<-getwd()
  review<-readRDS(file.path(root,"data/interim/Reference_Data_Review.rds"))
  split<-readRDS(review$final_split_path)
  tag<-tools::file_path_sans_ext(sub("^Development_Test_Split_All_Classes_","",basename(review$final_split_path)))
  evidence_path<-file.path(root,"data/interim",paste0("Development_CV_Design_Evidence_",tag,".rds"))
  evidence<-readRDS(evidence_path);id<-evidence$selection$design_id
  model_path<-file.path(root,"data/processed",paste0("Model_Data_",tag,"_",id,".rds"))
  if(!file.exists(model_path)) stop("Run updated 04 and 05 first: ",model_path)
  model<-read_prepared_model(model_path);cv<-readRDS(model$cv_path)
  stopifnot(identical(model$settings$sampling_policy,"class_budget_learning_curve"),
    length(model$training_pools)>0,length(model$evaluation_runs)>0,
    all(config$experiments %in% names(model$experiments)),
    all(config$curve_experiments %in% names(model$experiments)),
    config$mode %in% c("check","smoke","learning_curve","train"))
  if(config$mode=="learning_curve") config$experiments<-config$curve_experiments
  if(config$mode=="train" && is.null(config$selected_budget))
    stop("Review learning curves and set selected_class_budget before the five-experiment comparison.")
  hashes<-model$provenance$input_md5
  stopifnot(identical(unname(tools::md5sum(names(hashes))),unname(hashes)),
    all(model$raw_predictors$sample_id %in% split$field_assignments[partition=="development",sample_id]))
  source_path<-file.path(root,"data/raw/CropLabels_QC/CropLabels_QC_Extraction_Source.geojson")
  stopifnot(identical(unname(tools::md5sum(source_path)),unname(split$input_md5[1L])))
  directory<-file.path(root,"output/6.development_models",config$label)
  dir.create(directory,recursive=TRUE,showWarnings=FALSE)
  # Cache geometry diagnostics by the actual allocation/eligibility and settings.
  signature<-list(metadata=model$field_metadata,rows=lapply(model$training_pools,function(p)p$training_candidate_rows),
    source_md5=tools::md5sum(source_path),settings=cv$settings,
    inner_rule_md5=digest::digest(deparse(body(build_pool_inner_partitions)),algo="md5"))
  inner_path<-file.path(root,"data/interim",paste0("Training_Pool_Inner_",digest::digest(signature,algo="md5"),".rds"))
  if(file.exists(inner_path)) inner<-readRDS(inner_path) else {
    message("Preparing training-only spatial inner partitions; no model fits...")
    inner<-build_pool_inner_partitions(model,cv,split,sf::st_read(source_path,quiet=TRUE))
    saveRDS(inner,inner_path)
  }
  pool_summary<-rbindlist(lapply(names(inner$pools),function(pid) {
    p<-inner$pools[[pid]]
    data.table(training_pool_id=pid,source_years=paste(p$source_years,collapse=","),
      inner_rounds=length(p$splits),usable=p$usable,reason=p$reason)
  }))
  preflight_dir<-file.path(directory,config$mode,"evidence","preflight")
  dir.create(preflight_dir,recursive=TRUE,showWarnings=FALSE)
  fwrite(inner$summary,file.path(preflight_dir,"Inner_Split_Summary.csv"))
  fwrite(inner$class_support,file.path(preflight_dir,"Inner_Class_Support.csv"))
  fwrite(pool_summary,file.path(preflight_dir,"Training_Pool_Readiness.csv"))
  runs<-model$evaluation_runs[vapply(model$evaluation_runs,function(z)z$evaluation_type %in% config$evaluation_types,logical(1))]
  selected_pools<-unique(vapply(runs,`[[`,character(1),"training_pool_id"))
  usable<-selected_pools[vapply(inner$pools[selected_pools],`[[`,logical(1),"usable")]
  blocked<-setdiff(selected_pools,usable)
  if(length(blocked)) message("Unsupported pools (not silently trained): ",paste(blocked,collapse=", "))
  # Explicit acknowledgement is required to run only supported subsets.
  readiness<-copy(pool_summary);print(readiness)
  if(config$mode=="smoke") {
    pick<-character()
    for(type in config$evaluation_types) {
      candidates<-unique(vapply(runs[vapply(runs,function(z) z$evaluation_type==type,logical(1))],`[[`,character(1),"training_pool_id"))
      candidates<-intersect(candidates,usable)
      if(length(candidates)) pick<-c(pick,candidates[1])
    }
    usable<-unique(pick)
  }
  planned<-rbindlist(lapply(usable,function(pid) {
    budgets<-names(model$training_pools[[pid]]$samples)
    if(config$mode %in% c("check","smoke","train") && !is.null(config$selected_budget)) {
      chosen<-as.character(config$selected_budget)
      stopifnot(length(chosen)==1L,chosen %in% budgets)
      budgets<-chosen
    }
    data.table(training_pool_id=pid,budget_label=budgets,
      inner_rounds=length(inner$pools[[pid]]$splits))
  }))
  if(!nrow(planned)) stop("No usable training pools in requested evaluation types.")
  evaluations<-if(config$mode=="smoke") config$smoke_evals else config$term_evals
  fits<-sum(planned$inner_rounds)*length(config$learners)*length(config$experiments)*evaluations
  refits<-nrow(planned)*length(config$learners)*length(config$experiments)
  fwrite(planned,file.path(preflight_dir,paste0(config$mode,"_Workload_Plan.csv")))
  writeLines(c("# Revised native mlr3 development preflight",paste("Mode:",config$mode),
    paste("Experiments:",paste(config$experiments,collapse=", ")),
    paste("Selected class budget:",if(is.null(config$selected_budget)) "all feasible" else config$selected_budget),
    paste("Design:",id),paste("Planned tuning fits:",fits),paste("Budget refits:",refits),
    paste("Unsupported pools:",paste(blocked,collapse=", ")),
    "Tune only within source training pools. No target-year or outer validation observations enter AutoTuner.",
    "Missing inner classes are reported, not dropped. Fit on observed classes and pad missing-class probabilities with zero.",
    "Each inner fit needs at least two observed training classes and nonempty validation. No random split or gap fallback.",
    "Budget curves use inner scores. Budget choice precedes outer predictions; no automatic plateau claim.",
    "Full view averages F1 over reference-present classes. Shared view uses reference-present members of the fixed seven.",
    "Predictions outside the shared subset remain errors; never renormalise probabilities to seven classes.",
    "Source-year-only inner support is stricter than pooled spatial support. Unsupported cases require explicit review.",
    "No models fitted in check mode."),file.path(preflight_dir,"Preflight.md"))
  message("Predictors: ",paste(vapply(config$experiments,function(ex)
    paste0(ex," (",length(model$experiments[[ex]])," variables)"),character(1)),collapse=", "))
  message("Planned workload: ",fits," tuning fits + ",refits," budget refits.")
  if(config$mode=="check") {message("CHECK ONLY complete. No models fitted. Results: ",directory);return(invisible(readiness))}
  if(length(blocked) && !config$allow_unsupported_pools)
    stop("Some requested pools lack inner class support. Review Training_Pool_Readiness.csv before explicitly allowing partial coverage.")
  cell_dir<-file.path(directory,config$mode);dir.create(cell_dir,recursive=TRUE,showWarnings=FALSE)
  for(subdir in c("models","evaluations","evidence"))
    dir.create(file.path(cell_dir,subdir),recursive=TRUE,showWarnings=FALSE)
  manifest<-list(config=config,model_md5=tools::md5sum(model_path),input_md5=hashes,
    code_md5=tools::md5sum(file.path(root,c("scripts/modelling/06_Train_And_Evaluate_Nested_Spatial_Models.R",
      "scripts/lib/Mlr3_Training_Engine.R","scripts/lib/Development_Training_Workflow.R","scripts/lib/Predictor_Cache.R"))),
    package_versions=vapply(c("mlr3","mlr3tuning","mlr3pipelines","mlr3learners","ranger","xgboost","e1071"),function(p)as.character(packageVersion(p)),character(1)))
  manifest_path<-file.path(cell_dir,"Run_Manifest.rds")
  if(file.exists(manifest_path)) stopifnot(identical(readRDS(manifest_path),manifest)) else saveRDS(manifest,manifest_path)
  universe<-sort(unique(model$raw_predictors$Classname));fit_paths<-character();evaluation_paths<-character();choices<-list()
  commit<-function(x,path) {tmp<-paste0(path,".partial");saveRDS(x,tmp);if(!file.rename(tmp,path)) stop("Cannot commit checkpoint: ",path)}
  for(pid in usable) for(ex in config$experiments) for(name in config$learners) {
    p<-model$training_pools[[pid]];features<-model$experiments[[ex]]
    task<-make_development_task(model$raw_predictors[p$training_candidate_rows],features,p$source_classes)
    splits<-inner$pools[[pid]]$splits;tr<-lapply(splits,`[[`,"train");va<-lapply(splits,`[[`,"validation")
    budgets<-planned[training_pool_id==pid,budget_label];candidate_paths<-character();candidate_scores<-numeric()
    for(label in budgets) {
      budget<-p$samples[[label]]$class_budget
      path<-file.path(cell_dir,"models",paste(pid,ex,name,paste0("budget_",label,".rds"),sep="__"))
      if(file.exists(path) && config$resume) {message("Resume: ",basename(path));z<-readRDS(path)} else {
        if(file.exists(path)) stop("Existing checkpoint; enable resume or use a new label.")
        message("AutoTuner: ",pid," / ",ex," / ",name," / budget ",label)
        seed<-as.integer(config$seed+100L*match(pid,names(model$training_pools))+match(name,config$learners))
        settings<-list(seed=seed,sampling_seed=model$settings$sampling_seed,n_threads=config$threads,
          rf_num_trees=config$rf_trees,multinom_maxit=3000L)
        at<-make_spatial_autotuner(task,tr,va,name,budget,evaluations,"inverse_frequency",settings)
        started<-proc.time()[["elapsed"]]
        err<-tryCatch({set.seed(seed);at$train(task);NULL},error=identity)
        if(inherits(err,"error")) {
          archive<-tryCatch(copy(at$tuning_instance$archive$data),error=function(e)NULL)
          saveRDS(list(error=conditionMessage(err),tuning_archive=archive,
            training_pool_id=pid,experiment=ex,learner=name,budget=budget),paste0(path,"_FAILED.rds"))
          stop("AutoTuner failed: ",conditionMessage(err),". See ",path,"_FAILED.rds")
        }
        score<-as.numeric(at$tuning_result[["classif.field_macro_f1"]])
        stopifnot(length(score)==1L,is.finite(score))
        chosen_rows<-p$training_candidate_rows[at$learner$model$sampled_rows]
        selected_ids<-model$raw_predictors$observation_id[chosen_rows]
        expected_ids<-model$raw_predictors$observation_id[p$samples[[label]]$training_rows]
        stopifnot(setequal(selected_ids,expected_ids))
        z<-list(training_pool_id=pid,experiment=ex,learner=name,budget_label=label,class_budget=budget,
          fitted_learner=at$learner,tuning_result=copy(at$tuning_result),
          inner_field_macro_f1=score,training_observation_ids=selected_ids,
          elapsed_seconds=proc.time()[["elapsed"]]-started,tuning_archive=copy(at$tuning_instance$archive$data))
        commit(z,path)
        rm(at)
      }
      fit_paths<-c(fit_paths,path);candidate_paths<-c(candidate_paths,path);candidate_scores<-c(candidate_scores,z$inner_field_macro_f1)
      rm(z);gc(verbose=FALSE)
    }
    # Highest inner score; exact ties favour fewer selected pixels (smaller budget).
    best<-which.max(candidate_scores)
    chosen_path<-candidate_paths[best]
    z<-readRDS(chosen_path)
    choices[[paste(pid,ex,name)]]<-data.table(training_pool_id=pid,experiment=ex,learner=name,
      chosen_budget=z$class_budget,inner_field_macro_f1=z$inner_field_macro_f1,fit_path=chosen_path)
    fwrite(rbindlist(choices),file.path(cell_dir,"evidence","Budget_Choices_From_Inner_Validation.csv"))
    targets<-names(runs)[vapply(runs,function(r)r$training_pool_id==pid,logical(1))]
    for(target in targets) {
      path<-file.path(cell_dir,"evaluations",paste0(target,"__",ex,"__",name,"__evaluation.rds"))
      if(!file.exists(path)) {
        r<-runs[[target]]
        result<-evaluate_pool_fit(z$fitted_learner,model,r,features,universe,config$prediction_batch_size,config$save_pixel_predictions)
        commit(list(partition_id=target,evaluation_type=r$evaluation_type,training_pool_id=pid,
          training_year=r$training_year,validation_year=r$validation_year,outer_fold=r$outer_fold,
          experiment=ex,learner=name,chosen_budget=z$class_budget,fit_path=chosen_path,result=result),path)
      }
      evaluation_paths<-c(evaluation_paths,path)
    }
    rm(z,task);gc(verbose=FALSE)
  }
  write_development_reports(fit_paths,evaluation_paths,cell_dir,config$mode,config$plots)
  message("Completed ",config$mode,". Reserved test untouched. Reports: ",cell_dir)
}
