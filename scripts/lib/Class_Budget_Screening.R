# Fixed-setting mlr3 resampling for a small exploratory budget comparison.
# All data-specific training sampling and weighting reuse the existing adapter.
MeasureFieldOA <- R6::R6Class("MeasureFieldOA",inherit=mlr3::MeasureClassif,
  public=list(initialize=function() super$initialize(id="classif.field_oa",range=c(0,1),
    minimize=FALSE,predict_type="prob",properties="requires_task",label="Field overall accuracy")),
  private=list(.score=function(prediction,task,...) {
    classes<-colnames(prediction$prob);pn<-paste0("prob",seq_along(classes))
    d<-data.table::as.data.table(prediction$prob);data.table::setnames(d,pn)
    d[,`:=`(sample_id=task$data(rows=prediction$row_ids,cols="sample_id")[[1]],
             truth=as.character(prediction$truth))]
    if(any(d[,data.table::uniqueN(truth),by=sample_id]$V1!=1L)) stop("Inconsistent field labels.")
    f<-d[,c(list(truth=truth[1]),lapply(.SD,mean)),by=sample_id,.SDcols=pn]
    predicted<-classes[max.col(as.matrix(f[,pn,with=FALSE]),ties.method="first")]
    mean(predicted==f$truth)
  }))

write_budget_screen_reports <- function(paths,directory,config) {
  records<-lapply(paths,readRDS)
  # mlr3 score tables include list columns containing learner/task objects.
  # Use the checkpoint's plain metadata and export only scalar score columns.
  scores<-rbindlist(lapply(records,function(z) {
    s<-copy(z$scores)
    set(s,j="learner",value=rep(z$class_metrics$learner[1],nrow(s)))
    scalar<-names(s)[!vapply(s,is.list,logical(1))]
    s<-s[,scalar,with=FALSE]
    pf<-z$class_metrics[level=="pixel" & view=="full" & reference_records>0,
      .(pixel_macro_f1=mean(f1)),by=inner_round]
    s[,classif.pixel_macro_f1:=pf$pixel_macro_f1[match(iteration,pf$inner_round)]]
    stopifnot(all(is.finite(s$classif.pixel_macro_f1)))
    s
  }))
  class_metrics<-rbindlist(lapply(records,`[[`,"class_metrics"))
  groups<-c("training_pool_id","evaluation_type","experiment","learner","budget")
  summary<-scores[,.(inner_rounds=.N,mean_field_f1=mean(classif.field_macro_f1),
    sd_field_f1=sd(classif.field_macro_f1),mean_field_oa=mean(classif.field_oa),
    sd_field_oa=sd(classif.field_oa),mean_pixel_oa=mean(classif.acc),sd_pixel_oa=sd(classif.acc),
    mean_pixel_f1=mean(classif.pixel_macro_f1),sd_pixel_f1=sd(classif.pixel_macro_f1),
    mean_training_pixels=mean(sampled_training_pixels)),by=groups]
  fwrite(scores,file.path(directory,"Screen_Inner_Split_Metrics.csv"))
  fwrite(summary,file.path(directory,"Screen_Budget_Summary.csv"))
  fwrite(class_metrics,file.path(directory,"Screen_Class_Metrics.csv"))
  saveRDS(list(config=config,scores=scores,summary=summary,class_metrics=class_metrics,
    checkpoint_paths=paths,status="fixed_setting_exploratory_screen_not_final_budget_selection"),
    file.path(directory,"Screen_Results.rds"))
  metrics<-c("classif.field_macro_f1","classif.field_oa","classif.pixel_macro_f1","classif.acc")
  long<-melt(scores,id.vars=groups,measure.vars=metrics,variable.name="metric",value.name="value")
  long[,metric:=factor(metric,levels=metrics,labels=c("Field macro-F1","Field overall accuracy","Pixel macro-F1","Pixel overall accuracy"))]
  stats<-long[,.(mean=mean(value),sd=sd(value)),by=c(groups,"metric")]
  pdf(file.path(directory,"Class_Budget_Screen_Curves.pdf"),width=14,height=10)
  tryCatch(for(ex in config$experiments) print(
    ggplot(stats[experiment==ex],aes(budget,mean,colour=learner,group=learner))+
      geom_line()+geom_point(size=2)+geom_errorbar(aes(ymin=mean-sd,ymax=mean+sd),width=80)+
      geom_point(data=long[experiment==ex],aes(x=budget,y=value,colour=learner),inherit.aes=FALSE,
        alpha=.35,size=1.3)+facet_grid(metric~evaluation_type)+
      scale_x_continuous(breaks=config$budgets)+coord_cartesian(ylim=c(0,1))+theme_minimal()+
      labs(title=paste("Fixed-setting budget screening |",ex),x="Maximum selected pixels per class",
        y=NULL,subtitle="Lines: mean across inner splits. Bars: +/- sample SD. Faint dots: individual splits.",
        caption="One example pool per evaluation type. SD is descriptive; shared-data splits are dependent. No tuning or outer/target-year assessment.")),
    finally=dev.off())
  writeLines(c("# Fixed-setting class-budget screening", "",
    "This is a small exploratory screen, not final model ranking or a proven universal pixel-budget optimum.",
    paste("Pools:",paste(names(config$pool_ids),config$pool_ids,sep="=",collapse="; ")),
    paste("Budgets:",paste(config$budgets,collapse=", ")),
    paste("Predictor sets:",paste(config$experiments,collapse=", ")),
    "All existing spatial inner splits are retained for each selected pool; no outer/target-year observations are assessed here.",
    "Default temporal/spatio-temporal example pools use 2025 source data to retain all 11 classes; see Screen_Workload_Plan.csv for actual pool years.",
    "Fixed settings are declared before this run; they are unchanged across budgets/pools/feature sets.",
    "There is no parameter search and no outer refit. Only inner training/validation is used.",
    "Sampling, class weights, imputation and scaling are calculated afresh inside each inner training fit.",
    "At least one pixel per training field, then capacity-based random allocation without replacement; nested samples across budgets.",
    "All eligible validation pixels remain fixed across budgets. Pixels are shared across learners and inputs.",
    "Field F1 and OA aggregate mean pixel probabilities; pixel macro-F1 and OA are also reported. Scores are unweighted.",
    "The class-metrics CSV includes full source-class and shared-seven views; outside-subset predictions remain errors.",
    "Budget-class sample counts and inverse-frequency weights are saved in the checkpoint training_audit lists.",
    "Individual fitted models are not retained for screening; seeds, partitions, sampled IDs and fixed settings allow reproduction.",
    "The next stage must confirm shortlisted budgets across remaining pools, including earlier-year sparse classes.",
    "Do not infer that a flat curve under fixed parameters proves the same plateau under fully tuned models.",
    "Earlier tuned checkpoints remain separate; do not mix them numerically with these fixed-setting curves.",
    "[Summary table](Screen_Budget_Summary.csv) | [Split metrics](Screen_Inner_Split_Metrics.csv) | [Curves](Class_Budget_Screen_Curves.pdf)"),
    file.path(directory,"Results.md"))
}

run_class_budget_screen <- function(config) {
  stopifnot(config$mode %in% c("check","run"),all(config$budgets>0),
    !anyDuplicated(config$budgets),!anyDuplicated(config$pool_ids))
  root<-getwd();review<-readRDS(file.path(root,"data/interim/Reference_Data_Review.rds"))
  tag<-tools::file_path_sans_ext(sub("^Development_Test_Split_All_Classes_","",basename(review$final_split_path)))
  e<-readRDS(file.path(root,"data/interim",paste0("Development_CV_Design_Evidence_",tag,".rds")))
  path<-file.path(root,"data/processed",paste0("Model_Data_",tag,"_",e$selection$design_id,".rds"))
  model<-read_prepared_model(path);cv<-readRDS(model$cv_path);split<-readRDS(review$final_split_path)
  hashes<-model$provenance$input_md5
  stopifnot(identical(unname(tools::md5sum(names(hashes))),unname(hashes)),
    all(config$pool_ids %in% names(model$training_pools)),
    all(config$experiments %in% names(model$experiments)),
    all(config$learners %in% names(config$parameters)))
  # Reuse any matching full-pool inner cache; never change the earlier run.
  inner_signature<-list(metadata=model$field_metadata,
    rows=lapply(model$training_pools,function(p)p$training_candidate_rows),
    source_md5=tools::md5sum(file.path(root,"data/raw/CropLabels_QC/CropLabels_QC_Extraction_Source.geojson")),
    settings=cv$settings,inner_rule_md5=digest::digest(deparse(body(build_pool_inner_partitions)),algo="md5"))
  inner_path<-file.path(root,"data/interim",paste0("Training_Pool_Inner_",digest::digest(inner_signature,algo="md5"),".rds"))
  if(file.exists(inner_path)) inner<-readRDS(inner_path) else {
    source_path<-file.path(root,"data/raw/CropLabels_QC/CropLabels_QC_Extraction_Source.geojson")
    inner<-build_pool_inner_partitions(model,cv,split,sf::st_read(source_path,quiet=TRUE))
    saveRDS(inner,inner_path)
  }
  plan<-rbindlist(lapply(names(config$pool_ids),function(type) {
    pid<-config$pool_ids[[type]];p<-model$training_pools[[pid]]
    stopifnot(inner$pools[[pid]]$usable,all(as.character(config$budgets) %in% names(p$samples)))
    matches<-model$evaluation_runs[vapply(model$evaluation_runs,function(r)r$training_pool_id==pid,logical(1))]
    stopifnot(any(vapply(matches,function(r)r$evaluation_type==type,logical(1))))
    data.table(evaluation_type=type,training_pool_id=pid,
      source_years=paste(inner$pools[[pid]]$source_years,collapse=","),
      inner_rounds=length(inner$pools[[pid]]$splits),
      jobs=length(config$budgets)*length(config$experiments)*length(config$learners))
  }))
  directory<-file.path(root,"output/class_budget_screen",config$label)
  dir.create(directory,recursive=TRUE,showWarnings=FALSE)
  fwrite(plan,file.path(directory,"Screen_Workload_Plan.csv"))
  message("Fixed-setting screen: ",sum(plan$jobs)," resampling jobs / ",sum(plan$jobs*plan$inner_rounds),
    " inner fits; no parameter search or outer refits.")
  print(plan)
  # Construct every learner's parameter set before fitting.
  for(n in config$learners) {
    z<-FieldBudgetLearner$new(n,"inverse_frequency",list(seed=config$seed,sampling_seed=model$settings$sampling_seed,
      n_threads=config$threads,rf_num_trees=config$rf_trees,multinom_maxit=3000L))
    z$param_set$values<-c(list(class_budget=config$budgets[1]),config$parameters[[n]])
  }
  if(config$mode=="check") {message("CHECK ONLY complete. No fits. Set 06A run_mode to 'run' after stopping the old run.");return(invisible(plan))}
  manifest<-list(config=config,model_md5=tools::md5sum(path),input_md5=hashes,
    inner_md5=tools::md5sum(inner_path),code_md5=tools::md5sum(file.path(root,c("scripts/modelling/06A_Screen_Class_Budgets.R",
      "scripts/lib/Class_Budget_Screening.R","scripts/lib/Mlr3_Training_Engine.R","scripts/lib/Development_Training_Workflow.R","scripts/lib/Predictor_Cache.R"))),
    package_versions=vapply(c("mlr3","mlr3pipelines","ranger","xgboost","e1071"),function(p)as.character(packageVersion(p)),character(1)))
  mp<-file.path(directory,"Run_Manifest.rds")
  if(file.exists(mp)) stopifnot(identical(readRDS(mp),manifest)) else saveRDS(manifest,mp)
  all_paths<-character();universe<-sort(unique(model$raw_predictors$Classname))
  for(type in names(config$pool_ids)) {
    pid<-config$pool_ids[[type]];p<-model$training_pools[[pid]];splits<-inner$pools[[pid]]$splits
    pool_raw<-model$raw_predictors[p$training_candidate_rows]
    for(ex in config$experiments) {
      task<-make_development_task(pool_raw,model$experiments[[ex]],p$source_classes)
      tr<-lapply(splits,`[[`,"train");va<-lapply(splits,`[[`,"validation")
      rs<-mlr3::rsmp("custom");rs$instantiate(task,train_sets=tr,test_sets=va)
      for(n in config$learners) for(budget in config$budgets) {
        cp<-file.path(directory,paste0(pid,"__",ex,"__",n,"__budget_",budget,".rds"))
        all_paths<-c(all_paths,cp)
        if(file.exists(cp)) {message("Resume: ",basename(cp));next}
        learner<-FieldBudgetLearner$new(n,"inverse_frequency",list(seed=config$seed,
          sampling_seed=model$settings$sampling_seed,n_threads=config$threads,rf_num_trees=config$rf_trees,multinom_maxit=3000L))
        learner$param_set$values<-c(list(class_budget=budget),config$parameters[[n]])
        started<-proc.time()[["elapsed"]]
        message("Fixed-setting screen: ",pid," / ",ex," / ",n," / budget ",budget)
        set.seed(config$seed)
        rr<-tryCatch(mlr3::resample(task,learner,rs,store_models=FALSE),error=identity)
        if(inherits(rr,"error")) {
          saveRDS(list(error=conditionMessage(rr),config=config,pool=pid,experiment=ex,learner=n,budget=budget),paste0(cp,"_FAILED.rds"))
          stop("Screen failed: ",conditionMessage(rr))
        }
        scores<-rr$score(list(MeasureFieldMacroF1$new(),MeasureFieldOA$new(),mlr3::msr("classif.acc")))
        stopifnot(all(is.finite(scores$classif.field_macro_f1)),all(is.finite(scores$classif.field_oa)),all(is.finite(scores$classif.acc)))
        audit<-list();class_metrics<-list();field_predictions<-list()
        predictions<-rr$predictions()
        stopifnot(length(predictions)==length(splits))
        for(j in seq_along(splits)) {
          tt<-task$clone(deep=TRUE);tt$filter(tr[[j]])
          selected<-field_budget_rows(tt,budget,model$settings$sampling_seed)
          ids<-pool_raw$observation_id[selected$rows]
          cnt<-copy(selected$counts);cnt[,weight:=sum(pixels)/(.N*pixels)]
          audit[[j]]<-list(training_observation_ids=ids,class_counts_and_weights=cnt,
            validation_observation_ids=pool_raw$observation_id[va[[j]]])
          pred<-predictions[[j]]
          tables<-transfer_prediction_tables(pool_raw,pred$row_ids,pred$prob)
          field_predictions[[j]]<-tables$field
          for(level in c("pixel","field")) for(view in c("full","shared_seven")) {
            refs<-if(view=="full") p$source_classes else model$evaluation_runs[[1]]$shared_classes
            m<-score_transfer_view(tables[[level]],universe,refs)
            cm<-copy(m$per_class)
            cm[,`:=`(inner_round=j,level=level,view=view)]
            class_metrics[[paste(j,level,view)]]<-cm
          }
        }
        scores[,learner:=NULL]
        scores[,`:=`(training_pool_id=pid,evaluation_type=type,experiment=ex,learner=n,budget=budget,
          sampled_training_pixels=vapply(audit,function(a)length(a$training_observation_ids),integer(1)))]
        cm<-rbindlist(class_metrics);cm[,`:=`(training_pool_id=pid,evaluation_type=type,experiment=ex,learner=n,budget=budget)]
        record<-list(scores=scores,class_metrics=cm,training_audit=audit,field_predictions=field_predictions,
          fixed_parameters=config$parameters[[n]],warnings=rr$warnings,errors=rr$errors,
          elapsed_seconds=proc.time()[["elapsed"]]-started)
        temp<-paste0(cp,".partial");saveRDS(record,temp)
        if(!file.rename(temp,cp)) stop("Could not commit screen checkpoint.")
        message("Saved: field F1=",round(mean(scores$classif.field_macro_f1),3),
          "; field OA=",round(mean(scores$classif.field_oa),3),"; pixel OA=",round(mean(scores$classif.acc),3))
        rm(rr,record,predictions);gc(verbose=FALSE)
      }
    }
  }
  write_budget_screen_reports(all_paths,directory,config)
  message("Screen complete. Review curves and class metrics before confirming a budget on other pools. Results: ",directory)
}
