# Final development fitting and reserved-test assessment. No execution beyond check by default.
library(data.table)
library(sf)
library(mlr3)
library(mlr3learners)
library(mlr3tuning)
library(ggplot2)
source('scripts/lib/Mlr3_Training_Engine.R')
source('scripts/lib/Predictor_Cache.R')
source('scripts/lib/Development_Training_Workflow.R')
source('scripts/lib/Postdevelopment_Workflow.R')
source('scripts/lib/Reserved_Test_Assessment.R')
run_mode <- 'check' # After review: 'fit'; then separately 'evaluate_reserved'.
main <- function() {
  stopifnot(run_mode %in% c('check','fit','evaluate_reserved'))
  cfg<-read_workflow_settings();paths<-postdevelopment_paths(cfg)
  prepared<-read_current_prepared();model<-prepared$model;split<-prepared$split
  stopifnot(cfg$experiment %in% names(model$experiments),all(cfg$training_years %in% unique(model$raw_predictors$Year)))
  rows<-which(model$raw_predictors$Year %in% cfg$training_years)
  raw<-model$raw_predictors[rows]
  counts<-raw[,.(fields=uniqueN(sample_id),candidate_pixels=.N),by=Classname]
  minimum_budget<-max(counts$fields)
  if(run_mode=='check') {
    print(counts)
    print(data.table(experiment=cfg$experiment,training_fields=uniqueN(raw$sample_id),
      training_pixels=nrow(raw),minimum_feasible_final_budget=minimum_budget,
      configured_final_budget=cfg$final_class_budget,francis_approved=cfg$francis_approved))
    message('CHECK ONLY: no final model fitted; reserved-test predictors/labels were not scored. Decisions: scripts/Workflow_Settings.R')
    return(invisible(counts))
  }
  check_review_decisions(cfg)
  if(run_mode=='evaluate_reserved') {
    # Existing assessment functions use these explicit selection aliases.
    assign('selected_learner',cfg$learner,envir=.GlobalEnv)
    assign('selected_experiment',cfg$experiment,envir=.GlobalEnv)
    assign('selected_weighting','inverse_frequency',envir=.GlobalEnv)
    dir.create(paths$report,recursive=TRUE,showWarnings=FALSE)
    return(evaluate_test(getwd(),split,paths,native_reserved_helpers(),prepared$review$final_split_path))
  }
  if(is.na(cfg$final_class_budget)||cfg$final_class_budget<minimum_budget)
    stop('Choose a final_class_budget >= ',minimum_budget,' to include every final training field. Never silently raise the cap.')
  if(file.exists(paths$model))stop('Final model exists. Load it; use a new final_label for a new selection.')
  results<-readRDS(file.path('output/6.development_models',cfg$development_run_label,'train/Evaluation_Results.rds'))
  stopifnot(results$run_mode=='train',cfg$experiment %in% results$metrics$experiment,
    cfg$learner %in% results$metrics$learner)
  cv<-readRDS(model$cv_path)
  p<-model;p$training_pools<-list(final=list(training_candidate_rows=rows,
    source_classes=sort(unique(raw$Classname))))
  source<-st_read('data/raw/CropLabels_QC/CropLabels_QC_Extraction_Source.geojson',quiet=TRUE)
  inner<-build_pool_inner_partitions(p,cv,split,source)
  if(!inner$pools$final$usable)stop('Final development CV is not usable. Inspect support before fitting.')
  dir.create(paths$model_dir,recursive=TRUE,showWarnings=FALSE)
  fwrite(inner$summary,file.path(paths$model_dir,'Final_Tuning_Splits.csv'))
  fwrite(inner$class_support,file.path(paths$model_dir,'Final_Tuning_Class_Support.csv'))
  splits<-inner$pools$final$splits
  features<-model$experiments[[cfg$experiment]]
  classes<-sort(unique(raw$Classname))
  task<-make_development_task(raw,features,classes)
  settings<-list(seed=cfg$seed,sampling_seed=model$settings$sampling_seed,
    n_threads=cfg$threads,rf_num_trees=500L,multinom_maxit=3000L)
  at<-make_spatial_autotuner(task,lapply(splits,`[[`,'train'),lapply(splits,`[[`,'validation'),
    cfg$learner,as.integer(cfg$final_class_budget),as.integer(cfg$tuning_evals),'inverse_frequency',settings)
  # mlr3 performs inner tuning, then its fresh full-development refit.
  set.seed(cfg$seed);at$train(task)
  learner<-at$learner
  selected_rows<-learner$model$sampled_rows
  final<-list(artifact_version='native_mlr3_final_v1',selection=list(learner=cfg$learner,
    experiment=cfg$experiment,weighting='inverse_frequency',reason=cfg$selection_reason),
    fitted=list(learner=learner,classes=classes,features=features),
    requested_features=features,predictor_schema=model$experiments[c('sentinel1','sentinel2','embeddings')],
    settings=model$settings,fit_settings=list(prediction_batch_size=5000L),pixel_size_m=10,
    final_class_budget=cfg$final_class_budget,training_years=cfg$training_years,
    training_observation_ids=raw$observation_id[selected_rows],
    training_sample_ids=unique(raw$sample_id[selected_rows]),
    training_fields=uniqueN(raw$sample_id),sample_counts=learner$model$sample_counts,
    tuning_result=at$tuning_result,tuning_archive=copy(at$tuning_instance$archive$data),
    design_id=model$design_id,split_id=split$design_id,split_path=prepared$review$final_split_path,
    input_md5=model$provenance$input_md5,reviewed_settings=cfg,
    status='fitted_on_development_only_reserved_and_external_tests_not_evaluated',
    interpretation='Final tuning scores select parameters; they are not independent final accuracy estimates.')
  stopifnot(setequal(final$training_sample_ids,raw$sample_id))
  commit_new_rds(final,paths$model)
  message('Saved final development model: ',paths$model,'. Test data were not evaluated.')
}
main()