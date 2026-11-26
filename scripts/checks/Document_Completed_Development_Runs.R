# Post-process COMPLETED saved runs only. No training or changes to manifests.
library(data.table)
document_saved_development_run <- function(directory) {
  result_path<-file.path(directory,"Evaluation_Results.rds")
  if(!file.exists(result_path)) return(invisible(FALSE))
  dir.create(file.path(directory,"evidence"),recursive=TRUE,showWarnings=FALSE)
  x<-readRDS(result_path)
  paths<-c(x$fit_paths,x$evaluation_paths)
  stopifnot(all(file.exists(paths)))
  manifest_path<-file.path(directory,"Run_Manifest.rds")
  manifest<-if(file.exists(manifest_path)) readRDS(manifest_path) else NULL
  actual_candidates<-list();weights<-list();budget_classes<-list()
  for(p in x$fit_paths) {
    z<-readRDS(p)
    actual_candidates[[p]]<-data.table(training_pool_id=z$training_pool_id,
      experiment=z$experiment,learner=z$learner,budget_label=z$budget_label,
      tuning_candidates=nrow(z$tuning_archive),selected_training_pixels=length(z$training_observation_ids),
      inner_field_macro_f1=z$inner_field_macro_f1,elapsed_seconds=z$elapsed_seconds)
    w<-z$fitted_learner$model$weights
    weights[[p]]<-data.table(training_pool_id=z$training_pool_id,experiment=z$experiment,
      learner=z$learner,budget_label=z$budget_label,Classname=names(w),class_weight=unname(w))
    sc<-copy(z$fitted_learner$model$sample_counts)
    sc[,`:=`(training_pool_id=z$training_pool_id,experiment=z$experiment,
      learner=z$learner,budget_label=z$budget_label)]
    budget_classes[[p]]<-sc
  }
  fit_audit<-rbindlist(actual_candidates)
  fwrite(fit_audit,file.path(directory,"evidence","Completed_Fit_Audit.csv"))
  fwrite(rbindlist(weights),file.path(directory,"evidence","Fitted_Class_Weights.csv"))
  fwrite(rbindlist(budget_classes),file.path(directory,"evidence","Fitted_Class_Sample_Counts.csv"))
  field<-x$metrics[level=="field" & view=="full",
    .(evaluation_type,training_year,validation_year,learner,experiment,chosen_budget,macro_f1,accuracy,records)]
  field[,`:=`(macro_f1=round(macro_f1,4),accuracy=round(accuracy,4))]
  fence<-strrep(intToUtf8(96L),3)
  table_text<-function(d)c(paste0(fence,"text"),capture.output(print(d,nrows=Inf)),fence)
  available<-c("evidence/Learning_Curve_Inner_Scores.csv","evidence/Budget_Choices_From_Inner_Validation.csv",
    "evidence/Evaluation_Metrics.csv","evidence/Class_Metrics.csv","evidence/Benchmark_Comparison.csv","evidence/Fit_Timing.csv",
    "Completed_Fit_Audit.csv","Fitted_Class_Weights.csv","Fitted_Class_Sample_Counts.csv",
    "Development_Results_Review.pdf","evidence/Confusion_Matrices_All_Levels_And_Views.pdf","Run_Manifest.rds","Evaluation_Results.rds")
  available<-available[file.exists(file.path(directory,available))]
  text<-c("# Saved development-run results","",paste("Recorded mode:",x$run_mode),
    if(x$run_mode=="smoke")
      "SMOKE TEST ONLY. These scores verify the implementation; they are not final model rankings or evidence for a pixel-budget plateau." else
      "Development results only. The reserved geographic test is not evaluated in this run.",
    "", "## Completed coverage",
    paste("Fitted checkpoints:",length(x$fit_paths)),
    paste("Held-out evaluations:",length(x$evaluation_paths)),
    paste("Learners:",paste(sort(unique(x$curves$learner)),collapse=", ")),
    paste("Predictor experiments:",paste(sort(unique(x$curves$experiment)),collapse=", ")),
    paste("Distinct training pools:",uniqueN(x$curves$training_pool_id)),
    paste("Summed fit elapsed time (minutes):",round(sum(fit_audit$elapsed_seconds)/60,2)),
    "Timing sums unique training fits; a fit reused for two target years is not counted twice.",
    "", "## Budget and tuning audit",table_text(fit_audit),
    "", "## Field performance: full available-class view",table_text(field),
    "", "## Interpretation and limitations",
    "Inner validation chooses parameter settings and budgets; outer/target-year predictions are separate.",
    "Full-view macro-F1 averages reference-present classes. Shared-view macro-F1 averages reference-present members of the fixed shared seven.",
    "A prediction outside the shared subset remains an error. Unseen reference classes are not silently removed from the full view.",
    "Mean field probabilities determine field predictions; pixel and field metrics are reported separately.",
    "2023 has only three eligible Soybean fields in one geographic fold. Missing inner classes remain flagged; missing-class probabilities are zero.",
    "A temporal model is trained on the source year only. Spatio-temporal evaluation also holds out geography and applies the spatial gap.",
    "The smoke test uses one budget per selected pool and cannot establish learning-curve shape or an optimum budget.",
    "SD over shared-data splits is descriptive variation, not an independence claim or a significance test.",
    "", "## Saved evidence",
    paste0("- [",available,"](",available,")"),
    "", "## Reproducibility",
    "Run_Manifest records this run's settings, data/code fingerprints and package versions. It is not replaced with current settings.",
    "Fit checkpoints retain fitted pipelines, sampled pixel IDs, parameters and scalar tuning archives.",
    "Evaluation checkpoints retain field predictions, metrics and confusion counts. Pixel predictions can be reproduced from the fitted model.",
    "Raw predictors and row mappings are saved separately; preprocessing and weights are fitted from the relevant training subset only.",
    "This summary was generated from completed saved artifacts without training or changing their fingerprints.")
  writeLines(text,file.path(directory,"Results.md"))
  message("Documented completed run: ",directory)
  invisible(TRUE)
}
root<-file.path(getwd(),"output/6.development_models")
if(dir.exists(root)) {
  completed<-list.files(root,pattern="^Evaluation_Results[.]rds$",recursive=TRUE,full.names=TRUE)
  for(p in completed) document_saved_development_run(dirname(p))
}
