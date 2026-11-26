# Build report artifacts from fabricated scores/predictions. No learners fitted.
library(data.table)
library(ggplot2)
source(file.path(getwd(),"scripts/lib/Development_Training_Workflow.R"))
directory<-file.path(tempdir(),paste0("iita_development_reports_",Sys.getpid()))
dir.create(directory,recursive=TRUE,showWarnings=FALSE)
fit_paths<-character()
for(b in c(100L,200L)) {
  p<-file.path(directory,paste0("fit_",b,".rds"))
  saveRDS(list(training_pool_id="pool1",experiment="embeddings",learner="random_forest",
    budget_label=as.character(b),class_budget=b,training_observation_ids=paste0("p",seq_len(b)),
    inner_field_macro_f1=b/400,elapsed_seconds=1),p)
  fit_paths<-c(fit_paths,p)
}
d<-data.table(observation_id=c("p1","p2"),sample_id=c("f1","f2"),Year=c(2024L,2024L),
  reference_class=c("A","B"),predicted_class=c("A","C"))
metrics<-list()
for(level in c("pixel","field")) for(view in c("full","shared_seven"))
  metrics[[paste(level,view,sep="__")]]<-score_transfer_view(d,c("A","B","C"),c("A","B"))
p<-file.path(directory,"evaluation.rds")
saveRDS(list(partition_id="temporal_2023_to_2024",evaluation_type="temporal",
  training_year=2023L,validation_year=2024L,outer_fold=NA_integer_,training_pool_id="pool1",
  experiment="embeddings",learner="random_forest",chosen_budget=200L,
  result=list(metrics=metrics,unseen_validation_classes="B")),p)
write_development_reports(fit_paths,p,directory,"smoke")
for(n in c("evidence/Learning_Curves.pdf","evidence/Performance_Overview.pdf","evidence/Confusion_Matrices_All_Levels_And_Views.pdf",
  "Evaluation_Results.rds","evidence/Benchmark_Comparison.csv"))
  stopifnot(file.exists(file.path(directory,n)),file.info(file.path(directory,n))$size>0)
cat("PASS: learning curves, performance plots, confusion matrices and summary tables from fabricated scores. No learner fitted.\n")
