# Reversible no-fit checks of the native engine's critical interfaces.
library(data.table)
source(file.path(getwd(),"scripts/lib/Mlr3_Training_Engine.R"))
d<-data.table(observation_id=paste0("p",1:48),
  sample_id=rep(paste0("f",1:8),each=6),Classname=rep(c("A","B"),each=24),
  x=seq_len(48),z=rep(c(NA_real_,1,2,3,4,5),8))
task<-make_development_task(d,c("x","z"))
stopifnot(setequal(task$feature_names,c("x","z")))
a<-field_budget_rows(task,6L,123L);b<-field_budget_rows(task,10L,123L)
stopifnot(all(a$rows %in% b$rows),all(a$counts$pixels==6L),all(b$counts$pixels==10L),
          all(a$counts$fields==4L),length(field_budget_rows(task,0L,123L)$rows)==48L)
bad<-tryCatch(field_budget_rows(task,3L,123L),error=identity)
stopifnot(inherits(bad,"error"))
train_sets<-list(c(1:12,25:36),c(13:24,37:48))
test_sets<-rev(train_sets)
for(n in c("random_forest","xgboost","svm_linear")) {
  native_id<-switch(n,random_forest="classif.ranger",xgboost="classif.xgboost",svm_linear="classif.svm")
  native<-mlr3::lrn(native_id,predict_type="prob")
  pipeline<-make_preprocessing_learner(native,scale_features=n=="svm_linear")
  stopifnot(inherits(pipeline,"GraphLearner"),pipeline$predict_type=="prob")
  at<-make_spatial_autotuner(task,train_sets,test_sets,n,6L,2L)
  resampling<-at$instance_args$resampling
  stopifnot(inherits(at,"AutoTuner"),resampling$iters==2L)
  for(i in 1:2) stopifnot(setequal(resampling$train_set(i),train_sets[[i]]),
                          setequal(resampling$test_set(i),test_sets[[i]]))
  cat("AutoTuner constructed, no fitting:",n,"\n")
}
# Score probabilities by field; IDs are not predictors and are kept aligned.
probs<-cbind(A=ifelse(d$Classname=="A",.9,.1),B=ifelse(d$Classname=="B",.9,.1))
pred<-mlr3::PredictionClassif$new(row_ids=task$row_ids,truth=factor(d$Classname,levels=c("A","B")),prob=probs)
stopifnot(abs(MeasureFieldMacroF1$new()$score(pred,task=task)-1)<1e-12)
small<-cbind(A=c(.8,.3),C=c(.2,.7))
expanded<-expand_source_probabilities(small,c("A","B","C"))
stopifnot(all(expanded[,"B"]==0),all(rowSums(expanded)==1),
  identical(unname(expanded[,c("A","C")]),unname(small)))
cat("PASS: budgets, field participation, nested samples, custom partitions and field metric; no learner trained.\n")
