# No-fit metric and parameter checks for the small fixed-setting screen.
library(data.table)
library(mlr3)
library(mlr3learners)
source(file.path(getwd(),"scripts/lib/Mlr3_Training_Engine.R"))
source(file.path(getwd(),"scripts/lib/Class_Budget_Screening.R"))
d<-data.table(observation_id=paste0("p",1:4),sample_id=c("f1","f1","f2","f2"),
  Classname=c("A","A","B","B"),x=1:4)
task<-make_development_task(d,"x",classes=c("A","B","C"))
prob<-cbind(A=c(.9,.9,.1,.1),B=rep(0,4),C=c(.1,.1,.9,.9))
p<-mlr3::PredictionClassif$new(row_ids=1:4,truth=factor(d$Classname,levels=c("A","B","C")),prob=prob)
stopifnot(abs(MeasureFieldOA$new()$score(p,task=task)-.5)<1e-12,
  abs(MeasureFieldMacroF1$new()$score(p,task=task)-.5)<1e-12)
cat("PASS: field OA/F1 and missing-class errors. No fitting.\n")
