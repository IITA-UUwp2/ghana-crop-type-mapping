# No-fit tests: unseen truth labels and out-of-subset predictions remain errors.
library(data.table)
source(file.path(getwd(),"scripts/lib/Development_Training_Workflow.R"))
raw<-data.table(observation_id=paste0("p",1:4),sample_id=c("f1","f1","f2","f2"),
  Year=rep(2024L,4),Classname=c("A","A","B","B"))
prob<-cbind(A=c(.9,.9,.1,.1),C=c(.1,.1,.9,.9))
z<-transfer_prediction_tables(raw,seq_len(4),prob)
stopifnot(nrow(z$field)==2L,z$field[sample_id=="f2",predicted_class]=="C")
for(level in c("pixel","field")) {
  m<-score_transfer_view(z[[level]],c("A","B","C"),c("A","B"))
  stopifnot(abs(m$accuracy-.5)<1e-12,abs(m$macro_f1-.5)<1e-12,
    sum(m$confusion)==nrow(z[[level]]),m$confusion["B","C"]>0)
  b<-score_transfer_view(z[[level]],c("A","B","C"),"B")
  stopifnot(b$accuracy==0,b$macro_f1==0,b$records>0)
}
cat("PASS: field probability averaging, unseen validation labels and predictions outside the shared subset. No models fitted.\n")
