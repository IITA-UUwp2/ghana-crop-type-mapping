# Definitions only. No training, test prediction or network operations on source().
independent_predictor_files <- function(directory,year,experiment) {
  for(input_experiment in unique(c(experiment,'sentinel1_sentinel2_embeddings'))) {
    prefix <- paste0('Independent_',year,'_',input_experiment)
    single <- file.path(directory,paste0(prefix,'.csv'))
    parts <- list.files(directory,pattern=paste0('^',prefix,'_t[0-9]+_b[0-9]+[.]csv$'),full.names=TRUE)
    if(file.exists(single) && length(parts))stop('Both combined CSV and export parts exist for ',prefix,
      '. Keep only one input set in this directory to avoid duplicate observations.')
    if(file.exists(single))return(single)
    if(length(parts))return(sort(parts))
  }
  character()
}

read_workflow_settings <- function() {
  env<-new.env();sys.source('scripts/Workflow_Settings.R',env)
  env$workflow_settings
}
postdevelopment_paths <- function(cfg) {
  stopifnot(grepl('^[A-Za-z0-9_-]+$',cfg$final_label))
  list(model_dir=file.path('data/processed/final_models',cfg$final_label),
    model=file.path('data/processed/final_models',cfg$final_label,'Final_Development_Model.rds'),
    report=file.path('output/7.reserved_test',cfg$final_label),
    independent=file.path('output/8.independent_evaluation',cfg$final_label),
    mapping=file.path('output/9.prediction_maps',cfg$final_label))
}
check_review_decisions <- function(cfg) {
  if(!isTRUE(cfg$francis_approved)) stop('Francis review is pending in Workflow_Settings.R. Check mode remains available.')
  if(is.na(cfg$learner)||!cfg$learner %in% c('random_forest','xgboost','svm_linear')) stop('Set learner after development review.')
  if(!nzchar(cfg$selection_reason)) stop('Record the development-based selection_reason.')
  if(cfg$experiment %in% c('embeddings','sentinel1_sentinel2_embeddings') &&
     (!isTRUE(cfg$embedding_source_years_verified)||!isTRUE(cfg$embedding_dataset_versions_verified)))
    stop('Verify actual embedding calendar years and compatible dataset versions before proceeding.')
  invisible(TRUE)
}
read_current_prepared <- function() {
  review<-readRDS('data/interim/Reference_Data_Review.rds')
  tag<-tools::file_path_sans_ext(sub('^Development_Test_Split_All_Classes_','',basename(review$final_split_path)))
  e<-readRDS(file.path('data/interim',paste0('Development_CV_Design_Evidence_',tag,'.rds')))
  path<-file.path('data/processed',paste0('Model_Data_',tag,'_',e$selection$design_id,'.rds'))
  list(model=read_prepared_model(path),model_path=path,review=review,
    split=readRDS(review$final_split_path))
}
commit_new_rds <- function(value,path) {
  if(file.exists(path)) stop('Output exists; inspect it or choose a new label: ',path)
  dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
  tmp<-paste0(path,'.partial');saveRDS(value,tmp)
  if(!file.rename(tmp,path)) stop('Could not commit ',path)
}
predict_final_rows <- function(final,raw,rows,batch_size=5000L) {
  stopifnot(length(rows)>0,all(final$requested_features %in% names(raw)))
  classes<-final$fitted$classes
  prob<-matrix(NA_real_,length(rows),length(classes),dimnames=list(NULL,classes))
  for(start in seq.int(1L,length(rows),by=batch_size)) {
    at<-seq.int(start,min(start+batch_size-1L,length(rows)))
    newdata<-as.data.frame(raw[rows[at],final$requested_features,with=FALSE])
    for(n in names(newdata)) {
      value<-suppressWarnings(as.numeric(newdata[[n]]))
      if(any(!is.na(newdata[[n]]) & is.na(value)))stop('Non-numeric predictor values in ',n)
      value[!is.finite(value)]<-NA_real_;newdata[[n]]<-value
    }
    prob[at,]<-final$fitted$learner$predict_newdata(newdata)$prob[,classes,drop=FALSE]
  }
  stopifnot(all(is.finite(prob)),all(abs(rowSums(prob)-1)<1e-5))
  prob
}
native_reserved_helpers <- function() {
  h<-new.env(parent=globalenv())
  for(expr in parse('scripts/preparation/02B_Calculate_Buffered_Pixel_Coverage.R')) {
    if(is.call(expr)&&identical(expr[[1]],as.name('<-'))&&is.symbol(expr[[2]])&&
      as.character(expr[[2]]) %in% c('make_pixel_squares','coverage_of'))eval(expr,h)
  }
  h$predict_one<-function(fitted,raw,rows,batch_size)
    predict_final_rows(list(fitted=fitted,requested_features=fitted$features),raw,rows,batch_size)
  h$prediction_tables<-function(raw,rows,probs,classes)transfer_prediction_tables(raw,rows,probs)
  h$score_predictions<-function(predictions,classes)
    score_transfer_view(predictions,sort(unique(c(classes,predictions$reference_class))),unique(predictions$reference_class))
  h$confusion_plot<-function(cm,title) {
    d<-as.data.table(as.table(cm));setnames(d,c('Reference','Predicted','count'))
    d[,pct:=if(sum(count)>0)100*count/sum(count) else NA_real_,by=Reference]
    ggplot(d,aes(Predicted,Reference,fill=pct))+geom_tile(colour='white')+
      geom_text(aes(label=ifelse(count>0,paste0(count,'\n',round(pct),'%'),'')),size=3)+
      scale_fill_gradient(low='white',high='#205B75',limits=c(0,100),na.value='#DDDDDD')+
      theme_minimal()+theme(axis.text.x=element_text(angle=45,hjust=1))+labs(title=title,fill='Row %')
  }
  h
}
