# Separate external assessment. Default check mode never predicts or scores.
library(data.table)
library(ggplot2)
source('scripts/lib/Mlr3_Training_Engine.R')
source('scripts/lib/Predictor_Cache.R')
source('scripts/lib/Development_Training_Workflow.R')
source('scripts/lib/Postdevelopment_Workflow.R')
run_mode <- 'check' # After review and GEE downloads: 'evaluate'.
main <- function() {
  cfg<-read_workflow_settings();paths<-postdevelopment_paths(cfg)
  stopifnot(run_mode %in% c('check','evaluate'))
  files_by_year<-lapply(c(2020,2021),function(year)
    independent_predictor_files(cfg$independent_predictor_dir,year,cfg$experiment))
  files<-unlist(files_by_year,use.names=FALSE)
  if(run_mode=='check') {
    expected<-unlist(lapply(seq_along(files_by_year),function(i) {
      if(length(files_by_year[[i]]))files_by_year[[i]] else
        file.path(cfg$independent_predictor_dir,paste0('Independent_',c(2020,2021)[i],'_',cfg$experiment,'.csv'))
    }),use.names=FALSE)
    print(data.table(required_input=c(paths$model,'data/interim/independent_prepared/Reference_Preparation.rds',expected),
      exists=file.exists(c(paths$model,'data/interim/independent_prepared/Reference_Preparation.rds',expected))))
    message('CHECK ONLY: no external prediction or accuracy. Both year files must use matching-year predictors and reviewed reference IDs.')
    return(invisible(NULL))
  }
  check_review_decisions(cfg)
  stopifnot(cfg$independent_reference_years_confirmed,cfg$independent_class_mapping_confirmed,
    all(lengths(files_by_year)>0L),all(file.exists(files)))
  final<-readRDS(paths$model)
  stopifnot(identical(final$selection$experiment,cfg$experiment),identical(final$selection$learner,cfg$learner))
  prep<-readRDS('data/interim/independent_prepared/Reference_Preparation.rds')
  stopifnot(setequal(final$training_sample_ids,prep$training_sample_ids),
    identical(prep$geometry_policy,cfg$independent_geography_policy))
  d<-rbindlist(lapply(files,fread),fill=TRUE)
  required<-c('observation_id','reference_id','Year','Classname','reference_kind','source_year',
    'source_tile','source_version','grid_crs','x_m','y_m','coverage_pct','buffered_coverage_pct',final$requested_features)
  stopifnot(all(required %in% names(d)),!anyDuplicated(d$observation_id),
    all(d$reference_id %in% prep$reference_ids),all(d$Year %in% c(2020,2021)),
    all(d$source_year==d$Year))
  expected<-prep$ledger[eligible==TRUE]
  j<-match(d$reference_id,expected$reference_id)
  stopifnot(!anyNA(j),all(d$Year==expected$Year[j]),all(d$Classname==expected$Classname[j]))
  d[,sample_id:=reference_id]
  stopifnot('embedding_status' %in% names(d))
  # Match training eligibility: complete embeddings; individual Sentinel values
  # may be missing and use the saved training-fitted imputer.
  d[,complete:=!is.na(embedding_status) & embedding_status=='complete']
  d[,cell_key:=paste(Year,grid_crs,round(x_m,6),round(y_m,6),sep='|')]
  bad<-d[,.(classes=uniqueN(Classname)),by=cell_key][classes>1,cell_key]
  d[,ambiguous_cell:=cell_key %in% bad]
  # Repeated source-tile exports of the same native reference pixel count once.
  setorder(d,Year,reference_id,observation_id)
  d[,duplicate_reference_cell:=duplicated(ifelse(reference_kind=='point',
    paste('point',cell_key),paste(reference_id,cell_key)))]
  views<-list();scores<-list();class_rows<-list()
  for(year in c(2020,2021))for(view in if(year==2020)'point' else c('interior','boundary_inclusive')) {
    keep<-d$Year==year & d$complete & !d$ambiguous_cell & !d$duplicate_reference_cell
    if(year==2021)keep<-keep & d$coverage_pct>=50 &
      if(view=='interior')d$buffered_coverage_pct>=50 else TRUE
    at<-which(keep);if(!length(at))stop('No usable external observations for ',year,' ',view)
    prob<-predict_final_rows(final,d,at)
    predictions<-transfer_prediction_tables(d,at,prob)
    key<-paste(year,view,sep='_');views[[key]]<-predictions
    for(level in if(year==2020)'pixel' else c('field','pixel')) {
      m<-score_transfer_view(predictions[[level]],sort(unique(c(final$fitted$classes,d$Classname))),unique(predictions[[level]]$reference_class))
      scores[[paste(key,level)]]<-data.table(Year=year,view=view,level=if(year==2020)'reference_point' else level,
        records=m$records,accuracy=m$accuracy,macro_f1=m$macro_f1)
      pc<-copy(m$per_class);pc[,`:=`(Year=year,view=view,level=level)];class_rows[[paste(key,level)]]<-pc
    }
  }
  attrition<-merge(expected[,.(reference_id,Year,Classname)],
    d[,.(exported_rows=.N,usable_predictor_rows=sum(complete & !ambiguous_cell & !duplicate_reference_cell)),by=reference_id],
    by='reference_id',all.x=TRUE)
  attrition[is.na(exported_rows),`:=`(exported_rows=0L,usable_predictor_rows=0L)]
  result<-list(selection=final$selection,scores=rbindlist(scores),per_class=rbindlist(class_rows),
    predictions=views,eligibility=d[,setdiff(names(d),final$requested_features),with=FALSE],
    reference_attrition=attrition,model_md5=tools::md5sum(paths$model),source_md5=tools::md5sum(files),
    interpretation='External reference transfer to 2020/2021. Common reference classes only; other predicted classes remain errors. Not direct validation of a 2025 map.')
  commit_new_rds(result,file.path(paths$independent,'Independent_Evaluation.rds'))
  fwrite(result$scores,file.path(paths$independent,'Independent_Metrics.csv'))
  fwrite(result$per_class,file.path(paths$independent,'Independent_Class_Metrics.csv'))
  fwrite(attrition,file.path(paths$independent,'Independent_Reference_Attrition.csv'))
  print(result$scores)
}
main()
