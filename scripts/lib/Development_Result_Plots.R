# Reports from saved development evaluations only; never fit models or score test data.
write_development_result_pdf <- function(directory) {
  x<-readRDS(file.path(directory,'Evaluation_Results.rds'))
  scores<-copy(x$metrics);pc<-copy(x$per_class);b<-copy(x$benchmark)
  stopifnot(length(x$fit_paths)==45L,length(x$evaluation_paths)==81L,
    all(is.finite(scores$macro_f1)),all(is.finite(scores$accuracy)))
  learners<-c('random_forest','xgboost','svm_linear')
  names_learners<-c('Random Forest','XGBoost','Linear SVM')
  pretty_learner<-function(z)factor(z,levels=learners,labels=names_learners)
  pdf(file.path(directory,'Development_Results_Review.pdf'),width=14,height=10)
  tryCatch({
    d<-scores[evaluation_type=='spatial' & view=='full']
    long<-melt(d,id.vars=c('learner','outer_fold','level'),measure.vars=c('macro_f1','accuracy'),
      variable.name='metric',value.name='score')
    long[,learner:=pretty_learner(learner)]
    long[,metric:=factor(metric,levels=c('macro_f1','accuracy'),labels=c('Macro-F1','Overall accuracy'))]
    stats<-long[,.(mean=mean(score),sd=sd(score)),by=.(learner,level,metric)]
    print(ggplot(stats,aes(learner,mean))+
      geom_col(fill='#BBD4CF',width=.6)+
      geom_errorbar(aes(ymin=pmax(0,mean-sd),ymax=pmin(1,mean+sd)),width=.15)+
      geom_point(data=long,aes(y=score,shape=factor(outer_fold)),size=2.5,
        position=position_dodge(width=.22),colour='#20566F')+
      geom_text(aes(label=sprintf('%.3f',mean)),vjust=-1.4,size=4)+
      facet_grid(level~metric)+coord_cartesian(ylim=c(0,1))+theme_minimal(base_size=12)+
      labs(title=paste('1.',paste(unique(scores$experiment),collapse=', '),': spatial outer-fold performance'),
        subtitle='Three-fold mean and SD; points show individual folds.',
        x=NULL,y='Score',shape='Outer fold'))
    d<-pc[grepl('^spatial_fold_',partition_id)&view=='full',
      .(mean_fold_f1=mean(f1,na.rm=TRUE)),by=.(Classname,learner,level)]
    d[,learner:=pretty_learner(learner)]
    print(ggplot(d,aes(learner,Classname,fill=mean_fold_f1))+geom_tile(colour='white')+
      geom_text(aes(label=sprintf('%.3f',mean_fold_f1)),size=3.6)+facet_wrap(~level,nrow=1)+
      scale_fill_gradient(low='#FFF8EE',high='#47958D',limits=c(0,1))+theme_minimal()+
      labs(title='2. Spatial class F1',
        subtitle='Mean across three outer folds.',x=NULL,y=NULL,fill='F1'))
    d<-pc[grepl('^spatial_fold_',partition_id)&view=='full'&level=='field',
      .(reference_fields=sum(reference_records),predicted_fields=sum(predicted_records),
        correct_fields=sum(correct_records)),by=.(Classname,learner)]
    d[,`:=`(Precision=ifelse(predicted_fields>0,correct_fields/predicted_fields,NA_real_),
      Recall=correct_fields/reference_fields)]
    long<-melt(d,id.vars=c('Classname','learner'),measure.vars=c('Precision','Recall'),
      variable.name='metric',value.name='score');long[,learner:=pretty_learner(learner)]
    print(ggplot(long,aes(learner,Classname,fill=score))+geom_tile(colour='white')+
      geom_text(aes(label=ifelse(is.na(score),'-',sprintf('%.3f',score))),size=3.6)+
      facet_wrap(~metric,nrow=1)+scale_fill_gradient(low='#FFF8EE',high='#47958D',limits=c(0,1),na.value='#DDDDDD')+
      theme_minimal()+labs(title='3. Spatial field precision and recall',
        subtitle='Calculated from counts combined across all three outer folds.',
        x=NULL,y=NULL,fill='Score'))
    for(metric in c('mean_macro_f1','mean_accuracy')) {
      d<-b[evaluation_type!='spatial'&level=='field']
      d[,`:=`(learner=pretty_learner(learner),direction=paste(training_year,'to',validation_year),
        assessment=factor(evaluation_type,levels=c('temporal','spatio_temporal'),labels=c('Temporal','Spatio-temporal')),
        view=factor(view,levels=c('full','shared_seven'),labels=c('All target classes','Seven shared classes')))]
      print(ggplot(d,aes(learner,direction,fill=.data[[metric]]))+geom_tile(colour='white')+
        geom_text(aes(label=sprintf('%.3f',.data[[metric]])),size=3.6)+facet_grid(view~assessment)+
        scale_fill_gradient(low='#FFF8EE',high='#47958D',limits=c(0,1))+theme_minimal()+
        labs(title=paste(if(metric=='mean_macro_f1') '4.' else '5.','Year transfer: field',
          if(metric=='mean_macro_f1') 'macro-F1' else 'overall accuracy'),
          subtitle='Spatio-temporal values are means across three geographic folds.',
          x=NULL,y='Training year to validation year',fill='Score',
          caption='Shared-class scores use the same models; predictions outside those seven classes count as errors.'))
    }
    # Show where the target contains reference classes not learned in source training.
    meta<-unique(scores[,.(partition_id,evaluation_type,training_year,validation_year,outer_fold)])
    unseen<-merge(pc[level=='field'&view=='full'&learner=='xgboost'&reference_records>0],meta,by='partition_id')
    absent<-unseen[evaluation_type!='spatial',.(reference_fields=sum(reference_records),
      fields_in_unseen_classes=sum(reference_records[absent_from_training])),
      by=.(evaluation_type,training_year,validation_year)]
    absent[,pct:=100*fields_in_unseen_classes/reference_fields]
    absent[,`:=`(direction=paste(training_year,'to',validation_year),
      assessment=factor(evaluation_type,levels=c('temporal','spatio_temporal'),labels=c('Temporal','Spatio-temporal')))]
    print(ggplot(absent,aes(assessment,direction,fill=pct))+geom_tile(colour='white')+
      geom_text(aes(label=sprintf('%s / %s fields\n%.1f%%',fields_in_unseen_classes,reference_fields,pct)),size=4)+
      scale_fill_gradient(low='#F4F7F5',high='#DFA974')+theme_minimal()+
      labs(title='6. Target reference classes absent from training',
        subtitle='Counts and percentages of validation fields; spatio-temporal counts combine three folds.',
        x=NULL,y='Training year to validation year',fill='Fields (%)'))
    # Appendix: complete field-level confusion counts, pooled only within matching directions.
    keys<-names(x$confusion)[grepl('__field__full$',names(x$confusion))]
    stopifnot(length(keys)==39L)
    for(i in seq_along(keys)) {
      key<-keys[i];cm<-x$confusion[[key]]
      a<-strsplit(key,'__',fixed=TRUE)[[1]]
      d<-as.data.table(as.table(cm));setnames(d,c('Reference','Predicted','count'))
      d[,pct:=if(sum(count)>0)100*count/sum(count) else NA_real_,by=Reference]
      title<-paste(a[1],if(a[1]=='spatial') 'all years' else paste(a[2],'to',a[3]),names_learners[match(a[5],learners)],sep=' | ')
      print(ggplot(d,aes(Predicted,Reference,fill=pct))+geom_tile(colour='white')+
        geom_text(aes(label=ifelse(count>0,paste0(count,'\n',round(pct),'%'),'')),size=3)+
        scale_fill_gradient(low='white',high='#205B75',limits=c(0,100),na.value='#DDDDDD')+
        theme_minimal()+theme(axis.text.x=element_text(angle=45,hjust=1))+
        labs(title=paste('Appendix',i,'of',length(keys),'|',title),
          subtitle='Field counts and row percentages. Grey cells: no reference fields.',
          fill='Row %'))
    }
  },finally=dev.off())
  message('Development results PDF: 6 summary pages + 39 field confusion matrices. No fits.')
}
