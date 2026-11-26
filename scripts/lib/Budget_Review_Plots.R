# Read-only visualisation of the completed fixed-setting budget screen.
write_budget_choice_pdf <- function(directory) {
  d<-data.table::fread(file.path(directory,'Screen_Budget_Summary.csv'))
  d[,evaluation:=factor(evaluation_type,levels=c('spatial','temporal','spatio_temporal'),
    labels=c('Spatial pool 01','2025 temporal pool 12','2025 spatio-temporal pool 13'))]
  d[,learner:=factor(learner,levels=c('random_forest','xgboost','svm_linear'),
    labels=c('Random Forest','XGBoost','Linear SVM'))]
  d[,budget_factor:=factor(budget,levels=c(1000,2000,5000))]
  stopifnot(nrow(d)==27,all(is.finite(d$mean_field_f1)))
  pdf(file.path(directory,'Class_Budget_Screen_Curves.pdf'),width=14,height=10)
  tryCatch({
    print(ggplot(d,aes(budget_factor,mean_field_f1,group=1))+
      geom_col(aes(fill=budget==1000),width=.6)+
      geom_errorbar(aes(ymin=pmax(0,mean_field_f1-sd_field_f1),
        ymax=pmin(1,mean_field_f1+sd_field_f1)),width=.15)+
      geom_text(aes(label=sprintf('%.3f',mean_field_f1)),vjust=-.55,size=3.8)+
      facet_grid(learner~evaluation)+scale_fill_manual(values=c('FALSE'='#BCCBD0','TRUE'='#287F78'),guide='none')+
      coord_cartesian(ylim=c(0,.65))+theme_minimal(base_size=12)+
      labs(title='Budget selection evidence: inner-validation field macro-F1',
        subtitle='06A: compare budgets with fixed parameters; no tuner chooses the budget. Green = subsequently selected 1,000. Error bars = +/- SD.',
        x='Maximum selected pixels per class',y='Mean inner-validation field macro-F1',
        caption='Three example source training pools. These are not outer-fold performance or cross-year transfer scores.\nScript 06 subsequently tunes parameters at budget 1,000 and reports outer evaluation separately. Spatial SVM improves at 5,000; no universal optimum is established.'))
    metrics<-c('mean_field_oa','mean_pixel_f1','mean_pixel_oa')
    z<-data.table::melt(d,id.vars=c('evaluation','learner','budget'),measure.vars=metrics,
      variable.name='metric',value.name='score')
    z[,metric:=factor(metric,levels=metrics,labels=c('Field OA','Pixel macro-F1','Pixel OA'))]
    print(ggplot(z,aes(budget,score,colour=learner,group=learner))+
      geom_vline(xintercept=1000,colour='#287F78',linetype='dashed')+
      geom_line()+geom_point()+facet_grid(metric~evaluation)+
      scale_x_continuous(breaks=c(1000,2000,5000))+coord_cartesian(ylim=c(0,1))+theme_minimal()+
      labs(title='Budget selection evidence: additional inner-validation metrics',
        subtitle='These source-pool inner scores support the budget decision; final outer evaluation is reported separately in Script 06.',
        x='Maximum selected pixels per class',y='Score',colour='Learner',
        caption='Larger budgets can improve OA while reducing macro-F1. Exact scores are in Screen_Budget_Summary.csv. Reserved test data were not used.'))
    sizes<-unique(d[,.(evaluation,budget,budget_factor,mean_training_pixels)])
    stopifnot(nrow(sizes)==9L)
    print(ggplot(sizes,aes(budget_factor,mean_training_pixels,fill=budget==1000))+
      geom_col(width=.65)+geom_text(aes(label=format(round(mean_training_pixels),big.mark=',',trim=TRUE)),vjust=-.5)+
      facet_wrap(~evaluation,nrow=1)+
      scale_fill_manual(values=c('FALSE'='#BCCBD0','TRUE'='#287F78'),guide='none')+
      scale_y_continuous(expand=expansion(mult=c(0,.15)))+theme_minimal()+
      labs(title='Actual training sample sizes behind each budget',
        subtitle='Mean total sampled pixels across inner training splits. All learners use the same IDs within each split/budget.',
        x='Maximum selected pixels per class',y='Mean selected training pixels',
        caption='Small classes contribute all eligible pixels up to the cap; every training field contributes at least one.\nThe 1,000 budget is a practical performance/sample-size compromise, not an equal 1,000 pixels for every class or proof of optimality.'))
  },finally=dev.off())
  message('Budget visual review refreshed from summary CSV; no fits or data artifacts changed.')
}
