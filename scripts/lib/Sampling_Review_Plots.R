# Visualise saved Script 04 sampling tables. No resampling or model fitting.
write_sampling_review_pdf <- function(directory) {
  counts<-data.table::fread(file.path(directory,'Class_Budget_Counts_And_Weights.csv'))
  plan<-data.table::fread(file.path(directory,'Class_Budget_Feasibility.csv'))
  runs<-data.table::fread(file.path(directory,'Development_Evaluation_Sampling_Summary.csv'))
  stopifnot(all(counts$represented_fields==counts$training_fields),
    all(counts$selected_pixels==pmin(counts$available_pixels,counts$class_budget)),
    !anyDuplicated(counts[,.(training_pool_id,class_budget,Classname)]))
  fmt<-function(x)format(x,big.mark=',',trim=TRUE,scientific=FALSE)
  meta<-runs[!duplicated(training_pool_id)]
  meta[,short_type:=fifelse(evaluation_type=='spatial','Spatial',
    fifelse(evaluation_type=='temporal','Temporal','Spatio-temporal'))]
  meta[,year:=ifelse(evaluation_type=='spatial','all years',sub('^[^_]+_([0-9]+)_.*','\\1',partition_id))]
  meta[,fold:=ifelse(evaluation_type=='temporal','all folds',paste('hold out',sub('.*_fold_','',partition_id)))]
  meta[,pool_label:=paste(sub('training_pool_','Pool ',training_pool_id),short_type,year,fold,sep='\n')]
  labels<-setNames(meta$pool_label,meta$training_pool_id)
  pdf(file.path(directory,'Training_Sample_Construction.pdf'),width=15,height=10)
  tryCatch({
    grid::grid.newpage()
    grid::grid.text('1. How Script 04 prepares each training sample',x=.04,y=.95,just='left',
      gp=grid::gpar(fontsize=22,fontface='bold',col='#20566F'))
    steps<-c('Eligible training pixels\nAfter buffering, predictor-availability checks and the relevant outer gap',
      'Separate candidates by class\nTry each feasible budget: 100 / 200 / 500 / 1,000 / 2,000 / 5,000',
      'Select one random pixel from every training field\nSkip budgets too small to include every field within a class',
      'Randomly add remaining pixels without replacement\nStop at the class budget, or use all pixels if the class has fewer',
      'Save selected pixel IDs and class weights\nThe same IDs are reused across learners and predictor experiments')
    for(i in seq_along(steps)) {
      y<-.82-(i-1)*.145
      grid::grid.roundrect(x=.5,y=y,width=.83,height=.105,
        gp=grid::gpar(fill=if(i%%2)'#E5F1EC' else '#EDF2F6',col='#43877E'))
      grid::grid.text(steps[i],x=.5,y=y,gp=grid::gpar(fontsize=13,lineheight=1.3))
      if(i<5)grid::grid.lines(x=c(.5,.5),y=c(y-.056,y-.085),
        arrow=grid::arrow(length=grid::unit(.10,'inches')))
    }
    grid::grid.text('Validation follows a separate path: retain all eligible validation pixels; do not sample or balance them.',
      x=.04,y=.075,just='left',gp=grid::gpar(fontsize=12,fontface='bold',col='#20566F'))
    grid::grid.text('These are outer-training preparation samples. Script 06 repeats sampling and weight calculation inside each inner training split.',
      x=.04,y=.035,just='left',gp=grid::gpar(fontsize=10))
    z<-copy(plan)
    z[,pool:=factor(training_pool_id,levels=meta$training_pool_id)]
    print(ggplot(z,aes(factor(class_budget),pool,fill=feasible))+
      geom_tile(colour='white')+geom_text(aes(label=ifelse(feasible,'OK','Skip')),size=3.5)+
      scale_fill_manual(values=c('TRUE'='#A5CDBE','FALSE'='#E9DEDC'),guide='none')+
      scale_y_discrete(labels=setNames(paste(sub('training_pool_','Pool ',meta$training_pool_id),meta$short_type,meta$year,meta$fold),meta$training_pool_id))+
      theme_minimal()+labs(title='2. Which candidate budgets can include every training field?',
        subtitle='OK = feasible; Skip = budget is smaller than the number of training fields in at least one class.',
        x='Candidate maximum pixels per class',y=NULL,
        caption='Script 04 prepares all feasible budgets; it does not choose one from model performance.'))
    ex<-counts[training_pool_id=='training_pool_01' & class_budget==1000][order(Classname)]
    grid::grid.newpage()
    grid::grid.text('3. Actual example: spatial training pool 01, class budget 1,000',x=.035,y=.95,
      just='left',gp=grid::gpar(fontsize=21,fontface='bold',col='#20566F'))
    grid::grid.text('Budget 1,000 is shown as the later-used example; Script 04 also prepared other feasible budgets.',
      x=.035,y=.90,just='left',gp=grid::gpar(fontsize=11))
    xpos<-c(.13,.34,.49,.65,.79,.93)
    heads<-c('Class','Eligible\npixels','Training\nfields','Selected\npixels','Fields\nrepresented','Per-pixel\nclass weight')
    grid::grid.rect(x=.5,y=.81,width=.97,height=.08,gp=grid::gpar(fill='#20566F',col=NA))
    for(j in seq_along(xpos))grid::grid.text(heads[j],x=xpos[j],y=.81,
      gp=grid::gpar(fontsize=11,fontface='bold',col='white'))
    for(i in seq_len(nrow(ex))) {
      y<-.735-(i-1)*.05
      grid::grid.rect(x=.5,y=y,width=.97,height=.048,gp=grid::gpar(fill=if(i%%2)'#EDF5F3' else '#FAFAFA',col=NA))
      values<-c(ex$Classname[i],fmt(ex$available_pixels[i]),ex$training_fields[i],
        fmt(ex$selected_pixels[i]),ex$represented_fields[i],sprintf('%.3f',ex$inverse_frequency_weight[i]))
      for(j in seq_along(xpos))grid::grid.text(values[j],x=xpos[j],y=y,gp=grid::gpar(fontsize=11))
    }
    grid::grid.text('Weight = total selected pixels / (number of observed training classes x selected pixels in that class).',
      x=.035,y=.15,just='left',gp=grid::gpar(fontsize=11))
    grid::grid.text('Smaller sampled classes receive greater per-pixel weight. Weights change influence; they do not create more observations.',
      x=.035,y=.105,just='left',gp=grid::gpar(fontsize=10))
    grid::grid.text('These are outer-training planning weights; inner tuning recalculates weights from each inner training sample.',
      x=.035,y=.06,just='left',gp=grid::gpar(fontsize=10))
    for(metric in c('represented_fields','selected_pixels')) {
      z<-counts[class_budget==1000]
      z<-merge(CJ(training_pool_id=meta$training_pool_id,Classname=sort(unique(counts$Classname))),z,
        by=c('training_pool_id','Classname'),all.x=TRUE)
      z[,pool:=factor(training_pool_id,levels=meta$training_pool_id)]
      print(ggplot(z,aes(pool,Classname,fill=.data[[metric]]))+
        geom_tile(colour='white')+geom_text(aes(label=ifelse(is.na(.data[[metric]]),'-',.data[[metric]])),size=3.1)+
        scale_fill_gradient(low='#F2F7F5',high='#4B9B8B',na.value='#DDDDDD')+
        scale_x_discrete(labels=labels)+theme_minimal()+theme(axis.text.x=element_text(size=8))+
        labs(title=if(metric=='represented_fields') '4. Fields contributing to each prepared training sample' else
          '5. Pixels selected for each class and training pool',
          subtitle='All 15 pools at budget 1,000. Grey / dash = class absent from that source training pool.',
          x=NULL,y=NULL,fill=if(metric=='represented_fields') 'Fields' else 'Pixels',
          caption=if(metric=='represented_fields') 'Every eligible field contributes: represented-field counts equal candidate training-field counts in the saved samples.' else
            'Class totals can be below 1,000 when fewer pixels are available. These are outer samples, not the smaller samples fitted during inner tuning.'))
    }
  },finally=dev.off())
  message('Sampling-construction PDF generated from saved tables; no samples regenerated.')
}
