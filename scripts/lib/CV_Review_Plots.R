# Read-only visual review of the saved development CV design.
write_cv_review_pdf <- function(e,cv,fields,out) {
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  fmt<-function(x)format(round(x,2),big.mark=',',trim=TRUE,scientific=FALSE)
  text_page<-function(title,lines) {
    grid::grid.newpage()
    grid::grid.text(title,x=.05,y=.94,just='left',gp=grid::gpar(fontsize=21,fontface='bold',col='#20566F'))
    grid::grid.text(paste(lines,collapse='\n'),x=.05,y=.86,just=c('left','top'),
      gp=grid::gpar(fontsize=12,lineheight=1.4))
  }
  d<-copy(e$comparison);d[,selected:=design_id==cv$design_id]
  stopifnot(nrow(d)==64,sum(d$selected)==1L)
  settings<-cv$settings
  pdf(file.path(out,'Development_CV_Visual_Review.pdf'),width=14,height=10)
  tryCatch({
    for(metric in c('minimum_validation_fields_per_class','average_training_field_loss_pct')) {
      a<-copy(d);a[,`:=`(block=factor(block_size_m/1000),gap=factor(separation_m),fold_count=paste(folds,'folds'))]
      print(ggplot(a,aes(gap,block,fill=.data[[metric]]))+geom_tile(colour='white')+
        geom_text(aes(label=round(.data[[metric]],2)),size=3.4)+
        geom_tile(data=a[selected==TRUE],fill=NA,colour='#D45A22',linewidth=1.7)+
        facet_wrap(~fold_count,nrow=1)+scale_fill_gradient(low='#EEF5F4',high='#46938B')+
        theme_minimal(base_size=12)+labs(title=if(metric=='minimum_validation_fields_per_class')
          '1. Smallest validation-class count across all outer folds' else '2. Training fields excluded by the separation gap (%)',
          subtitle='2,943 development fields | Selected: 10 km blocks | 3 folds | 250 m gap (orange outline)',
          x='Separation gap (m)',y='CV allocation block size (km)',
          fill=if(metric=='minimum_validation_fields_per_class') 'Minimum\nfield count' else 'Field loss\n(%)',
          caption=if(metric=='minimum_validation_fields_per_class')
            'Smallest class count across the held-out folds, with years combined.' else
            'Percentage of candidate training-field appearances excluded across outer rounds.'))
    }
    a<-copy(e$per_run[folds==3 & separation_m==250])
    z<-melt(a,id.vars=c('block_size_m','validation_fold'),
      measure.vars=c('minimum_training_fields_per_class','minimum_validation_fields_per_class'),
      variable.name='role',value.name='minimum_fields')
    z[,`:=`(role=ifelse(role=='minimum_training_fields_per_class','Training','Outer validation'),
      block=factor(paste0(block_size_m/1000,' km'),levels=c('1 km','2 km','5 km','10 km')))]
    print(ggplot(z,aes(factor(validation_fold),minimum_fields,fill=block))+
      geom_col(position='dodge')+
      geom_text(aes(label=minimum_fields),position=position_dodge(.9),vjust=-.4,size=3.5)+
      facet_wrap(~role,nrow=1)+scale_fill_manual(values=c('#B7C8D5','#90B8AD','#D4A660','#287F78'))+
      scale_y_continuous(expand=expansion(mult=c(0,.15)))+theme_minimal()+
      labs(title='3. Minimum class support in each outer round: all block sizes',
        subtitle='Three folds; 250 m gap. Values show the smallest class in each set.',
        x='Outer round (number = held-out fold)',y='Minimum fields in any class',fill='Block size'))
    z<-melt(cv$per_run_summary,id.vars='validation_fold',
      measure.vars=c('training_fields','validation_fields','embargo_fields','training_pixels','validation_pixels','embargo_pixels'),
      variable.name='measure',value.name='count')
    print(ggplot(z,aes(factor(validation_fold),count))+geom_col(fill='#287F78')+
      geom_text(aes(label=fmt(count)),vjust=-.4,size=3.8)+facet_wrap(~measure,scales='free_y',ncol=3)+
      scale_y_continuous(expand=expansion(mult=c(0,.16)))+theme_minimal()+
      labs(title='4. Selected design: actual counts in each outer round',x='Held-out validation fold',y='Records',
        subtitle='After the separation gap; before training-pixel sampling.'))
    for(metric in c('fields','pixels')) {
      z<-copy(cv$class_fold_support[role %in% c('training','validation')])
      print(ggplot(z,aes(factor(validation_fold),Classname,fill=.data[[metric]]))+
        geom_tile(colour='white')+geom_text(aes(label=fmt(.data[[metric]])),size=3.4)+
        facet_wrap(~role,nrow=1)+scale_fill_gradient(low='#F5F8F7',high='#47958D')+theme_minimal()+
        labs(title=paste(if(metric=='fields') '5.' else '6.','Class support by outer round:',metric),
          x='Held-out validation fold',y=NULL,fill=metric))
    }
    a<-cv$field_fold_assignments
    geo<-sf::st_transform(fields[match(a$sample_id,fields$sample_id),],32630)
    pts<-suppressWarnings(sf::st_point_on_surface(geo));pts$fold<-factor(a$fold)
    print(ggplot(pts)+geom_sf(aes(colour=fold),size=.8,alpha=.65)+theme_minimal()+
      scale_colour_manual(values=c('#287F78','#D38A30','#7B67A7'))+
      labs(title='7. Geographic distribution of the three development folds',colour='Fold',
        subtitle='One marker per development field.'))
    a<-copy(cv$inner_support_summary)
    setorder(a,outer_round,inner_round)
    a[,training_fold:=6L-outer_round-validation_fold_label]
    stopifnot(nrow(a)==6L,all(a$training_fold %in% 1:3),
      all(a$training_fold!=a$outer_round),all(a$training_fold!=a$validation_fold_label))
    grid::grid.newpage()
    grid::grid.text("8. Inner training and validation counts",x=.05,y=.94,
      just="left",gp=grid::gpar(fontsize=21,fontface="bold",col="#20566F"))
    grid::grid.text("The outer fold stays aside. The other two folds swap training and validation roles.",
      x=.05,y=.88,just="left",gp=grid::gpar(fontsize=12))
    xpos<-c(.08,.20,.34,.48,.62,.76,.90)
    headers<-c("Outer fold\nheld out","Inner\nround","Training\nfold","Training fields\nafter inner gap",
      "Validation\nfold","Validation\nfields","Removed from\ninner training")
    grid::grid.rect(x=.5,y=.78,width=.96,height=.08,gp=grid::gpar(fill="#20566F",col=NA))
    for(j in seq_along(xpos)) grid::grid.text(headers[j],x=xpos[j],y=.78,
      gp=grid::gpar(fontsize=11,fontface="bold",col="white"))
    for(i in seq_len(nrow(a))) {
      y<-.69-(i-1)*.085
      grid::grid.rect(x=.5,y=y,width=.96,height=.08,
        gp=grid::gpar(fill=if(a$outer_round[i] %% 2) "#EDF5F3" else "#FAFAFA",col=NA))
      values<-c(a$outer_round[i],a$inner_round[i],a$training_fold[i],fmt(a$training_fields[i]),
        a$validation_fold_label[i],fmt(a$validation_fields[i]),fmt(a$gap_excluded_fields[i]))
      for(j in seq_along(xpos)) grid::grid.text(values[j],x=xpos[j],y=y,gp=grid::gpar(fontsize=13))
    }
    grid::grid.text("Training counts exclude both outer and inner separation gaps.",
      x=.05,y=.11,just="left",gp=grid::gpar(fontsize=10))
    grid::grid.text("Spatial CV, with all three years combined.",
      x=.05,y=.065,just="left",gp=grid::gpar(fontsize=10,col="#555555"))

    transfer_path<-file.path('output/development_transfer',basename(out),
      'Development_Transfer_Partition_Summary.csv')
    transfer<-fread(transfer_path)
    stopifnot(nrow(transfer)==27L,!anyDuplicated(transfer$partition_id),
      sum(transfer$evaluation_type=="spatial")==3L,
      sum(transfer$evaluation_type=="temporal")==6L,
      sum(transfer$evaluation_type=="spatio_temporal")==18L)
    shown<-character()
    partition_page<-function(rows,title,subtitle,footer) {
      shown<<-c(shown,rows$partition_id)
      grid::grid.newpage()
      grid::grid.text(title,x=.035,y=.95,just="left",
        gp=grid::gpar(fontsize=20,fontface="bold",col="#20566F"))
      grid::grid.text(subtitle,x=.035,y=.90,just="left",gp=grid::gpar(fontsize=11))
      xpos<-c(.055,.18,.315,.425,.565,.70,.81,.94)
      headers<-c("Round /\nheld-out fold","TRAIN\nyear | folds","Training\nfields","Training\npixels",
        "VALIDATE\nyear | fold(s)","Validation\nfields","Validation\npixels","Gap-excluded\ntraining fields")
      grid::grid.rect(x=.5,y=.81,width=.97,height=.09,gp=grid::gpar(fill="#20566F",col=NA))
      for(j in seq_along(xpos)) grid::grid.text(headers[j],x=xpos[j],y=.81,
        gp=grid::gpar(fontsize=10,fontface="bold",col="white"))
      for(i in seq_len(nrow(rows))) {
        row<-rows[i];y<-.70-(i-1)*.09
        is_spatial<-row$evaluation_type=="spatial"
        is_temporal<-row$evaluation_type=="temporal"
        training_folds<-if(is_temporal) "all folds" else paste(setdiff(1:3,row$outer_fold),collapse=" + ")
        validation_folds<-if(is_temporal) "all folds" else paste("fold",row$outer_fold)
        train_year<-if(is_spatial) "2023-2025" else as.character(row$training_year)
        validation_year<-if(is_spatial) "2023-2025" else as.character(row$validation_year)
        grid::grid.rect(x=.5,y=y,width=.97,height=.085,
          gp=grid::gpar(fill=if(i %% 2) "#EDF5F3" else "#F7F8FA",col=NA))
        values<-c(if(is_temporal) "-" else row$outer_fold,
          paste(train_year,training_folds,sep="\n"),fmt(row$training_fields),fmt(row$training_pixels),
          paste(validation_year,validation_folds,sep="\n"),fmt(row$validation_fields),
          fmt(row$validation_pixels),fmt(row$embargo_fields))
        for(j in seq_along(xpos)) grid::grid.text(values[j],x=xpos[j],y=y,
          gp=grid::gpar(fontsize=11,lineheight=1.2))
      }
      grid::grid.text(footer,x=.035,y=.10,just="left",gp=grid::gpar(fontsize=10))
      grid::grid.text("5 m buffer | >=50% coverage | Counts after outer separation, before training sampling.",
        x=.035,y=.055,just="left",gp=grid::gpar(fontsize=10,col="#555555"))
    }
    partition_page(transfer[evaluation_type=="spatial"][order(outer_fold)],
      "9. Spatial: all three outer rounds",
      "All years pooled. One geographic fold held out; the other two supply training data.",
      "250 m gap; exclusions apply to the training set in each round.")
    partition_page(transfer[evaluation_type=="temporal"][order(training_year,validation_year)],
      "10. Temporal: all six year directions",
      "Train on one year across all folds; validate separately on each other year across all folds.",
      "Locations may recur across years. Each source-year model predicts both target years.")
    for(year in sort(unique(transfer$training_year[!is.na(transfer$training_year)]))) {
      rows<-transfer[evaluation_type=="spatio_temporal" & training_year==year][order(validation_year,outer_fold)]
      partition_page(rows,sprintf("%s. Spatio-temporal: training year %s",11+match(year,c(2023,2024,2025))-1,year),
        "Train outside the held-out fold in the source year; validate inside that fold in a different year.",
        "Gap exclusions count source-year fields. Each training set is reused for both target years.")
    }
    stopifnot(length(shown)==27L,!anyDuplicated(shown),setequal(shown,transfer$partition_id))
  },finally=dev.off())
  message('Saved development CV visual review: ',out)
}
