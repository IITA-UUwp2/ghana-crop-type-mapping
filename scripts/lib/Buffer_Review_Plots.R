# Plot saved coverage results only; never change selections or diagnostic RDS files.
write_buffer_review_pdf <- function(coverage,by_class,field_path,registry_path,report_dir,overall,selection) {
  library(sf)
  candidates <- coverage$pixel_coverage[,.(n=.N,
    n0=sum(coverage_buffer_0m_pct>=50),n5=sum(coverage_buffer_5m_pct>=50),
    n10=sum(coverage_buffer_10m_pct>=50)),by=sample_id]
  candidates <- candidates[n0>n5 & n5>n10 & n10>0 & n<=60][order(n,sample_id)]
  stopifnot(nrow(candidates)>0)
  id <- candidates$sample_id[1]
  v <- coverage$pixel_coverage[sample_id==id]
  registry <- fread(registry_path,select=c('observation_id','grid_crs','x_m','y_m'))
  pos <- match(v$observation_id,registry$observation_id)
  stopifnot(!anyNA(pos),uniqueN(registry$grid_crs[pos])==1L)
  centres <- registry[pos]
  fields <- st_read(field_path,quiet=TRUE)
  f <- st_transform(fields[fields$sample_id==id,],centres$grid_crs[1])
  shapes <- lapply(seq_len(nrow(centres)),function(i) {
    x<-centres$x_m[i];y<-centres$y_m[i]
    st_polygon(list(matrix(c(x-5,y-5,x+5,y-5,x+5,y+5,x-5,y+5,x-5,y-5),ncol=2,byrow=TRUE)))
  })
  squares <- st_sf(geometry=st_sfc(shapes,crs=st_crs(f)))
  sq <- list();boundaries<-list();cores<-list()
  for(b in c(0,5,10)) {
    keep <- v[[paste0('coverage_buffer_',b,'m_pct')]]>=50
    label <- paste0(b,' m inward buffer\n',sum(keep),' of ',nrow(v),' pixels qualify')
    z <- squares;z$panel<-label;z$status<-ifelse(keep,'Qualifies (>=50%)','Below 50%')
    sq[[as.character(b)]]<-z
    a <- st_sf(panel=label,geometry=st_geometry(f));boundaries[[as.character(b)]]<-a
    a <- st_sf(panel=label,geometry=if(b==0)st_geometry(f) else st_buffer(st_geometry(f),-b))
    cores[[as.character(b)]]<-a
  }
  sq<-do.call(rbind,sq);boundaries<-do.call(rbind,boundaries);cores<-do.call(rbind,cores)
  sq$panel<-factor(sq$panel,levels=unique(sq$panel))
  intro <- ggplot()+geom_sf(data=sq,aes(fill=status),colour='#888888',alpha=.7)+
    geom_sf(data=boundaries,fill=NA,colour='#222222',linewidth=.8)+
    geom_sf(data=cores,fill=NA,colour='#16713F',linetype='dashed',linewidth=1)+
    facet_wrap(~panel,nrow=1)+
    scale_fill_manual(values=c('Qualifies (>=50%)'='#6BAFCA','Below 50%'='#EEEEEE'))+
    theme_minimal()+theme(legend.position='bottom',axis.text=element_blank(),axis.ticks=element_blank())+
    labs(title=paste('How inward buffering changes pixel eligibility |',id,'|',v$Classname[1]),
      subtitle='Black: original field. Dashed green: remaining interior. Fixed squares: original 10 x 10 m pixel footprints.',
      fill=NULL,x=NULL,y=NULL,
      caption='Illustrative development field selected to show decreasing retention, not a typical-field estimate.\nOnly original registered pixels are shown. Coverage classifications use saved 02B results; pixel centres never move.')
  plots <- lapply(c('retained_field_pct','retained_pixel_pct'),function(metric)
    ggplot(by_class,aes(x=factor(buffer_m),y=.data[[metric]],
      group=factor(coverage_threshold_pct),colour=factor(coverage_threshold_pct)))+
      geom_line()+geom_point()+facet_wrap(~Classname)+scale_y_continuous(limits=c(0,100))+
      theme_bw()+labs(x='Inward buffer (m)',y=if(metric=='retained_field_pct')
        'Development fields retained (%)' else 'Development pixels retained (%)',colour='Coverage threshold (%)'))
  pdf(file.path(report_dir,'Development_Buffer_Retention.pdf'),width=11,height=8)
  tryCatch({
    print(intro)
    for(p in plots)print(p)
    chosen <- overall[buffer_m==selection$buffer_m &
      coverage_threshold_pct==selection$coverage_threshold_pct]
    stopifnot(nrow(chosen)==1L,
      chosen$lost_fields==chosen$empty_core_fields+chosen$nonempty_core_no_pixel_fields,
      chosen$baseline_fields==chosen$retained_fields+chosen$lost_fields)
    fmt <- function(x)format(x,big.mark=',',trim=TRUE,scientific=FALSE)
    grid::grid.newpage()
    grid::grid.text('Selected buffer: counts, exclusions and interpretation',
      x=.06,y=.93,just='left',gp=grid::gpar(fontsize=20,fontface='bold',col='#20566F'))
    lines <- c(
      sprintf('SELECTED RULE: %s m inward buffer; pixel coverage >=%s%%',selection$buffer_m,selection$coverage_threshold_pct),
      '',
      sprintf('Starting development data: %s fields and %s pixel records.',fmt(chosen$baseline_fields),fmt(chosen$baseline_pixels)),
      sprintf('Retained: %s fields and %s pixel records.',fmt(chosen$retained_fields),fmt(chosen$retained_pixels)),
      sprintf('Fields with no qualifying pixels: %s, comprising:',fmt(chosen$lost_fields)),
      sprintf('  %s fields: buffering removes the entire polygon interior.',fmt(chosen$empty_core_fields)),
      sprintf('  %s fields: an interior remains, but no registered pixel meets the >=%s%% coverage rule.',
        fmt(chosen$nonempty_core_no_pixel_fields),selection$coverage_threshold_pct),
      '',
      'WHY THIS CHOICE?',
      '5 m excludes boundary-adjacent areas while preserving more fields and class support than 10 m.',
      'This is a retention-based working choice, not proof that 5 m gives the highest accuracy.',
      'The reserved test data were not used to select it.',
      '',
      'WHAT HAPPENS NEXT?',
      sprintf('The %s retained fields and %s pixel records form the starting population',
        fmt(chosen$retained_fields),fmt(chosen$retained_pixels)),
      'for development CV design in Script 03. Training/validation gaps and sampling act later.',
      '',
      'FILES SAVED BY 02C',
      'One diagnostics RDS: reusable retention tables and the selected rule.',
      'Development_Buffer_Evidence.md: readable evidence and decision explanation.',
      'Development_Buffer_Retention.pdf: this visual review.',
      '',
      'Counts refer to development records only, after reference cleaning and before CV sampling.')
    grid::grid.text(paste(lines,collapse='\n'),x=.06,y=.85,just=c('left','top'),
      gp=grid::gpar(fontsize=11,lineheight=1.4))
  },finally=dev.off())
  message('Buffer PDF rebuilt from saved data; illustration field: ',id)
}
