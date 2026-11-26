write_starting_data_review <- function(out) {
# Read-only review of Scripts 01/02A outputs. No split changes or training.
library(sf)
library(data.table)
library(ggplot2)
r <- readRDS('data/interim/Reference_Data_Review.rds')
s <- readRDS(r$final_split_path)
stopifnot(isTRUE(all.equal(r$final_split,s,tolerance=0)))
fields <- st_read('data/raw/CropLabels_QC/CropLabels_QC_Extraction_Source.geojson',quiet=TRUE)
raw <- as.data.table(st_drop_geometry(fields))
f <- s$field_assignments
p <- s$pixel_assignments
dir.create(out,recursive=TRUE,showWarnings=FALSE)
stage_counts <- rbindlist(list(
  raw[,.(fields=.N),by=.(Year,Classname)][,stage:='All reference records'],
  f[,.(fields=.N),by=.(Year,Classname)][,stage:='With extracted pixels'],
  f[eligible_field==TRUE,.(fields=.N),by=.(Year,Classname)][,stage:='After reference cleaning']))
stages <- c('All reference records','With extracted pixels','After reference cleaning')
stage_counts[,stage:=factor(stage,levels=stages)]
part <- f[eligible_field==TRUE,.(fields=.N,pixel_records=sum(eligible_pixel_records)),by=.(Year,Classname,partition)]
colours <- c(development='#267C73',test='#D49128',embargo='#8B73A5')
pdf_path <- file.path(out,'Starting_Data_And_Test_Split.pdf')
pdf(pdf_path,width=14,height=10)
tryCatch({
  print(ggplot(stage_counts,aes(Classname,fields,fill=stage))+
    geom_col(position='dodge')+facet_wrap(~Year,ncol=1,scales='free_y')+
    scale_fill_manual(values=c('#7B97B0','#48A397','#20566F'))+theme_minimal()+
    theme(axis.text.x=element_text(angle=35,hjust=1),legend.position='top')+
    labs(title='1. Reference records through Scripts 01 and 02A',x=NULL,y='Field records',fill=NULL,
      subtitle='Before inward buffering.'))
  totals <- data.table(stage=c(stages,'Development','Reserved test','Embargo'),
    fields=c(nrow(raw),nrow(f),sum(f$eligible_field),4028,1778,111))
  # Derive split counts from the saved assignments, not from visual labels.
  for(k in c('development','test','embargo')) totals[stage==switch(k,development='Development',test='Reserved test',embargo='Embargo'),fields:=sum(f$partition==k)]
  totals[,stage:=factor(stage,levels=stage)]
  print(ggplot(totals,aes(stage,fields))+geom_col(fill='#267C73')+
    geom_text(aes(label=format(fields,big.mark=',',trim=TRUE)),vjust=-.3)+theme_minimal()+
    scale_y_continuous(expand=expansion(mult=c(0,.12)))+
    labs(title='2. Field counts from input to geographic partition',x=NULL,y='Field records',
      subtitle='The 5,917 eligible fields are divided into development, test and embargo sets.'))
  print(ggplot(part,aes(Classname,fields,fill=partition))+geom_col()+
    facet_wrap(~Year,ncol=1,scales='free_y')+scale_fill_manual(values=colours)+theme_minimal()+
    theme(axis.text.x=element_text(angle=35,hjust=1),legend.position='top')+
    labs(title='3. Eligible fields by class, year and partition',x=NULL,y='Field records',fill=NULL,
      subtitle='Embargo fields maintain the gap between development and test data.'))
  print(ggplot(part,aes(Classname,pixel_records,fill=partition))+geom_col()+
    facet_wrap(~Year,ncol=1,scales='free_y')+scale_fill_manual(values=colours)+theme_minimal()+
    theme(axis.text.x=element_text(angle=35,hjust=1),legend.position='top')+
    labs(title='4. Eligible pixel assignments by class, year and partition',x=NULL,y='Pixel assignment records',fill=NULL,
      subtitle='Before inward buffering and training sampling.'))
  geo <- st_transform(fields[match(f[eligible_field==TRUE]$sample_id,fields$sample_id),],32630)
  pts <- suppressWarnings(st_point_on_surface(geo))
  pts$partition <- f[eligible_field==TRUE]$partition
  print(ggplot(pts)+geom_sf(aes(colour=partition),size=.8,alpha=.6)+
    scale_colour_manual(values=colours)+theme_minimal()+
    labs(title='5. Geographic distribution of development, test and embargo fields',colour=NULL,
      subtitle='One marker per field | 5 km blocks | 30% test target | 250 m gap.'))

  # Decision evidence comes from saved candidates; never rerun allocation here.
  comparisons <- copy(r$candidate_holdouts$comparison)
  comparisons[,selected:=design_id==s$design_id]
  stopifnot(sum(comparisons$selected)==1L,nrow(comparisons)==48L)
  comparisons[,`:=`(block_km=factor(block_size_m/1000),
    gap=factor(separation_m),test_target=paste0(target_test_pct,'% test target'))]
  for(metric in c('development_field_loss_pct','minimum_test_fields_per_class')) {
    title <- if(metric=='development_field_loss_pct') '6. Separation cost across all 48 candidate designs' else
      '7. Smallest class support in test across all 48 candidate designs'
    print(ggplot(comparisons,aes(gap,block_km,fill=.data[[metric]]))+
      geom_tile(colour='white')+
      geom_text(aes(label=round(.data[[metric]],1)),size=4)+
      geom_tile(data=comparisons[selected==TRUE],fill=NA,colour='#D45A22',linewidth=1.8)+
      facet_wrap(~test_target,nrow=1)+
      scale_fill_gradient(low='#EDF5F4',high='#428B87')+theme_minimal(base_size=13)+
      labs(title=title,x='Full-footprint separation gap (m)',y='Allocation block size (km)',
        fill=if(metric=='development_field_loss_pct') 'Development\nfield loss (%)' else 'Minimum test\nfields per class',
        subtitle='Orange outline: selected 5 km blocks, 30% test target and 250 m gap.',
        caption=if(metric=='development_field_loss_pct')
          'Field loss is relative to development before the gap.' else
          'Smallest class count in the test set, with years combined.'))
  }
  chosen <- comparisons[selected==TRUE]
  slice <- comparisons[block_size_m==s$settings$block_size_m & target_test_pct==100*s$settings$target_test_fraction]
  measures <- c('development_fields','development_pixels','minimum_development_fields_per_class','development_field_loss_pct')
  z <- melt(slice,id.vars=c('design_id','separation_m','selected'),measure.vars=measures,
    variable.name='measure',value.name='value')
  z[,measure:=factor(measure,levels=measures,labels=c('Development fields retained',
    'Development pixel records retained','Smallest development class (fields)','Development field loss (%)'))]
  print(ggplot(z,aes(separation_m,value))+geom_line(colour='#267C73')+
    geom_point(size=3,colour='#267C73')+
    geom_point(data=z[selected==TRUE],shape=21,size=5,fill='#E9A45A',colour='#9D3D0D')+
    geom_text(aes(label=format(round(value,2),big.mark=',',trim=TRUE)),vjust=-.8,size=3.5)+
    facet_wrap(~measure,scales='free_y',ncol=2)+
    scale_x_continuous(breaks=c(0,250,500,1000))+scale_y_continuous(expand=expansion(mult=c(.12,.18)))+
    theme_minimal(base_size=12)+labs(title='8. Development retention by separation gap',
      subtitle='5 km blocks and 30% test target; test fields stay fixed.',
      x='Separation gap (m)',y=NULL,
      caption=sprintf('Selected: %s test fields | %s development fields | %s embargo fields.',
        chosen$test_fields,chosen$development_fields,chosen$embargo_fields)))

  # State the evidence and its limits next to the selected settings.
  grid::grid.newpage()
  grid::grid.text('9. Selected design: evidence and trade-offs',x=.05,y=.95,
    just='left',gp=grid::gpar(fontsize=22,fontface='bold',col='#20566F'))
  decision <- c(
    'SELECTED: 5 km blocks | 30% test target | 250 m separation',
    '',
    'TEST SHARE',
    'At a 250 m gap: 10% / 20% / 30% targets give at least 2 / 9 / 18 test fields per class.',
    'The trade-off is fewer development fields: 5,124 / 4,660 / 4,028 respectively.',
    'At 30%, every development class retains at least 20 fields before buffering.',
    '',
    'SEPARATION GAP',
    'At 5 km / 30%: gaps 0 / 250 / 500 / 1,000 m exclude 0 / 111 / 227 / 562 fields.',
    'Development field losses are 0 / 2.68 / 5.48 / 13.58%.',
    '250 m retains 4,028 fields versus 3,912 at 500 m, with the same minimum class count (20).',
    '',
    '5 km VERSUS 10 km BLOCKS',
    'At the same 30% / 250 m settings, OtherCrops has 100 development fields at 5 km versus 41 at 10 km.',
    'Maize has 1,454 versus 1,293. Test Cowpea has 20 fields versus 18.',
    '10 km retains 4,074 development fields versus 4,028 at 5 km,',
    'and 375,091 pixel records versus 356,599. Groundnut support is 551 fields versus 317.',
    'Both retain all classes. The 5 km choice preserves more Maize and OtherCrops fields.',
    '',
    'Selection was based on class support and retention, not model accuracy.')
  grid::grid.text(paste(decision,collapse='\n'),x=.05,y=.89,just=c('left','top'),
    gp=grid::gpar(fontsize=12,lineheight=1.32))

  support <- rbindlist(lapply(c(5000,10000),function(size) {
    id <- sprintf('block_%gm_test_30pct_gap_250m',size)
    a <- copy(r$candidate_holdouts$designs[[id]]$class_support)
    a[,block_size:=paste0(size/1000,' km')]
    a
  }))
  support <- support[partition %in% c('development','test')]
  print(ggplot(support,aes(Classname,fields,fill=block_size))+
    geom_col(position='dodge')+
    geom_text(aes(label=fields),position=position_dodge(width=.9),vjust=-.35,size=3.3)+
    facet_wrap(~partition,ncol=1,scales='free_y')+
    scale_fill_manual(values=c('5 km'='#267C73','10 km'='#D49128'))+
    scale_y_continuous(expand=expansion(mult=c(0,.16)))+theme_minimal(base_size=12)+
    theme(axis.text.x=element_text(angle=30,hjust=1),legend.position='top')+
    labs(title='10. What the 5 km and 10 km choices retain for each class',
      subtitle='30% test target and 250 m gap; counts before buffering.',
      x=NULL,y='Field records',fill='Allocation block size'))
},finally=dev.off())
writeLines(c('# What the three Script 02A outputs contain','',
  '## Reference_Data_Review.rds',
  'The master evidence object: conflict flags, duplicate exclusions, field/pixel eligibility, overlap groups, candidate split comparisons, input hashes and a copy of the selected split.',
  'It is read by later scripts. The selected split is embedded for convenience and also stored separately; the copies were checked to be identical.',
  '', '## Spatial_Design_Evidence.md',
  'Human-readable methods and evidence tables generated by 02A. Read this to understand choices; downstream calculations use the RDS objects.',
  '', '## Development_Test_Split_All_Classes_block_5000m_test_30pct_gap_250m_Seed_123_v1.rds',
  'The selected assignments: every represented field and every registry assignment receives a partition/exclusion flag, together with settings and class/year support.',
  'Field assignments: development 4028; reserved test 1778; embargo 111; excluded reference 31.',
  'Pixel assignments: development 356599; reserved test 147161; embargo 18554; excluded reference 481.',
  'Excluded reference combines extra duplicate copies and contradictory assignments. The 481 excluded records are not all label conflicts: only 56 are conflict-flagged assignments.',
  '', '## Read the visual review',
  'Starting_Data_And_Test_Split.pdf contains ten pages: field attrition, overall counts, field partitions, pixel partitions, a geographic map, two full candidate-comparison grids, a gap trade-off, an explicit decision rationale and a class-level 5 km versus 10 km comparison.',
  'The comparisons show all 48 designs: four block sizes x three test targets x four gaps. Orange highlights identify the saved selected design.',
  'Candidate allocation uses 100 seeded draws per block-size/test-target combination, ranked by class/year-class support and allocation balance. Model scores are not used.',
  'The 30% target offers more held-out support than smaller shares at a development-data cost. The 250 m gap adds geographic separation while retaining more development data than larger gaps.',
  'The 5 km block size is a reviewed working allocation scale; this report does not claim it beats every alternative. Consult the full grid rather than interpreting selection as accuracy optimisation.',
  'Original reference records: 7948. Represented in extracts: 5948. Eligible after cleaning: 5917, with 522314 eligible pixel assignments.',
  'The split is assessed before inward buffering. Later scripts determine which pixels remain for model development.',
  'No files were moved, source files changed, split recomputed or models fitted.'),
  file.path(out,'Read_The_02A_Files.md'))
message('Saved: ',pdf_path)


}
