# Read-only report rendering. Run from the IITA project root; no models are fitted.
library(data.table)
library(ggplot2)
library(grid)
library(sf)
out <- 'output/report_20261124'; dir.create(out,recursive=TRUE,showWarnings=FALSE)
old <- 'output/report_20261115'
fig <- file.path('reports','figures');dir.create(fig,recursive=TRUE,showWarnings=FALSE)
tag <- 'block_5000m_test_30pct_gap_250m_Seed_123_v1'
class_cols <- c('Builtup/bareground'='#8C8C8C','Cowpea'='#CC79A7','Forest'='#165B27',
 'Grassland/Shrubland'='#A6D96A','Groundnut'='#8C510A','Maize'='#F2C500',
 'OtherCrops'='#6A51A3','Rice'='#00A6A6','Sorghum'='#E6550D','Soybean'='#9E0142','Waterbody'='#2166AC')
fwrite(data.table(Classname=names(class_cols),colour=unname(class_cols)),file.path(out,'Class_Colours.csv'))
saveplot <- function(name,p,w=11,h=6.4) {
 ggsave(file.path(fig,paste0(name,'.png')),p,width=w,height=h,dpi=260,bg='white')
}
counts <- fread(file.path(old,'Training_Counts_By_Class_Year.csv'))
part <- fread(file.path(old,'Partition_Counts_By_Class_Year.csv'))
th <- theme_minimal(base_size=13)+theme(legend.position='bottom',legend.text=element_text(size=10),
 panel.grid.major.x=element_blank(),panel.grid.minor=element_blank())
for(metric in c('fields','pixels')) {
 z<-copy(counts);z[,Year:=factor(Year)];tot<-z[,.(total=sum(get(metric))),by=Year]
 p<-ggplot(z,aes(Year,.data[[metric]],fill=Classname))+geom_col(width=.65)+
 geom_text(data=tot,aes(Year,total,label=format(total,big.mark=',',trim=TRUE)),inherit.aes=FALSE,vjust=-.5)+
 scale_fill_manual(values=class_cols,breaks=names(class_cols))+guides(fill=guide_legend(nrow=3,byrow=TRUE))+
 scale_y_continuous(expand=expansion(mult=c(0,.1)))+th+labs(x='Year',y=if(metric=='fields')'Fields' else 'Pixel assignments',fill='Class')
 saveplot(paste0('Training_',metric),p)
 z<-copy(part);z[,partition:=factor(partition,levels=c('development','test','embargo'),labels=c('Training','Test','Embargo'))]
 z[,axis:=factor(paste(Year,partition,sep='\n'),levels=as.vector(t(outer(2023:2025,c('Training','Test','Embargo'),paste,sep='\n'))))]
 tot<-z[,.(total=sum(get(metric))),by=axis]
 p<-ggplot(z,aes(axis,.data[[metric]],fill=Classname))+geom_col(width=.75)+
 geom_text(data=tot,aes(axis,total,label=format(total,big.mark=',',trim=TRUE)),inherit.aes=FALSE,vjust=-.5,size=3.5)+
 scale_fill_manual(values=class_cols,breaks=names(class_cols))+guides(fill=guide_legend(nrow=3,byrow=TRUE))+
 scale_y_continuous(expand=expansion(mult=c(0,.12)))+th+labs(x=NULL,y=if(metric=='fields')'Fields' else 'Pixel assignments',fill='Class')
 saveplot(paste0('Allocation_',metric),p)
}
s<-fread(file.path(old,'Spatial_Summary.csv'))[experiment=='embeddings' & level=='field']
s[,learner:=factor(learner,levels=c('random_forest','xgboost','svm_linear'),labels=c('Random Forest','XGBoost','Linear SVM'))]
p<-ggplot(s,aes(learner,mean_f1))+geom_col(fill='#426B91',width=.6)+
 geom_errorbar(aes(ymin=mean_f1-sd_f1,ymax=mean_f1+sd_f1),width=.13)+
 geom_text(aes(label=sprintf('%.3f',mean_f1)),vjust=-2.5)+coord_cartesian(ylim=c(0,1))+th+
 labs(x=NULL,y='Field macro-F1',subtitle='Embeddings: mean and standard deviation across three spatial folds')
saveplot('Embeddings_Spatial',p,8,5)
fwrite(s,file.path(out,'Spatial_Summary_Embeddings.csv'))
# Larger text, with test data held outside validation and model selection.
draw_embeddings_workflow <- function() {
 library(grid)
 grid.newpage()
 ink<-'#19334A';blue<-'#E4EEF7';green<-'#E8F1E5';gold<-'#FFF0D1';violet<-'#EDE8F5'
 box<-function(x,y,w,h,title,detail='',fill=blue,size=14) {
  grid.roundrect(x,y,w,h,r=unit(.055,'in'),gp=gpar(fill=fill,col=ink,lwd=1.4))
  grid.text(title,x,y+if(nchar(detail))h*.16 else 0,gp=gpar(fontsize=size,fontface='bold',col=ink))
  if(nchar(detail))grid.text(detail,x,y-h*.21,gp=gpar(fontsize=size-1.8,lineheight=1.15,col=ink))
 }
 arr<-function(x,y)grid.lines(x,y,arrow=arrow(length=unit(.105,'in'),type='closed'),gp=gpar(col=ink,lwd=1.35))
 box(.20,.955,.29,.075,'Reference labels','2023-2025; 11 classes',size=14)
 box(.52,.955,.29,.075,'Satellite embeddings','AlphaEarth Foundations\n64 annual features',size=13)
 box(.85,.955,.25,.075,'Independent labels','2020-2021',fill=gold,size=13)
 box(.36,.845,.61,.075,'Reference-data quality control and spatial matching',
     'Duplicate removal, label-conflict screening and feature extraction',size=13)
 arr(c(.20,.20,.30,.30),c(.9175,.900,.900,.8825));arr(c(.52,.52,.42,.42),c(.9175,.900,.900,.8825))
 box(.36,.745,.61,.075,'Spatial partitioning','5 km blocks; 30% test target; 250 m embargo',fill=green,size=14)
 arr(c(.36,.36),c(.8075,.7825))
 box(.29,.625,.47,.105,'Training dataset',
     '5 m inward buffer; minimum 50% overlap\nJeffries-Matusita class-separability analysis',fill=green,size=14)
 box(.735,.625,.30,.105,'Reserved test dataset','Excluded from model selection',fill=gold,size=13)
 arr(c(.25,.25,.29,.29),c(.7075,.694,.694,.6775));arr(c(.59,.735,.735),c(.7075,.694,.6775))
 # Independent references remain a distinct source, not a subset of the reserved test.
 box(.85,.80,.25,.075,'Test-data preparation','Corresponding-year features',fill=gold,size=12.5)
 arr(c(.85,.85),c(.9175,.8375))
 grid.roundrect(.29,.415,.51,.275,r=unit(.06,'in'),gp=gpar(fill='#FAFAFC',col=ink,lty=2,lwd=1.3))
 grid.text('MODEL TRAINING AND VALIDATION',.29,.532,gp=gpar(fontsize=13.5,fontface='bold',col=ink))
 box(.29,.467,.455,.09,'Inner spatial cross-validation',
     'Training-only sampling and preprocessing\nRF, XGBoost and linear SVM optimisation',fill=violet,size=12.5)
 box(.29,.344,.455,.085,'Held-out performance assessment',
     'Spatial, temporal and spatio-temporal evaluation',fill=violet,size=12.5)
 arr(c(.29,.29),c(.5725,.5525));arr(c(.29,.29),c(.422,.3865))
 box(.29,.225,.47,.075,'Model comparison and selection','Field macro-F1 and class-level performance',size=13)
 arr(c(.29,.29),c(.3015,.2625))
 box(.29,.12,.47,.075,'Final model fitting','Full training dataset',fill=green,size=14)
 arr(c(.29,.29),c(.1875,.1575))
 box(.735,.12,.34,.075,'Final accuracy assessment','Reserved and independent test data',fill=gold,size=13)
 arr(c(.525,.565),c(.12,.12))
 arr(c(.735,.735),c(.5725,.1575))
 arr(c(.85,.95,.95,.905),c(.7625,.7625,.12,.12))
 box(.51,.035,.68,.055,'Crop-type prediction mapping',fill=blue,size=15)
 arr(c(.735,.735,.51,.51),c(.0825,.075,.075,.0625))
}
for(kind in c('png')) {
 path<-file.path(fig,paste0('Workflow_Embeddings.',kind))
 switch(kind,png=png(path,width=2550,height=2745,res=300))
 draw_embeddings_workflow();dev.off()
}
b<-readRDS(file.path('data/interim',paste0('Development_Buffer_Diagnostics_',tag,'.rds')))
byclass<-as.data.table(b$by_class)
fwrite(byclass,file.path(out,'Buffer_Class_Counts.csv'))
fwrite(as.data.table(b$by_year_class),file.path(out,'Buffer_Class_Year_Counts.csv'))
stopifnot(sum(byclass[buffer_m==5]$retained_fields)==2943,sum(byclass[buffer_m==5]$retained_pixels)==302229)
# Reuse the actual saved example field and pixel eligibility, rendering its first plot to PNG.
coverage<-readRDS(file.path('data/interim',paste0('Buffered_Pixel_Coverage_',tag,'_development.rds')))
e<-parse('scripts/lib/Buffer_Review_Plots.R')[[1]];body_expr<-as.list(e[[3]][[3]])
cut<-which(vapply(body_expr,function(x)is.call(x)&&identical(x[[1]],as.name('<-'))&&identical(x[[2]],as.name('intro')),logical(1)))
local({
 field_path<-'data/raw/CropLabels_QC/CropLabels_QC_Extraction_Source.geojson'
 registry_path<-'data/interim/Matched_Pixel_Registry_All_Classes.csv'
 for(j in 2:cut)eval(body_expr[[j]])
 intro$labels$title<-paste('Registered pixel eligibility:',id,'|',v$Classname[1])
 intro$labels$caption<-'Illustrative training field; fixed registered 10 m pixels. Black: field boundary; dashed green: buffered interior.'
 for(k in seq_along(intro$layers)) { q<-intro$layers[[k]]$data; lev<-unique(as.character(q$panel)); ord<-order(as.numeric(sub(' m.*','',lev))); q$panel<-factor(q$panel,levels=lev[ord]); intro$layers[[k]]$data<-q }; saveplot('Buffer_Example',intro,11,5.4)
})
r<-readRDS('data/interim/Reference_Data_Review.rds');f<-as.data.table(r$final_split$field_assignments)
fields<-st_read('data/raw/CropLabels_QC/CropLabels_QC_Extraction_Source.geojson',quiet=TRUE)
fields<-fields[match(f$sample_id,fields$sample_id),];fields$partition<-f$partition
fields<-fields[f$eligible_field & f$partition %in% c('development','test','embargo'),]
points<-suppressWarnings(st_point_on_surface(st_transform(fields,32630)))
points$partition<-factor(points$partition,levels=c('development','test','embargo'),labels=c('Training','Test','Embargo'))
p<-ggplot(points)+geom_sf(aes(colour=partition),size=.4,alpha=.7)+
 scale_colour_manual(values=c(Training='#287D78',Test='#E09D24',Embargo='#8A6AA1'))+th+
 labs(colour='Partition',subtitle='Field locations before inward buffering; related fields allocated together')
saveplot('Spatial_Allocation',p,8,8)
# Diagram is conceptual; exact distances are labelled, not inferred from its drawing scale.
p<-ggplot()+annotate('rect',xmin=0,xmax=4,ymin=0,ymax=2,fill='#287D78',alpha=.75)+
 annotate('rect',xmin=4,xmax=5,ymin=0,ymax=2,fill='#8A6AA1',alpha=.75)+
 annotate('rect',xmin=5,xmax=7,ymin=0,ymax=2,fill='#E09D24',alpha=.75)+
 annotate('text',x=c(2,4.5,6),y=1,label=c('Training','Embargo\n250 m gap','Test'),size=5)+
 theme_void()+labs(caption='Schematic, not a measured example. Fields too close to reserved test geometry are excluded from training.')
saveplot('Separation_Schematic',p,10,3)
# Genuine model-based budget screen, distinct from holdout allocation diagnostics.
z<-fread('output/4b.class_budget_screen/class_budget_screen_embeddings_v1/Screen_Budget_Summary.csv')
p<-ggplot(z,aes(budget,mean_field_f1,colour=learner,group=learner))+geom_line()+geom_point(size=2)+
 facet_wrap(~evaluation_type,scales='free_y')+scale_x_continuous(breaks=c(1000,2000,5000))+th+
 labs(x='Maximum pixels per class',y='Mean inner-validation field macro-F1',colour='Learner')
saveplot('Budget_Screen',p,11,5.5)
# Copy existing supporting diagnostics; source files remain untouched.
design<-file.path('output/design_comparisons',tag)
for(n in c('03_CV_Block_Size','05_CV_Separation','08_Holdout_Setting_Table','09_Holdout_Separation_Boxplots'))
 file.copy(file.path(design,paste0(n,'.png')),file.path(fig,paste0(n,'.png')),overwrite=TRUE)
for(n in c('Study_Area_Map.png','JM_Embedding_Class_Separability.png','CM_Embeddings_svm_linear_Spatial_Fields.png','CM_Embeddings_random_forest_Spatial_Fields.png','CM_Embeddings_xgboost_Spatial_Fields.png'))
 file.copy(file.path(old,n),file.path(fig,n),overwrite=TRUE)
message('Rendered figures and verified counts. No models or tests run.')
# Re-number the selected transfer matrices using their saved cell counts.
cells<-fread(file.path(old,'Confusion_Matrices/Counts_And_Row_Percentages.csv'))
selected<-cells[experiment=='embeddings' & learner=='svm_linear']
keys<-unique(selected[,.(figure,evaluation_type,training_year,validation_year)])
keys[,sortid:=as.integer(sub('A','',figure))];setorder(keys,sortid)
ix<-list()
for(i in seq_len(nrow(keys))) {
 k<-keys[i];z<-selected[figure==k$figure];n<-i+9L
 z[,Reference:=factor(Reference,levels=rev(sort(unique(Reference))))]
 z[,Predicted:=factor(Predicted,levels=sort(unique(Predicted)))]
 z[,Label:=ifelse(is.na(Percentage),'',ifelse(Count==0,'0',sprintf('%d\n(%.1f%%)',Count,Percentage)))]
 kind<-if(k$evaluation_type=='temporal')'Temporal' else 'Spatio-temporal'
 title<-sprintf('Figure A%d. Embeddings | Linear SVM | %s | %s to %s',n,kind,k$training_year,k$validation_year)
 p<-ggplot(z,aes(Predicted,Reference,fill=Percentage))+geom_tile(colour='white')+
 geom_text(aes(label=Label,colour=!is.na(Percentage)&Percentage>60),size=2.8)+
 scale_colour_manual(values=c('FALSE'='#17354A','TRUE'='white'),guide='none')+
 scale_fill_gradient(low='#F2F6F5',high='#267C73',limits=c(0,100),na.value='#DDDDDD')+
 theme_minimal(base_size=11)+theme(panel.grid=element_blank(),axis.text.x=element_text(angle=40,hjust=1))+
 coord_equal()+labs(title=title,x='Predicted class',y='Reference class',fill='Row %')
 stem<-sprintf('A%02d_SVM_%s_%s_to_%s',n,k$evaluation_type,k$training_year,k$validation_year)
 saveplot(stem,p,12,9.5)
 cap<-sprintf('Figure A%d. %s transfer using embeddings and linear SVM, trained on %s and evaluated on %s. Cells show field counts and reference-class row percentages; grey rows have no target reference fields.%s',n,kind,k$training_year,k$validation_year,if(k$evaluation_type=='spatio_temporal')' Held-out predictions are combined across three geographic folds.' else '')
 ix[[i]]<-data.table(figure=paste0('A',n),png=paste0(stem,'.png'),caption=cap,original_figure=k$figure)
}
fwrite(rbindlist(ix),file.path(out,'Transfer_Matrix_Index.csv'))
# Re-render diagnostic labels using report terminology.
h<-fread(file.path(design,'Holdout_Design_Plot_Data.csv'))[target_test_pct==30]
long<-melt(h,id.vars=c('block_size_m','separation_m'),measure.vars=c('development_field_loss_pct','minimum_test_fields_per_class','minimum_development_fields_per_class'))
long[,variable:=factor(variable,levels=c('development_field_loss_pct','minimum_test_fields_per_class','minimum_development_fields_per_class'),labels=c('Training-field loss (%)','Minimum test fields per class','Minimum training fields per class'))]
p<-ggplot(long,aes(factor(separation_m),factor(block_size_m),fill=value))+geom_tile(colour='white')+
 geom_text(aes(label=sprintf('%.1f',value)),size=4)+facet_wrap(~variable,nrow=1)+
 scale_fill_gradient(low='#FFF0CD',high='#76AB9B',guide='none')+th+
 labs(x='Gap (m)',y='Block size (m)',title='Training/test settings at a 30% test target')
saveplot('08_Holdout_Setting_Table',p,12,7)
h<-fread(file.path(design,'Holdout_Separation_Class_Plot_Data.csv'))[target_test_pct==30]
h[,partition:=factor(partition,levels=c('development','test','embargo'),labels=c('Training','Test','Embargo'))]
p<-ggplot(h,aes(factor(separation_m),class_field_pct,fill=partition))+geom_boxplot(outlier.shape=NA)+
 geom_point(position=position_jitterdodge(jitter.width=.15,seed=123),size=.8,alpha=.55)+facet_wrap(~block)+th+
 scale_fill_manual(values=c(Training='#287D78',Test='#E09D24',Embargo='#8A6AA1'))+
 labs(x='Gap (m)',y='Fields in partition (% of each class)',fill='Partition',title='Class representation at the 30% test target')
saveplot('09_Holdout_Separation_Boxplots',p,12,7)
cv<-fread(file.path(design,'CV_Round_Plot_Data.csv'))
cvplot<-function(z,x,label){
 q<-melt(z,id.vars=c(x,'validation_fold'),measure.vars=c('field_loss_pct','minimum_training_fields_per_class','minimum_validation_fields_per_class'))
 q[,variable:=factor(variable,levels=c('field_loss_pct','minimum_training_fields_per_class','minimum_validation_fields_per_class'),labels=c('Training-field loss (%)','Minimum training fields per class','Minimum validation fields per class'))]
 ggplot(q,aes(factor(.data[[x]]),value))+geom_point(size=2,colour='#426B91',position=position_jitter(width=.08,height=0,seed=123))+
 facet_wrap(~variable,scales='free_y')+th+labs(x=label,y=NULL,subtitle='Three geographic folds; each point represents one outer round')
}
saveplot('03_CV_Block_Size',cvplot(cv[folds==3 & separation_m==250],'block_size_m','Block size (m)'),12,5.5)
saveplot('05_CV_Separation',cvplot(cv[folds==3 & block_size_m==10000],'separation_m','Training-validation gap (m)'),12,5.5)

library(data.table)
out<-'output/report_20261124'
a<-as.data.table(readRDS('output/6.development_models/nested_embeddings_v1/train/Evaluation_Results.rds')$metrics)
a<-a[experiment=='embeddings' & level=='field' & evaluation_type %in% c('temporal','spatio_temporal')]
q<-a[,.(mean_f1=mean(macro_f1),sd_f1=if(.N>1)sd(macro_f1) else NA_real_),by=.(evaluation_type,training_year,validation_year,learner,view)]
q[,score:=ifelse(is.na(sd_f1),sprintf('%.3f',mean_f1),sprintf('%.3f \u00b1 %.3f',mean_f1,sd_f1))]
for(v in c('full','shared_seven')) {
 w<-dcast(q[view==v],evaluation_type+training_year+validation_year~learner,value.var='score')
 setorder(w,evaluation_type,training_year,validation_year)
 w[,evaluation_type:=ifelse(evaluation_type=='temporal','Temporal','Spatio-temporal')]
 fwrite(w,file.path(out,paste0('Transfer_Results_',v,'.csv')))
}
print(a[view=='full',.(minimum=min(macro_f1),maximum=max(macro_f1)),by=evaluation_type])
stopifnot(nrow(q)==72L)

# Actual reserved-test separation map from frozen geometry assignments. No fitting or allocation changes.
draw_training_test_separation <- function(root=getwd(),half_width_m=1000,anchor_id=NULL) {
 library(sf);library(data.table);library(ggplot2)
 folder<-file.path(root,'output/report_20261124');dir.create(folder,recursive=TRUE,showWarnings=FALSE)
 fig<-file.path(root,'reports','figures');dir.create(fig,recursive=TRUE,showWarnings=FALSE)
 split_path<-file.path(root,'data/interim/Development_Test_Split_All_Classes_block_5000m_test_30pct_gap_250m_Seed_123_v1.rds')
 field_path<-file.path(root,'data/raw/CropLabels_QC/CropLabels_QC_Extraction_Source.geojson')
 before<-tools::md5sum(c(split_path,field_path))
 saved<-readRDS(split_path);a<-as.data.table(saved$field_assignments)
 a<-a[eligible_field==TRUE & partition %in% c('development','test','embargo')]
 stopifnot(nrow(a)==5917L,sum(a$partition=='development')==4028L,sum(a$partition=='test')==1778L,sum(a$partition=='embargo')==111L)
 crs<-'+proj=tmerc +lat_0=0 +lon_0=-1 +k=0.9996 +x_0=500000 +y_0=0 +datum=WGS84 +units=m +no_defs'
 fields<-st_read(field_path,quiet=TRUE);j<-match(a$sample_id,fields$sample_id);stopifnot(!anyNA(j))
 fields<-st_transform(fields[j,c('sample_id','geometry')],crs)
 fields$partition<-a$partition;fields$location_group<-a$location_group
 fields$Classname<-a$Classname;fields$Year<-a$Year
 stopifnot(all(st_is_valid(fields)))
 ti<-which(fields$partition=='test');tr<-which(fields$partition=='development');ei<-which(fields$partition=='embargo')
 # Exact original polygon distances; the drawn buffer is only the visual representation.
 nearest<-st_nearest_feature(fields,fields[ti,])
 distance<-as.numeric(st_distance(fields,fields[ti[nearest],],by_element=TRUE))
 stopifnot(all(distance[tr]>250-1e-6))
 ed<-data.table(group=fields$location_group[ei],distance=distance[ei])
 stopifnot(all(ed[,min(distance),by=group]$V1<=250+1e-6))
 centres<-suppressWarnings(st_coordinates(st_point_on_surface(fields)))
 near_train<-st_nearest_feature(fields[ei,],fields[tr,])
 dt<-as.numeric(st_distance(fields[ei,],fields[tr[near_train],],by_element=TRUE))
 candidates<-ei[distance[ei]<=250 & dt<=1000 & fields$Classname[ei]!='Waterbody']
 if(!is.null(anchor_id)){candidates<-match(anchor_id,fields$sample_id);stopifnot(length(candidates)==1,!is.na(candidates),candidates %in% ei)}
 stopifnot(length(candidates)>0)
 score<-lapply(candidates,function(i){
  xy<-unname(centres[i,]);inside<-abs(centres[,1]-xy[1])<=half_width_m & abs(centres[,2]-xy[2])<=half_width_m
  ntrain<-sum(inside & fields$partition=='development');ntest<-sum(inside & fields$partition=='test');nembargo<-sum(inside & fields$partition=='embargo')
  data.table(i=i,sample_id=fields$sample_id[i],ntrain=ntrain,ntest=ntest,nembargo=nembargo,
   score=ifelse(ntrain>=2 & ntest>=2,10000,0)-abs(sum(inside)-40)+min(nembargo,5)*5)
 })
 ranked<-rbindlist(score);setorder(ranked,-score,sample_id);i<-ranked$i[1]
 xy<-unname(centres[i,]);bb<-st_bbox(c(xmin=xy[1]-half_width_m,ymin=xy[2]-half_width_m,xmax=xy[1]+half_width_m,ymax=xy[2]+half_width_m),crs=st_crs(fields))
 window<-st_as_sfc(bb)
 visible<-lengths(st_intersects(fields,window))>0
 local<-fields[visible,]
 stopifnot(all(c('development','test','embargo') %in% local$partition))
 # Nearby full test polygons contribute to the visible 250 m zone, including off-frame sources.
 extended<-st_buffer(window,251)
 relevant_test<-fields[ti[lengths(st_intersects(fields[ti,],extended))>0],]
 test_union<-st_union(st_geometry(relevant_test))
 zone<-st_sf(label='250 m test exclusion zone',geometry=st_difference(st_buffer(test_union,250,nQuadSegs=60),test_union))
 # Show the closest visible retained training field and the selected excluded field.
 train_candidates<-which(visible & fields$partition=='development')
 train_i<-train_candidates[which.min(distance[train_candidates])]
 picks<-c(i,train_i)
 segments<-st_nearest_points(st_geometry(fields[picks,]),st_geometry(fields[ti[nearest[picks]],]),pairwise=TRUE)
 measured<-st_sf(sample_id=fields$sample_id[picks],partition=fields$partition[picks],distance_m=distance[picks],
  nearest_test_id=fields$sample_id[ti[nearest[picks]]],geometry=segments)
 mid<-st_coordinates(st_line_sample(st_geometry(measured),sample=.5))
 labels<-data.frame(x=mid[,1],y=mid[,2],label=sprintf('%s: %.0f m',ifelse(measured$partition=='development','Training','Embargo'),measured$distance_m))
 local$Partition<-factor(local$partition,levels=c('development','test','embargo'),labels=c('Training','Test','Embargo'))
 counts<-as.data.table(st_drop_geometry(local))[,.(fields=.N),by=Partition]
 cols<-c(Training='#287D78',Test='#E09D24',Embargo='#8A6AA1')
 # Scale bar and north arrow use the same metric coordinate system as allocation.
 x0<-unname(bb['xmin']+.065*2*half_width_m);y0<-unname(bb['ymin']+.075*2*half_width_m)
 bar<-data.frame(xmin=c(x0,x0+250),xmax=c(x0+250,x0+500),ymin=y0,ymax=y0+25,fill=c('black','white'))
 p<-ggplot()+geom_sf(data=zone,fill='#FBE7B1',colour='#9C7614',linetype='dashed',linewidth=.45,alpha=.6)+
  geom_sf(data=local,aes(fill=Partition),colour='#333333',linewidth=.25)+
  geom_sf(data=measured,colour='#222222',linetype='dotted',linewidth=.65)+
  geom_label(data=labels,aes(x,y,label=label),inherit.aes=FALSE,size=3.8,linewidth=0,fill='white',alpha=.95)+
  scale_fill_manual(values=cols,drop=FALSE)+
  geom_rect(data=bar,aes(xmin=xmin,xmax=xmax,ymin=ymin,ymax=ymax),inherit.aes=FALSE,fill=bar$fill,colour='black',linewidth=.35)+
  annotate('text',x=c(x0,x0+250,x0+500),y=y0-35,label=c('0','250','500 m'),size=3.5)+
  annotate('segment',x=bb['xmax']-130,xend=bb['xmax']-130,y=bb['ymax']-240,yend=bb['ymax']-95,arrow=grid::arrow(length=grid::unit(.12,'inches')),linewidth=.65)+
  annotate('text',x=bb['xmax']-130,y=bb['ymax']-65,label='N',fontface='bold',size=4)+
  coord_sf(crs=st_crs(fields),xlim=bb[c('xmin','xmax')],ylim=bb[c('ymin','ymax')],expand=FALSE,datum=NA)+
  theme_minimal(base_size=13)+theme(panel.grid.major=element_line(colour='#EEEEEE'),axis.text=element_blank(),axis.ticks=element_blank(),
   legend.position='bottom',plot.title=element_text(face='bold'),plot.caption=element_text(hjust=0,size=10))+
  labs(title='Spatial separation of training and test fields',
   subtitle='Actual field boundaries before inward buffering; dashed boundary marks the 250 m test exclusion zone',
   x=NULL,y=NULL,fill='Partition',
   caption='Pale shading: 250 m zone outside test-field boundaries. Dotted lines: measured field-to-test distances.\nEmbargo applies to complete geographic groups.')
 for(ext in c('png'))ggsave(file.path(fig,paste0('Training_Test_Separation_Zoom.',ext)),p,width=10,height=9,dpi=300,bg='white')
 fwrite(as.data.table(st_drop_geometry(measured)),file.path(folder,'Training_Test_Separation_Distances.csv'))
 fwrite(data.table(sample_id=fields$sample_id,location_group=fields$location_group,partition=fields$partition,distance_to_test_m=distance),
  file.path(folder,'Training_Test_Separation_Distance_Audit.csv'))
 # Local, editable QGIS layers; do not change the original source polygons.
 gpkg<-file.path(root,'data/interim/map/Training_Test_Separation_Example.gpkg')
 dir.create(dirname(gpkg),recursive=TRUE,showWarnings=FALSE)
 export_fields<-local;export_fields$partition_label<-as.character(export_fields$Partition);export_fields$Partition<-NULL
 stopifnot(!anyDuplicated(tolower(names(export_fields))))
 st_write(export_fields,gpkg,layer='field_partitions',delete_layer=TRUE,quiet=TRUE)
 st_write(zone,gpkg,layer='test_exclusion_zone_250m',delete_layer=TRUE,quiet=TRUE)
 st_write(measured,gpkg,layer='measured_distances',delete_layer=TRUE,quiet=TRUE)
 st_write(st_sf(geometry=window),gpkg,layer='map_extent',delete_layer=TRUE,quiet=TRUE)
 caption<-'Actual training, reserved-test and embargo field polygons in an illustrative 2 km-wide window. The pale zone and dashed boundary show the 250 m exclusion distance outside reserved-test fields. Dotted lines show measured polygon-to-polygon distances for one embargo field and one retained training field. Boundaries precede the 5 m inward buffer; embargo decisions apply to complete overlapping-field groups.'
 note<-c('Training / reserved-test separation example',paste('Anchor embargo field:',fields$sample_id[i]),
  paste('Selected by:',if(is.null(anchor_id))'deterministic visibility criterion among embargo fields within 250 m of test and 1 km of training' else 'explicit anchor_id'),
  paste('Projected CRS:',crs),paste('Visible polygons:',paste(counts$Partition,counts$fields,collapse='; ')),
  sprintf('Minimum distance across all retained training fields: %.6f m',min(distance[tr])),
  'All embargo groups have at least one member within 250 m of a test polygon.',
  'Distances are polygon-to-polygon in the original split diagnostic CRS, not centroid distances.',
  'Field geometries are shown before inward buffering. Some embargo-group members can fall outside the zone.',
  'The pale zone can contain unlabelled land; it is not a continuous polygon of embargo fields.',
  paste('Suggested caption:',caption),paste('Editable QGIS layers:',gpkg),
  'No labels, partitions, models or test scores were changed.')
 writeLines(note,file.path(folder,'Training_Test_Separation_Notes.txt'))
 stopifnot(identical(before,tools::md5sum(c(split_path,field_path))))
 message('Saved separation figure, distance checks and editable QGIS layers. Anchor: ',fields$sample_id[i])
 invisible(list(plot=p,anchor=fields$sample_id[i],measurements=st_drop_geometry(measured),counts=counts,gpkg=gpkg,caption=caption))
}

# Render the actual saved separation example with the other report figures.
draw_training_test_separation()

# Complete appendix plots from saved counts and design diagnostics; no model fitting.
write_complete_appendix_figures <- function(root=getwd()) {
 library(data.table);library(ggplot2)
 fig<-file.path(root,'reports/figures');tables<-file.path(root,'reports/tables')
 old<-file.path(root,'output/report_20261115/Confusion_Matrices')
 cells<-fread(file.path(old,'Counts_And_Row_Percentages.csv'))
 index<-fread(file.path(old,'Matrix_Index.csv'))[experiment=='embeddings']
 jobs<-rbindlist(lapply(list(c('svm_linear','temporal'),c('svm_linear','spatio_temporal'),
  c('random_forest','temporal'),c('xgboost','temporal'),c('random_forest','spatio_temporal'),c('xgboost','spatio_temporal')),function(k){
   x<-index[learner==k[1] & evaluation_type==k[2]];setorder(x,training_year,validation_year);x
 }))
 stopifnot(nrow(jobs)==36L)
 complete<-list()
 for(i in seq_len(nrow(jobs))) {
  j<-jobs[i];n<-i+9L;z<-cells[figure==j$figure]
  stopifnot(nrow(z)>0,sum(z$Count)==j$reference_fields)
  z[,Reference:=factor(Reference,levels=rev(sort(unique(Reference))))]
  z[,Predicted:=factor(Predicted,levels=sort(unique(Predicted)))]
  z[,Label:=ifelse(is.na(Percentage),'',ifelse(Count==0,'0',sprintf('%d\n(%.1f%%)',Count,Percentage)))]
  learner<-switch(j$learner,random_forest='Random Forest',xgboost='XGBoost',svm_linear='Linear SVM')
  key<-switch(j$learner,random_forest='RF',xgboost='XGB',svm_linear='SVM')
  kind<-if(j$evaluation_type=='temporal')'Temporal' else 'Spatio-temporal'
  p<-ggplot(z,aes(Predicted,Reference,fill=Percentage))+geom_tile(colour='white')+
   geom_text(aes(label=Label,colour=!is.na(Percentage)&Percentage>60),size=3.2,lineheight=.95)+
   scale_colour_manual(values=c('FALSE'='#17354A','TRUE'='white'),guide='none')+
   scale_fill_gradient(low='#F2F6F5',high='#267C73',limits=c(0,100),na.value='#DDDDDD')+
   theme_minimal(base_size=12)+theme(panel.grid=element_blank(),axis.text.x=element_text(angle=35,hjust=1))+
   coord_equal()+labs(title=sprintf('Figure A%d. %s | %s | %s to %s',n,kind,learner,j$training_year,j$validation_year),
     x='Predicted class',y='Reference class',fill='Row %')
  stem<-sprintf('A%02d_%s_%s_%s_to_%s',n,key,j$evaluation_type,j$training_year,j$validation_year)
  ggsave(file.path(fig,paste0(stem,'.png')),p,width=12,height=8.2,dpi=260,bg='white')
  cap<-sprintf('Figure A%d. %s transfer using embeddings and %s, trained on %s and evaluated on %s. Cells show field counts and reference-class row percentages; grey rows have no target reference fields.%s',
   n,kind,learner,j$training_year,j$validation_year,if(j$evaluation_type=='spatio_temporal')' Held-out predictions are combined across three geographic folds.' else '')
  complete[[i]]<-data.table(figure=paste0('A',n),png=paste0(stem,'.png'),caption=cap,
   short_title=sprintf('%s: %s, %s to %s',kind,learner,j$training_year,j$validation_year),
   learner=j$learner,evaluation_type=j$evaluation_type,training_year=j$training_year,validation_year=j$validation_year,
   original_figure=j$figure,reference_fields=j$reference_fields)
 }
 complete<-rbindlist(complete)
 fwrite(complete,file.path(tables,'Transfer_Matrix_Index.csv'))
 # The legacy working index is kept in sync for the figure pipeline.
 fwrite(complete,file.path(root,'output/report_20261124/Transfer_Matrix_Index.csv'))
 design<-file.path(root,'output/design_comparisons/block_5000m_test_30pct_gap_250m_Seed_123_v1')
 th<-theme_minimal(base_size=12)+theme(legend.position='bottom',panel.grid.minor=element_blank())
 save<-function(name,p,w=12,h=6.8) {
  ggsave(file.path(fig,paste0(name,'.png')),p,width=w,height=h,dpi=260,bg='white')
 }
 b<-fread(file.path(design,'Buffer_Class_Retention_Plot_Data.csv'))
 p<-ggplot(b,aes(factor(buffer_m),retained_pct,fill=factor(buffer_m)))+geom_boxplot(outlier.shape=NA)+
  geom_point(position=position_jitter(width=.1,height=0,seed=123),size=1.5)+facet_wrap(~measure)+th+
  scale_fill_manual(values=c('#D7E4EF','#287D78','#D99B2B'),guide='none')+
  labs(x='Inward buffer (m)',y='Retained (%)',title='Training-data retention pooled across 2023-2025',subtitle='Points represent 11 pooled classes; boxes summarise class-level retention',caption='All 11 classes remain in the pooled data at 10 m. Within 2023, soybean falls from 6 fields / 26 pixels to zero.')
 save('01_Buffer_Retention_Distributions',p)
 b<-fread(file.path(root,'output/report_20261124/Buffer_Class_Counts.csv'))
 p<-ggplot(b,aes(Classname,retained_fields,fill=factor(buffer_m)))+geom_col(position='dodge')+
  coord_flip()+th+scale_fill_manual(values=c('#D7E4EF','#287D78','#D99B2B'))+
  labs(x=NULL,y='Retained training fields',fill='Buffer (m)',title='Training fields retained by class and inward buffer')
 save('02_Buffer_Class_Field_Counts',p)
 cv<-fread(file.path(design,'CV_Round_Plot_Data.csv'))[block_size_m==10000 & separation_m==250]
 q<-melt(cv,id.vars=c('folds','validation_fold'),measure.vars=c('field_loss_pct','minimum_training_fields_per_class','minimum_validation_fields_per_class'))
 q[,variable:=factor(variable,levels=c('field_loss_pct','minimum_training_fields_per_class','minimum_validation_fields_per_class'),
  labels=c('Training-field loss (%)','Minimum training fields per class','Minimum validation fields per class'))]
 p<-ggplot(q,aes(factor(folds),value))+geom_point(colour='#426B91',size=2,position=position_jitter(width=.08,height=0,seed=123))+
  facet_wrap(~variable,scales='free_y')+th+labs(x='Geographic folds',y=NULL,title='Cross-validation fold-count comparison',subtitle='10 km blocks and 250 m gap; each point represents one outer round')
 save('04_CV_Fold_Count',p)
 cv<-fread(file.path(design,'CV_All_Designs_Plot_Data.csv'))
 cv[,panel:=paste(folds,'folds; gap',separation_m,'m')]
 p<-ggplot(cv,aes(factor(block_size_m),average_training_field_loss_pct,colour=factor(folds),group=factor(folds)))+
  geom_point()+geom_line()+facet_wrap(~separation_m,labeller=label_both)+th+
  labs(x='Block size (m)',y='Mean training-field loss (%)',colour='Folds',title='Joint cross-validation design comparisons',subtitle='All saved block-size, fold-count and separation settings')
 save('06_All_CV_Combinations',p)
 h<-fread(file.path(design,'Holdout_Design_Plot_Data.csv'))
 p<-ggplot(h,aes(development_field_loss_pct,minimum_development_fields_per_class,colour=factor(block_size_m),shape=factor(target_test_pct)))+
  geom_point(size=2.7)+facet_wrap(~separation_m,labeller=label_both)+th+
  labs(x='Training-field loss (%)',y='Minimum training fields per class',colour='Block size (m)',shape='Test target (%)',
   title='Reserved-test allocation trade-offs',subtitle='Saved class-support and retention diagnostics; not model accuracy')
 save('07_Holdout_Design_Tradeoffs',p)
 h<-fread(file.path(design,'CV_Separation_Class_Plot_Data.csv'))[block_size_m==10000 & folds==3]
 h[,role:=factor(role,levels=c('training','validation'),labels=c('Training','Validation'))]
 p<-ggplot(h,aes(factor(separation_m),fields,fill=role))+geom_boxplot(outlier.shape=NA)+
  geom_point(position=position_jitterdodge(jitter.width=.12,seed=123),alpha=.5,size=.8)+th+
  scale_fill_manual(values=c(Training='#287D78',Validation='#E09D24'))+
  labs(x='Training-validation gap (m)',y='Fields per class and outer round',fill='Role',title='Class support under geographic cross-validation gaps',subtitle='10 km blocks and three folds; class-round observations are dependent')
 save('10_CV_Separation_Class_Boxplots',p)
 message('Rendered all 36 transfer confusion matrices and six additional design figures from saved evidence.')
 invisible(complete)
}

write_complete_appendix_figures()
