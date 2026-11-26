# Review saved evaluations and predictor joins. No training or test evaluation.
library(data.table)
library(ggplot2)
source('scripts/lib/Predictor_Cache.R')
directory <- 'output/6.development_models/nested_embeddings_v1/train'
out <- file.path(directory,'evidence/review')
dir.create(out,recursive=TRUE,showWarnings=FALSE)
x <- readRDS(file.path(directory,'Evaluation_Results.rds'))
b <- copy(x$benchmark)
fwrite(b[level=='field' & view=='full'],file.path(out,'Field_Performance_All_Directions.csv'))
cms <- x$confusion
weak <- c('Cowpea','Sorghum','OtherCrops')
confusions <- list()
for(key in names(cms)[grepl('__field__full$',names(cms))]) {
  cm <- cms[[key]]
  d <- as.data.table(as.table(cm));setnames(d,c('reference','predicted','fields'))
  d[,reference_fields:=sum(fields),by=reference]
  d[,reference_pct:=100*fields/reference_fields]
  confusions[[key]] <- d[reference %in% weak & fields>0][order(reference,-fields)][,matrix_key:=key]
}
fwrite(rbindlist(confusions),file.path(out,'Weak_Class_Confusions.csv'))
for(type in c('spatial','temporal','spatio_temporal')) {
  keys <- names(cms)[startsWith(names(cms),paste0(type,'__')) & grepl('__field__full$',names(cms))]
  panels <- rbindlist(lapply(keys,function(key) {
    a <- strsplit(key,'__',fixed=TRUE)[[1]]
    d <- as.data.table(as.table(cms[[key]]));setnames(d,c('Reference','Predicted','count'))
    d[,pct:=if(sum(count)>0)100*count/sum(count) else NA_real_,by=Reference]
    d[,`:=`(learner=a[5],direction=if(type=='spatial') 'All years' else paste(a[2],'→',a[3]))]
    d
  }))
  p <- ggplot(panels,aes(Predicted,Reference,fill=pct))+geom_tile(colour='white')+
    scale_fill_gradient(low='white',high='#175B75',limits=c(0,100),na.value='#DDDDDD')+
    facet_grid(direction~learner)+theme_minimal(base_size=10)+
    theme(axis.text.x=element_text(angle=65,hjust=1),panel.grid=element_blank())+
    labs(title=paste('Embeddings |',type,'| field confusion matrices'),fill='Row %',
      subtitle='Rows = reference; columns = prediction. Grey = no reference fields. Spatial folds pooled within each year direction.')
  ggsave(file.path(out,paste0(type,'_Field_Confusion.png')),p,width=16,
    height=if(type=='spatial') 6 else 21,dpi=140,limitsize=FALSE)
}
# Check all prepared embedding values against their original observation IDs.
review <- readRDS('data/interim/Reference_Data_Review.rds')
tag <- tools::file_path_sans_ext(sub('^Development_Test_Split_All_Classes_','',basename(review$final_split_path)))
e <- readRDS(file.path('data/interim',paste0('Development_CV_Design_Evidence_',tag,'.rds')))
m <- read_prepared_model(file.path('data/processed',paste0('Model_Data_',tag,'_',e$selection$design_id,'.rds')))
features <- m$experiments$embeddings
raw <- m$raw_predictors
original <- fread('data/raw/embeddings/PixelEmbeddings_GTE50_2023_2025.csv',
  select=c('observation_id','sample_id','Year','Classname',features))
stopifnot(!anyDuplicated(original$observation_id),!anyDuplicated(raw$observation_id))
j <- match(raw$observation_id,original$observation_id)
stopifnot(!anyNA(j))
alignment <- rbindlist(lapply(c('sample_id','Year','Classname',features),function(n)
  data.table(column=n,mismatched_rows=sum(raw[[n]]!=original[[n]][j],na.rm=TRUE),
    missing_prepared=sum(is.na(raw[[n]])),missing_source=sum(is.na(original[[n]][j])))))
stopifnot(all(alignment$mismatched_rows==0),all(alignment$missing_prepared==0))
fwrite(alignment,file.path(out,'Embedding_Source_Alignment.csv'))
support <- list()
for(path in x$fit_paths[grepl('training_pool_0[123]__',x$fit_paths)]) {
  z <- readRDS(path)
  ids <- z$training_observation_ids
  selected <- raw[match(ids,observation_id)]
  stopifnot(!anyNA(selected$observation_id))
  s <- selected[,.(training_fields=uniqueN(sample_id),training_pixels=.N),by=Classname]
  s[,`:=`(training_pool_id=z$training_pool_id,learner=z$learner)]
  support[[path]] <- s
}
fwrite(rbindlist(support),file.path(out,'Spatial_Selected_Training_Support.csv'))
writeLines(c('# Embeddings result review','',
  'No models fitted. Reserved test data not accessed.',
  paste('Source alignment: all',nrow(raw),'prepared observations checked across 64 embedding bands, field ID, year and class; no mismatches or missing values.'),
  'This verifies the local join, not the original GEE imagery/year extraction.',
  'Temporal scores include classes not present in the source year; consult the shared-seven view for an additional restricted assessment.',
  'Spatio-temporal scores are means across three held-out folds per direction; temporal directions each have one evaluation.',
  'Confusion matrices pool field counts across folds within a direction. They are not averages of fold percentages.',
  'Weak-class confusion counts and actual sampled training representation are provided as CSV files.'),file.path(out,'Review.md'))
print(b[level=='field' & view=='full',.(evaluation_type,training_year,validation_year,learner,mean_macro_f1,mean_accuracy)],nrows=Inf)
message('Saved review outputs: ',out)
