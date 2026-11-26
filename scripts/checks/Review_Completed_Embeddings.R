# Step 1: audit and summarise saved development results. No model fits or test use.
library(data.table)
library(ggplot2)
source('scripts/lib/Development_Training_Workflow.R')
directory <- 'output/6.development_models/nested_embeddings_v1/train'
out <- file.path(directory,'evidence/review')
dir.create(out,recursive=TRUE,showWarnings=FALSE)
x <- readRDS(file.path(directory,'Evaluation_Results.rds'))
stopifnot(length(x$fit_paths)==45L,length(x$evaluation_paths)==81L,
  all(file.exists(c(x$fit_paths,x$evaluation_paths))))
audit <- list();unseen <- list()
for(path in x$evaluation_paths) {
  z <- readRDS(path);d <- z$result$field_predictions
  full <- z$result$metrics$field__full
  universe <- rownames(full$confusion)
  recalculated <- score_transfer_view(d,universe,unique(d$reference_class))
  probs <- unname(z$result$probability_columns)
  stopifnot(!anyDuplicated(d$sample_id),nrow(d)==full$records,
    max(abs(rowSums(as.matrix(d[,probs,with=FALSE]))-1))<1e-5,
    identical(unname(recalculated$confusion),unname(full$confusion)),
    abs(recalculated$accuracy-full$accuracy)<1e-12,
    abs(recalculated$macro_f1-full$macro_f1)<1e-12)
  audit[[path]] <- data.table(partition_id=z$partition_id,learner=z$learner,
    field_records=nrow(d),field_prediction_and_score_check='PASS')
  u <- z$result$unseen_validation_classes
  unseen[[path]] <- data.table(partition_id=z$partition_id,evaluation_type=z$evaluation_type,
    training_year=z$training_year,validation_year=z$validation_year,learner=z$learner,
    unseen_classes=paste(u,collapse=';'),unseen_reference_fields=sum(d$reference_class %in% u),
    validation_fields=nrow(d))
}
fwrite(rbindlist(audit),file.path(out,'Saved_Field_Prediction_Audit.csv'))
fwrite(rbindlist(unseen),file.path(out,'Classes_Absent_From_Training.csv'))
b <- copy(x$benchmark)
spatial <- b[evaluation_type=='spatial' & view=='full',
  .(learner,level,mean_macro_f1,sd_macro_f1,mean_accuracy,sd_accuracy)]
fwrite(spatial,file.path(out,'Spatial_Model_Comparison.csv'))
transfer <- b[evaluation_type!='spatial' & level=='field']
fwrite(transfer,file.path(out,'Transfer_Full_And_Shared_Seven.csv'))
class_summary <- x$per_class[grepl('^spatial_fold_',partition_id)&level=='field'&view=='full',
  .(reference_fields=sum(reference_records),predicted_fields=sum(predicted_records),
    correct_fields=sum(correct_records),mean_fold_f1=mean(f1,na.rm=TRUE)),by=.(Classname,learner)]
class_summary[,`:=`(pooled_recall=correct_fields/reference_fields,
  pooled_precision=ifelse(predicted_fields>0,correct_fields/predicted_fields,NA_real_))]
fwrite(class_summary,file.path(out,'Spatial_Class_Diagnostics.csv'))
plot_data <- transfer[,.(evaluation_type,direction=paste(training_year,'to',validation_year),
  learner,view,mean_macro_f1,sd_macro_f1)]
p <- ggplot(plot_data,aes(direction,mean_macro_f1,colour=learner,group=learner))+
  geom_point(size=2)+geom_line()+facet_grid(view~evaluation_type)+
  theme_minimal()+theme(axis.text.x=element_text(angle=45,hjust=1))+
  coord_cartesian(ylim=c(0,1))+labs(title='Embeddings: field macro-F1 by year direction',
    subtitle='Full target classes and shared-seven reference subset shown separately. Lines guide the eye.',
    x='Source year to target year',y='Field macro-F1')
ggsave(file.path(out,'Transfer_Performance.png'),p,width=13,height=8,dpi=150)
md_table <- function(d) {
  v <- copy(d)
  for(n in names(v)) if(is.numeric(v[[n]])) set(v,j=n,value=round(v[[n]],3))
  c(paste('|',paste(names(v),collapse=' | '),'|'),
    paste('|',paste(rep('---',ncol(v)),collapse=' | '),'|'),
    apply(as.matrix(v),1,function(row)paste('|',paste(row,collapse=' | '),'|')))
}
text <- c('# Completed embeddings review: step 1','',
  '45 fitted pool/learner combinations and 81 held-out development evaluations are saved. No models were trained for this review. Reserved and external test labels were not used.',
  '', '## Spatial comparison', '', md_table(spatial), '',
  'Linear SVM has the largest mean field macro-F1 (0.478), while XGBoost has the largest field OA (0.622). These small average differences do not establish statistical superiority with only three dependent folds.',
  'Pixel OA is higher than field OA: large fields contribute more pixels, whereas each field contributes one field prediction. Neither should substitute for class-level performance.',
  '', '## Transfer results', '',
  md_table(transfer[view=='full',.(evaluation_type,training_year,validation_year,learner,mean_macro_f1,mean_accuracy)]), '',
  'These full scores are not directly comparable across target years with different class sets. Earlier source years cannot predict classes absent from their training labels.',
  'The shared-seven CSV/plot restricts reference records to seven common classes; predictions outside this subset remain errors. It is not a separately trained seven-class model.',
  'Temporal-only evaluation permits location recurrence across years. Spatio-temporal evaluation holds out geographic folds as well as the target year. Results concern the development partitions, not the reserved geographic test.',
  '', '## Weak classes and data checks','',
  'Cowpea, Sorghum and OtherCrops are frequently predicted as Maize. For spatial XGBoost the counts are 12/20, 68/136 and 32/67 reference fields, respectively.',
  'Actual spatial training samples contain only 11-17 Cowpea fields and 354-495 Cowpea pixels, despite the maximum budget of 1000. Weighting cannot supply missing class diversity.',
  'OtherCrops is a heterogeneous label whose source definitions need review; heterogeneity as a cause is a hypothesis, not a confirmed explanation.',
  'All 81 saved field predictions reproduce their stored confusion matrices, OA and macro-F1; probabilities sum to one and field IDs are unique within evaluations.',
  'The earlier source audit checked all 302229 prepared observations, including all 64 embedding bands, field IDs, years and labels against the source export. It found no local alignment or missing-value problem.',
  'Original GEE imagery-year alignment, reference-label correctness and possible mixed crop boundaries have not been established by these checks.',
  '', '## Decision before the next stage','',
  'Keep all three fitted learners for now. Treat Linear SVM as the provisional spatial macro-F1 leader and retain RF/XGBoost as comparators; do not choose a single transfer winner by pooling incompatible year directions.',
  'The budget of 1000 is a practical fixed-setting screen choice, not a universal optimum. All 15 pools were tuned at this budget; comparisons with larger budgets were limited to the three screening examples.',
  'Do not tune using the reserved or independent test sets. Before scoring them, complete experiment-aware final-fit/evaluation code and specify the selection criterion.',
  'Next review item with Janice: examine the weak-class confusions and source label definitions, then agree the development criterion for selecting the 2025 mapping model.',
  '', '## Files','',
  '- Spatial_Model_Comparison.csv and Spatial_Class_Diagnostics.csv',
  '- Transfer_Full_And_Shared_Seven.csv and Transfer_Performance.png',
  '- Saved_Field_Prediction_Audit.csv and Classes_Absent_From_Training.csv',
  '- Weak_Class_Confusions.csv, Spatial_Selected_Training_Support.csv and Embedding_Source_Alignment.csv',
  '- spatial_Field_Confusion.png, temporal_Field_Confusion.png and spatio_temporal_Field_Confusion.png')
writeLines(text,file.path(out,'Completed_Embeddings_Review.md'))
print(spatial)
message('Step 1 saved-result audit complete: ',out)
