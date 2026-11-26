# 05: Join RAW predictors once; reuse 04's IDs without sampling again.
# Imputation/scaling must be fitted inside each inner/outer training split in 06.
# A shared raw table avoids merging differently preprocessed CV rows into one task.
library(data.table)
project_dir <- getwd()
review <- readRDS(file.path(project_dir,"data/interim/Reference_Data_Review.rds"))
split_path <- review$final_split_path
split <- readRDS(split_path)
split_tag <- tools::file_path_sans_ext(sub(
  "^Development_Test_Split_All_Classes_","",basename(split_path)))
evidence_path <- file.path(project_dir,"data/interim",paste0(
  "Development_CV_Design_Evidence_",split_tag,".rds"))
evidence <- readRDS(evidence_path)
design_id <- evidence$selection$design_id
if (is.null(design_id)) stop("Select development CV in 03 first.")
sampling_path <- file.path(project_dir,"data/processed",paste0(
  "Training_Pixel_Samples_",split_tag,"_",design_id,".rds"))
if (!file.exists(sampling_path)) stop("Run revised 04 first: ",sampling_path)
samples <- readRDS(sampling_path)
if(!identical(samples$settings$sampling_policy,"class_budget_learning_curve"))
  stop("Run updated Script 04 first; old participation-cap samples are not supported.")
stopifnot(length(samples$training_pools)>0,length(samples$evaluation_runs)>0)
current_md5 <- tools::md5sum(names(samples$provenance$input_md5))
stopifnot(identical(unname(current_md5),unname(samples$provenance$input_md5)),
          identical(samples$design_id,design_id))
cv <- readRDS(samples$cv_path)
availability <- samples$pixel_availability[predictor_eligible==TRUE]
stopifnot(!anyDuplicated(availability$observation_id),
          all(availability$sample_id %in%
                split$field_assignments[partition=="development",sample_id]))
ids <- c("observation_id","sample_id","Year","Classname")
schema <- samples$predictor_schema
features <- unique(unlist(schema,use.names=FALSE))
experiments <- list(
  sentinel1=schema$sentinel1,sentinel2=schema$sentinel2,
  sentinel1_sentinel2=c(schema$sentinel1,schema$sentinel2),
  embeddings=schema$embeddings,sentinel1_sentinel2_embeddings=features)
stopifnot(!anyDuplicated(features),all(lengths(experiments)>0))
canonical <- copy(availability[,..ids])
setorder(canonical,observation_id)
verify_measurements <- function(x) {
  stopifnot(!anyDuplicated(x$observation_id))
  j <- match(x$observation_id,canonical$observation_id)
  stopifnot(!anyNA(j),all(x$sample_id==canonical$sample_id[j]),
            all(x$Year==canonical$Year[j]),
            all(x$Classname==canonical$Classname[j]))
}
embedding_path <- file.path(project_dir,"data/raw/embeddings",
                           "PixelEmbeddings_GTE50_2023_2025.csv")
# The cache key excludes sampling budgets and row mappings. It depends on the
# source checksums, complete eligible ID/label sequence, schema and cache version.
source(file.path(project_dir,"scripts/lib/Predictor_Cache.R"))
cache_sources <- c(embedding_path,
  file.path(project_dir,"data/raw/sentinel/Monthly_Sentinel_2023_v3_Local.csv"),
  file.path(project_dir,"data/raw/sentinel/Monthly_Sentinel_2024_v3_Local.csv"),
  file.path(project_dir,"data/interim/Monthly_Sentinel_2025_All_Classes.rds"))
cache_signature <- common_predictor_signature(cache_sources,canonical,schema)
build_raw_predictors <- function() {
embedding <- fread(embedding_path,select=c(ids,schema$embeddings))
embedding <- embedding[observation_id %in% canonical$observation_id]
verify_measurements(embedding)
stopifnot(setequal(embedding$observation_id,canonical$observation_id),
          all(vapply(embedding[,schema$embeddings,with=FALSE],is.numeric,logical(1))),
          all(vapply(embedding[,schema$embeddings,with=FALSE],
                     function(x)all(is.finite(x)),logical(1))))
embedding <- embedding[match(canonical$observation_id,observation_id)]
raw <- cbind(canonical,embedding[,schema$embeddings,with=FALSE])
rm(embedding)
sentinel_paths <- c(
  file.path(project_dir,"data/raw/sentinel/Monthly_Sentinel_2023_v3_Local.csv"),
  file.path(project_dir,"data/raw/sentinel/Monthly_Sentinel_2024_v3_Local.csv"),
  file.path(project_dir,"data/interim/Monthly_Sentinel_2025_All_Classes.rds"))
sentinel_features <- c(schema$sentinel1,schema$sentinel2)
tables <- vector("list",length(sentinel_paths))
for (i in seq_along(sentinel_paths)) {
  path <- sentinel_paths[i]
  if (grepl("[.]rds$",path)) {
    s <- as.data.table(readRDS(path))
    s <- s[,c(ids,sentinel_features),with=FALSE]
  } else s <- fread(path,select=c(ids,sentinel_features))
  s <- s[observation_id %in% canonical$observation_id]
  verify_measurements(s)
  stopifnot(all(vapply(s[,..sentinel_features],is.numeric,logical(1))))
  # Non-finite measurements are explicit NA, not imputed using validation.
  for (feature in sentinel_features) {
    bad <- which(!is.finite(s[[feature]]))
    if (length(bad)) set(s,bad,feature,NA_real_)
  }
  tables[[i]] <- s[,c("observation_id",sentinel_features),with=FALSE]
  message("Joined predictor source: ",basename(path))
  rm(s)
}
sentinel <- rbindlist(tables)
stopifnot(!anyDuplicated(sentinel$observation_id),
          setequal(sentinel$observation_id,canonical$observation_id))
sentinel <- sentinel[match(canonical$observation_id,observation_id)]
raw <- cbind(raw,sentinel[,..sentinel_features])
rm(sentinel,tables)
stopifnot(!anyDuplicated(raw$observation_id),nrow(raw)==nrow(canonical))

  raw
}
model_output_path <- file.path(project_dir,"data/processed",paste0(
  "Model_Data_",split_tag,"_",design_id,".rds"))
cached <- get_common_predictors(
  directory=file.path(project_dir,"data/interim/predictor_cache"),
  signature=cache_signature,canonical=canonical,schema=schema,
  builder=build_raw_predictors,seed_model_path=model_output_path)
raw <- cached$raw
# Metadata are separate and must never be included as predictors.
allocation <- evidence$allocations[[cv$settings$allocation_id]]$assignment
field_metadata <- allocation[sample_id %in% raw$sample_id,
  .(sample_id,Year,Classname,location_group,block_id,outer_fold=fold)]
stopifnot(!anyDuplicated(field_metadata$sample_id),
          setequal(field_metadata$sample_id,raw$sample_id))
# Store the shared raw table once. Map saved IDs, never redraw training samples.
# A training pool can be used by two target-year evaluations.
training_pools <- list(); pool_summaries <- list(); budget_summaries <- list()
map_rows <- function(observation_ids) {
  positions <- match(observation_ids,raw$observation_id)
  stopifnot(!anyNA(positions),!anyDuplicated(positions),
    identical(raw$observation_id[positions],observation_ids))
  positions
}
for(pool_id in names(samples$training_pools)) {
  p <- samples$training_pools[[pool_id]]
  pool_rows <- map_rows(p$training_candidate_observation_ids)
  stopifnot(setequal(raw$sample_id[pool_rows],p$training_sample_ids),
    setequal(raw$Classname[pool_rows],p$source_classes))
  mapped <- list()
  for(label in names(p$samples)) {
    a <- p$samples[[label]]
    rows <- map_rows(a$training_observation_ids)
    stopifnot(all(rows %in% pool_rows),
      setequal(raw$sample_id[rows],raw$sample_id[pool_rows]))
    actual <- raw[rows,.(selected_pixels=.N,represented_fields=uniqueN(sample_id)),by=Classname]
    recorded <- a$class_counts_and_candidate_weights
    j <- match(recorded$Classname,actual$Classname)
    stopifnot(!anyNA(j),all(recorded$selected_pixels==actual$selected_pixels[j]),
      all(recorded$represented_fields==actual$represented_fields[j]))
    mapped[[label]] <- list(class_budget=a$class_budget,training_rows=rows,
      class_counts_and_candidate_weights=recorded)
    budget_summaries[[paste(pool_id,label)]] <- data.table(
      training_pool_id=pool_id,budget_label=label,class_budget=a$class_budget,
      sampled_training_pixels=length(rows),represented_fields=uniqueN(raw$sample_id[rows]),
      represented_classes=uniqueN(raw$Classname[rows]))
  }
  training_pools[[pool_id]] <- list(
    training_candidate_rows=pool_rows,source_classes=p$source_classes,
    training_sample_ids=p$training_sample_ids,
    minimum_budget_for_all_fields=p$minimum_budget_for_all_fields,
    samples=mapped,inner_partitions_ready=FALSE)
  pool_summaries[[pool_id]] <- data.table(training_pool_id=pool_id,
    candidate_pixels=length(pool_rows),training_fields=uniqueN(raw$sample_id[pool_rows]),
    source_classes=length(p$source_classes),
    training_years=paste(sort(unique(raw$Year[pool_rows])),collapse=", "),
    feasible_budgets=paste(names(mapped),collapse=", "))
}
evaluation_runs <- list(); summaries <- list()
for(partition_id in names(samples$evaluation_runs)) {
  r <- samples$evaluation_runs[[partition_id]]
  p <- training_pools[[r$training_pool_id]]
  validation_rows <- map_rows(r$validation_observation_ids)
  pool_rows <- p$training_candidate_rows
  stopifnot(!any(pool_rows %in% validation_rows),
    !any(raw$sample_id[pool_rows] %in% r$embargo_sample_ids),
    setequal(raw$sample_id[validation_rows],r$validation_sample_ids))
  if(r$evaluation_type!="spatial")
    stopifnot(all(raw$Year[pool_rows]==r$training_year),
              all(raw$Year[validation_rows]==r$validation_year))
  if(r$evaluation_type=="spatio_temporal") {
    tr_meta <- field_metadata[sample_id %in% raw$sample_id[pool_rows]]
    va_meta <- field_metadata[sample_id %in% raw$sample_id[validation_rows]]
    stopifnot(!any(tr_meta$location_group %in% va_meta$location_group),
      !any(tr_meta$block_id %in% va_meta$block_id),
      !any(tr_meta$outer_fold==r$outer_fold),all(va_meta$outer_fold==r$outer_fold))
  }
  unseen <- setdiff(unique(raw$Classname[validation_rows]),p$source_classes)
  stopifnot(setequal(unseen,r$validation_classes_unseen_in_training))
  evaluation_runs[[partition_id]] <- list(evaluation_type=r$evaluation_type,
    training_pool_id=r$training_pool_id,validation_rows=validation_rows,
    validation_sample_ids=r$validation_sample_ids,training_year=r$training_year,
    validation_year=r$validation_year,outer_fold=r$outer_fold,
    embargo_sample_ids=r$embargo_sample_ids,shared_classes=r$shared_classes,
    validation_classes_unseen_in_training=unseen,
    lost_training_sample_ids=r$lost_training_sample_ids,
    lost_validation_sample_ids=r$lost_validation_sample_ids)
  summaries[[partition_id]] <- data.table(partition_id=partition_id,
    evaluation_type=r$evaluation_type,training_pool_id=r$training_pool_id,
    training_year=r$training_year,validation_year=r$validation_year,
    outer_fold=r$outer_fold,training_candidate_pixels=length(pool_rows),
    validation_pixels=length(validation_rows),
    training_fields=uniqueN(raw$sample_id[pool_rows]),
    validation_fields=uniqueN(raw$sample_id[validation_rows]),
    unseen_validation_classes=paste(unseen,collapse="; "))
}
stopifnot(length(training_pools)==length(samples$training_pools),
  length(evaluation_runs)==length(samples$evaluation_runs),
  all(vapply(experiments,function(z) !any(z %in% c(ids,"location_group","block_id","outer_fold")),logical(1))))
# Audit counts only: these values never choose imputation/scaling/feature removal.
missingness <- rbindlist(lapply(features,function(feature) {
  count <- sum(is.finite(raw[[feature]]))
  data.table(feature=feature,rows=nrow(raw),finite_values=count,
    missing_values=nrow(raw)-count)
}))
model_data <- list(settings=samples$settings,design_id=design_id,split_id=split$design_id,
  sampling_path=sampling_path,cv_path=samples$cv_path,partitions_path=samples$partitions_path,
  raw_predictor_cache_path=cached$path,raw_predictor_cache_md5=cached$md5,
  experiments=experiments,field_metadata=field_metadata,
  training_pools=training_pools,evaluation_runs=evaluation_runs,
  pool_summary=rbindlist(pool_summaries),budget_summary=rbindlist(budget_summaries),
  budget_plan=samples$budget_plan,run_summary=rbindlist(summaries),
  predictor_availability=missingness,
  preprocessing=list(status="deferred_to_fit_specific_mlr3pipelines_in_06",
    nonfinite="represented_as_NA",imputation="training_only_median",
    scaling="training_only_for_multinomial_and_svm",
    feature_handling="training_only_removeconstants",
    inner_tuning="restrict_to_training_pool_then_apply_saved_spatial_labels_and_gap"),
  status="raw_transfer_budget_inputs_ready_run_06_check",
  provenance=list(input_md5=tools::md5sum(unique(c(sampling_path,evidence_path,cached$path,
      names(samples$provenance$input_md5)))),
    script_md5=tools::md5sum(file.path(project_dir,"scripts/preparation/05_Prepare_Model_Data.R")),
    session_info=capture.output(sessionInfo())))
output_path <- file.path(project_dir,"data/processed",paste0(
  "Model_Data_",split_tag,"_",design_id,".rds"))
if(file.exists(output_path)) {
  backup <- file.path(project_dir,"archive/model_preparation",format(Sys.time(),"%Y%m%d_%H%M%S"))
  dir.create(backup,recursive=TRUE,showWarnings=FALSE)
  stopifnot(file.copy(output_path,file.path(backup,basename(output_path))))
}
saveRDS(model_data,output_path)
report_dir <- file.path(project_dir,"output/model_preparation",split_tag)
dir.create(report_dir,recursive=TRUE,showWarnings=FALSE)
fwrite(model_data$pool_summary,file.path(report_dir,"Training_Pool_Row_Summary.csv"))
fwrite(model_data$budget_summary,file.path(report_dir,"Budget_Row_Summary.csv"))
fwrite(model_data$run_summary,file.path(report_dir,"Evaluation_Row_Summary.csv"))
table_text <- function(x) {
  fence<-strrep(intToUtf8(96L),3)
  c(paste0(fence,"text"),capture.output(print(x,nrows=Inf)),fence)
}
writeLines(c("# Shared raw inputs for spatial and year-transfer development","",
  paste("Design:",design_id),
  "One cached raw predictor table; five feature sets use the same saved pixel IDs.",
  paste("Cache:",cached$path),
  "Model_Data stores row mappings and a verified cache reference, not a second predictor-table copy.",
  "No sampling/redrawing in 05: each budget maps Script 04's exact selected observation IDs.",
  "Identical source-year training pools are shared across target years; evaluations remain separate.",
  "Field/observation/year/group/block/fold identifiers are metadata, not model predictors.",
  "No reserved test rows. No fitted imputation, scaling, feature removal or learner.",
  "Full candidate pools remain available for training-only inner sampling and inverse-frequency weighting.",
  "Source-year labels define the learner's class universe; unseen target labels remain in evaluation metadata.",
  "Shared-seven-class assessment retains original predictions; no renormalising to the shared subset.",
  "Next: Script 06 check mode validates source-year inner partitions; then the user runs a smoke test.",
  "","## Predictor combinations",table_text(data.table(experiment=names(experiments),predictors=lengths(experiments))),
  "","## Predictor missingness audit",
  table_text(missingness[, .(
    predictors=.N,rows=rows[1],
    maximum_missing_values=max(missing_values),
    maximum_missing_pct=round(100*max(missing_values/rows),2),
    worst_variable=feature[which.max(missing_values)]
  ),by=.(predictor_group=fifelse(grepl('^A[0-9]',feature),'Embeddings',
    fifelse(grepl('^S1',feature),'Sentinel-1','Sentinel-2')))]),
  "Percentages refer to the single most-missing variable in each predictor group, not entirely missing pixel records or the percentage missing across all variables.",
  "Non-finite predictor values count as missing. These are descriptive development-data checks, not feature-selection rules.",
  "Imputation is not fitted here: training-only medians are fitted separately inside each inner training split and outer training refit in 06.",
  "","## Distinct training pools",table_text(model_data$pool_summary),
  "","## Evaluation row mappings",table_text(model_data$run_summary),
  "","## Saved raw inputs",output_path),
  file.path(report_dir,"Model_Preparation_Evidence.md"))
print(model_data$run_summary[,.(partitions=.N),by=evaluation_type])
print(data.table(training_pools=length(training_pools),pixel_records=nrow(raw),predictors=length(features)))
print(data.table(experiment=names(experiments),predictors=lengths(experiments)))
message("Saved shared raw model inputs: ",output_path)
message("No fitted models/preprocessing. Next: Script 06 in check mode, then a user-run smoke test.")
