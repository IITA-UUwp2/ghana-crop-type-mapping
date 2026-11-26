# 04: common predictor eligibility and class-budget learning-curve sampling plan.
# Run from the project root. No models, imputation, or test evaluation here.
# Validation is not balanced: retain all candidates with the same predictor rule,
# recording every loss. 05 must consume these IDs without sampling again.
library(data.table)
project_dir <- getwd()

# Adjustable policy. This cap preserves field participation without replacement;
# it is our working design, not a number prescribed by a reference paper.
sampling_policy <- "class_budget_learning_curve"
class_budget_candidates <- c(100L,200L,500L,1000L,2000L,5000L)
include_all_pixels_endpoint <- FALSE # Optional comparison, not required for weighting.
random_seed <- 123L
require_complete_embeddings <- TRUE # Common cohort for all five feature sets.
stopifnot(length(class_budget_candidates)>0,!anyDuplicated(class_budget_candidates),
          all(is.finite(class_budget_candidates)),all(class_budget_candidates>=1),
          all(class_budget_candidates==as.integer(class_budget_candidates)))
source(file.path(project_dir,"scripts/lib/Mlr3_Training_Engine.R"))

review <- readRDS(file.path(project_dir,"data/interim/Reference_Data_Review.rds"))
split_path <- review$final_split_path
split <- readRDS(split_path)
split_tag <- tools::file_path_sans_ext(sub(
  "^Development_Test_Split_All_Classes_","",basename(split_path)))
evidence_path <- file.path(project_dir,"data/interim",paste0(
  "Development_CV_Design_Evidence_",split_tag,".rds"))
evidence <- readRDS(evidence_path)
design_id <- evidence$selection$design_id
if (is.null(design_id)) stop("Select a reviewed CV design in 03 first.")
cv_path <- file.path(project_dir,"data/interim",paste0(
  "Development_CV_",split_tag,"_",design_id,".rds"))
cv <- readRDS(cv_path)
stopifnot(identical(cv$split_md5,tools::md5sum(split_path)),
          identical(cv$buffer_diagnostics_md5,tools::md5sum(cv$buffer_diagnostics_path)),
          identical(cv$coverage_md5,tools::md5sum(cv$coverage_path)),
          sampling_policy=="class_budget_learning_curve",require_complete_embeddings,
          length(random_seed)==1L,is.finite(random_seed))
coverage <- readRDS(cv$coverage_path)
column <- paste0("coverage_buffer_",format(cv$settings$buffer_distance_m,
                 scientific=FALSE,trim=TRUE),"m_pct")
pixels <- copy(coverage$pixel_coverage[
  get(column)>0 & get(column)>=cv$settings$minimum_coverage_pct])
stopifnot(all(pixels$partition=="development"),
          !anyDuplicated(pixels$observation_id))

embedding_path <- file.path(project_dir,"data/raw/embeddings",
                           "PixelEmbeddings_GTE50_2023_2025.csv")
embedding_features <- paste0("A",sprintf("%02d",0:63))
id_columns <- c("observation_id","sample_id","Year","Classname")
embedding <- fread(embedding_path,select=c(
  id_columns,"embedding_status",embedding_features))
# Extra tile candidates outside the agreed registry do not enter this cohort.
embedding <- embedding[observation_id %in% pixels$observation_id]
stopifnot(!anyDuplicated(embedding$observation_id))
embedding[,embedding_complete := !is.na(embedding_status) &
  embedding_status=="complete" & Reduce(`&`,lapply(.SD,is.finite)),
  .SDcols=embedding_features]
verify_labels <- function(measurements,reference) {
  j <- match(measurements$observation_id,reference$observation_id)
  stopifnot(!anyNA(j),all(measurements$sample_id==reference$sample_id[j]),
            all(measurements$Year==reference$Year[j]),
            all(measurements$Classname==reference$Classname[j]))
}
verify_labels(embedding,pixels)
j <- match(pixels$observation_id,embedding$observation_id)
pixels[,embedding_record_present := !is.na(j)]
pixels[,embedding_complete := embedding$embedding_complete[j]]
pixels[is.na(embedding_complete),embedding_complete:=FALSE]
rm(embedding)

# Use the combined 2025 table, including Cowpea and Sorghum.
sentinel_paths <- c(
  file.path(project_dir,"data/raw/sentinel/Monthly_Sentinel_2023_v3_Local.csv"),
  file.path(project_dir,"data/raw/sentinel/Monthly_Sentinel_2024_v3_Local.csv"),
  file.path(project_dir,"data/interim/Monthly_Sentinel_2025_All_Classes.rds"))
sentinel_status <- list()
predictor_schema <- NULL
for (i in seq_along(sentinel_paths)) {
  path <- sentinel_paths[i]
  if (grepl("[.]rds$",path)) {
    s <- as.data.table(readRDS(path))
  } else s <- fread(path)
  s1 <- grep("^S1_ASC_",names(s),value=TRUE)
  s1 <- s1[!grepl("_n_(obs|tracks)$",s1)]
  s2 <- grep("^S2_",names(s),value=TRUE)
  s2 <- s2[!grepl("_n_(clear|raw)$",s2)]
  stopifnot(length(s1)>0,length(s2)>0)
  schema <- list(sentinel1=sort(s1),sentinel2=sort(s2),embeddings=embedding_features)
  if (is.null(predictor_schema)) predictor_schema <- schema else
    stopifnot(identical(schema,predictor_schema))
  s <- s[observation_id %in% pixels$observation_id]
  stopifnot(!anyDuplicated(s$observation_id))
  verify_labels(s,pixels)
  # Missing Sentinel measurements remain explicit for training-only imputation
  # in 05/06. Even rows with a whole group missing are counted, not hidden.
  s[,s1_any_finite:=Reduce(`|`,lapply(.SD,is.finite)),.SDcols=s1]
  s[,s2_any_finite:=Reduce(`|`,lapply(.SD,is.finite)),.SDcols=s2]
  sentinel_status[[i]] <- s[,.(observation_id,s1_any_finite,s2_any_finite)]
  message("Checked predictor availability: ",basename(path))
  rm(s)
}
status <- rbindlist(sentinel_status)
stopifnot(!anyDuplicated(status$observation_id))
j <- match(pixels$observation_id,status$observation_id)
pixels[,sentinel_record_present:=!is.na(j)]
pixels[,s1_any_finite:=status$s1_any_finite[j]]
pixels[,s2_any_finite:=status$s2_any_finite[j]]
pixels[,predictor_eligible:=embedding_complete & sentinel_record_present]
pixels[,eligibility_reason:=fifelse(!embedding_record_present,"embedding_record_absent",
  fifelse(!embedding_complete,"embedding_incomplete",
  fifelse(!sentinel_record_present,"sentinel_record_absent","eligible")))]

field_availability <- pixels[,.(
  buffered_pixels=.N,usable_pixels=sum(predictor_eligible),
  incomplete_embedding_pixels=sum(!embedding_complete),
  missing_sentinel_records=sum(!sentinel_record_present),
  all_s1_missing_pixels=sum(sentinel_record_present & !s1_any_finite,na.rm=TRUE),
  all_s2_missing_pixels=sum(sentinel_record_present & !s2_any_finite,na.rm=TRUE)
),by=.(sample_id,Year,Classname)]
availability_summary <- field_availability[,.(
  buffered_fields=.N,usable_fields=sum(usable_pixels>0),
  lost_fields=sum(usable_pixels==0),buffered_pixels=sum(buffered_pixels),
  usable_pixels=sum(usable_pixels)
),by=.(Year,Classname)]

# Load the agreed spatial/temporal/spatio-temporal OUTER partitions.
# Inner training samples must be recalculated by the learner on its own subset.
partitions_path <- file.path(project_dir,"data/interim",paste0(
  "Development_Evaluation_Partitions_",split_tag,".rds"))
if(!file.exists(partitions_path)) stop("Run 03E to define development partitions first.")
partition_evidence <- readRDS(partitions_path)
stopifnot(identical(partition_evidence$cv_path,cv_path),
  identical(unname(tools::md5sum(names(partition_evidence$input_md5))),
            unname(partition_evidence$input_md5)))
eligible <- pixels[predictor_eligible==TRUE]
setorder(eligible,Classname,sample_id,observation_id)
budgets <- c(sort(unique(class_budget_candidates)),if(include_all_pixels_endpoint) 0L)
training_pools <- list(); evaluation_runs <- list()
pool_keys <- character(); pool_ids <- character()
budget_tables <- list(); class_tables <- list(); loss_tables <- list()
for(partition_id in names(partition_evidence$partitions)) {
  r <- partition_evidence$partitions[[partition_id]]
  training <- eligible[sample_id %in% r$training_sample_ids]
  validation <- eligible[sample_id %in% r$validation_sample_ids]
  stopifnot(nrow(training)>0,nrow(validation)>0,
    !any(training$observation_id %in% validation$observation_id),
    !any(training$sample_id %in% r$embargo_sample_ids))
  if(r$evaluation_type!="spatial")
    stopifnot(all(training$Year==r$training_year),all(validation$Year==r$validation_year))
  # Source years have different class universes. Preserve validation labels absent
  # from training for reporting, never add them to the fitted learner's labels.
  source_classes <- sort(unique(training$Classname))
  expected_classes <- sort(unique(partition_evidence$field_metadata[
    sample_id %in% r$training_sample_ids,Classname]))
  missing_after_screening <- setdiff(expected_classes,source_classes)
  if(length(missing_after_screening)) stop("Predictor screening removes source classes in ",
    partition_id,": ",paste(missing_after_screening,collapse=", "))
  key <- digest::digest(training$observation_id,algo="xxhash64")
  cached <- match(key,pool_keys)
  if(is.na(cached)) {
    pool_id <- sprintf("training_pool_%02d",length(training_pools)+1L)
    pool_keys <- c(pool_keys,key);pool_ids <- c(pool_ids,pool_id)
    counts <- training[,.(available_pixels=.N,training_fields=uniqueN(sample_id)),by=Classname]
    minimum_budget <- max(counts$training_fields)
    # The sampling adapter sees an ID-only task; the placeholder is never used
    # to train anything and is not saved as a predictor.
    dummy <- training[,.(observation_id,sample_id,Classname,sampling_placeholder=0)]
    task <- make_development_task(dummy,"sampling_placeholder",source_classes)
    samples <- list()
    for(budget in budgets) {
      label <- if(budget==0L) "all" else as.character(budget)
      feasible <- budget==0L || budget>=minimum_budget
      budget_tables[[paste(pool_id,label)]] <- data.table(
        training_pool_id=pool_id,budget_label=label,class_budget=budget,
        feasible=feasible,minimum_budget_for_all_fields=minimum_budget,
        reason=if(feasible) "eligible" else "budget_smaller_than_training_field_count",
        source_classes=length(source_classes),training_fields=uniqueN(training$sample_id),
        available_training_pixels=nrow(training))
      if(!feasible) next # Do not silently raise a requested budget.
      selected <- field_budget_rows(task,as.integer(budget),random_seed)
      ids <- training$observation_id[selected$rows]
      sampled <- training[match(ids,observation_id)]
      stopifnot(setequal(training$sample_id,sampled$sample_id),!anyDuplicated(ids))
      totals <- sampled[,.(selected_pixels=.N,represented_fields=uniqueN(sample_id)),by=Classname]
      totals <- merge(counts,totals,by="Classname")
      expected <- if(budget==0L) totals$available_pixels else pmin(totals$available_pixels,budget)
      stopifnot(all(totals$selected_pixels==expected),all(totals$represented_fields==totals$training_fields))
      totals[,inverse_frequency_weight:=nrow(sampled)/(length(source_classes)*selected_pixels)]
      totals[,total_class_weight:=selected_pixels*inverse_frequency_weight]
      stopifnot(max(totals$total_class_weight)-min(totals$total_class_weight)<1e-7)
      totals[,`:=`(training_pool_id=pool_id,budget_label=label,class_budget=budget)]
      class_tables[[paste(pool_id,label)]] <- totals
      samples[[label]] <- list(class_budget=budget,training_observation_ids=ids,
        class_counts_and_candidate_weights=totals)
    }
    if(!length(samples)) stop("No feasible class budget for ",pool_id,
      "; add a budget >= ",minimum_budget," to class_budget_candidates.")
    # Samples under higher budgets contain lower-budget selections.
    if(length(samples)>1L) for(j in seq_len(length(samples)-1L))
      stopifnot(all(samples[[j]]$training_observation_ids %in% samples[[j+1L]]$training_observation_ids))
    training_pools[[pool_id]] <- list(source_classes=source_classes,
      training_sample_ids=unique(training$sample_id),
      training_candidate_observation_ids=training$observation_id,
      minimum_budget_for_all_fields=minimum_budget,samples=samples)
  } else {
    pool_id <- pool_ids[cached]
    stopifnot(identical(training$observation_id,training_pools[[pool_id]]$training_candidate_observation_ids))
  }
  evaluation_runs[[partition_id]] <- list(
    evaluation_type=r$evaluation_type,training_year=r$training_year,
    validation_year=r$validation_year,outer_fold=r$outer_fold,training_pool_id=pool_id,
    validation_observation_ids=validation$observation_id,
    validation_sample_ids=unique(validation$sample_id),embargo_sample_ids=r$embargo_sample_ids,
    shared_classes=partition_evidence$shared_classes,
    validation_classes_unseen_in_training=setdiff(unique(validation$Classname),source_classes),
    lost_training_sample_ids=setdiff(r$training_sample_ids,training$sample_id),
    lost_validation_sample_ids=setdiff(r$validation_sample_ids,validation$sample_id),
    inner_partitions_ready=FALSE)
  loss_tables[[partition_id]] <- data.table(partition_id=partition_id,
    evaluation_type=r$evaluation_type,training_pool_id=pool_id,
    training_fields=uniqueN(training$sample_id),training_pixels=nrow(training),
    validation_fields=uniqueN(validation$sample_id),validation_pixels=nrow(validation),
    lost_training_fields=length(evaluation_runs[[partition_id]]$lost_training_sample_ids),
    lost_validation_fields=length(evaluation_runs[[partition_id]]$lost_validation_sample_ids),
    unseen_validation_classes=paste(evaluation_runs[[partition_id]]$validation_classes_unseen_in_training,collapse="; "))
}
input_paths <- c(split_path,cv_path,cv$coverage_path,cv$buffer_diagnostics_path,
  partitions_path,embedding_path,sentinel_paths)
result <- list(
  settings=c(cv$settings,list(sampling_policy=sampling_policy,
    class_budget_candidates=class_budget_candidates,
    include_all_pixels_endpoint=include_all_pixels_endpoint,
    sampling_seed=random_seed,require_complete_embeddings=require_complete_embeddings,
    weighting="inverse_frequency",budget_zero_means="all_eligible_training_pixels")),
  design_id=design_id,split_id=split$design_id,split_path=split_path,cv_path=cv_path,
  partitions_path=partitions_path,predictor_schema=predictor_schema,
  pixel_availability=pixels[,.(observation_id,sample_id,Year,Classname,
    embedding_record_present,embedding_complete,sentinel_record_present,
    s1_any_finite,s2_any_finite,predictor_eligible,eligibility_reason)],
  field_availability=field_availability,availability_summary=availability_summary,
  budget_plan=rbindlist(budget_tables),class_counts=rbindlist(class_tables),
  training_pools=training_pools,evaluation_runs=evaluation_runs,
  run_summary=rbindlist(loss_tables),
  status="outer_budget_samples_ready_inner_sampling_recomputed_in_06",
  provenance=list(input_md5=tools::md5sum(input_paths),
    script_md5=tools::md5sum(file.path(project_dir,"scripts/preparation/04_Sample_Training_Pixels.R")),
    engine_md5=tools::md5sum(file.path(project_dir,"scripts/lib/Mlr3_Training_Engine.R")),
    session_info=capture.output(sessionInfo())))
output_dir <- file.path(project_dir,"data/processed")
dir.create(output_dir,recursive=TRUE,showWarnings=FALSE)
output_path <- file.path(output_dir,paste0("Training_Pixel_Samples_",split_tag,"_",design_id,".rds"))
if(file.exists(output_path)) {
  backup <- file.path(project_dir,"archive/sampling_evidence",format(Sys.time(),"%Y%m%d_%H%M%S"))
  dir.create(backup,recursive=TRUE,showWarnings=FALSE)
  stopifnot(file.copy(output_path,file.path(backup,basename(output_path))))
}
saveRDS(result,output_path)
report_dir <- file.path(project_dir,"output/training_sampling",split_tag)
dir.create(report_dir,recursive=TRUE,showWarnings=FALSE)
fwrite(result$budget_plan,file.path(report_dir,"Class_Budget_Feasibility.csv"))
fwrite(result$class_counts,file.path(report_dir,"Class_Budget_Counts_And_Weights.csv"))
fwrite(result$run_summary,file.path(report_dir,"Development_Evaluation_Sampling_Summary.csv"))
writeLines(c("# Class-budget learning-curve preparation","",
  paste("Spatial design:",design_id),
  paste("Candidate budgets per class:",paste(class_budget_candidates,collapse=", ")),
  paste("Optional all-pixels endpoint:",include_all_pixels_endpoint),
  "Budgets below a class's training-field count are flagged and skipped, never silently raised.",
  "Every eligible training field contributes at least one pixel. Sampling is without replacement.",
  "Remaining pixels are random within class: larger remaining field capacity gives larger expected contribution.",
  "Samples are nested across increasing budgets. Small classes contribute all available pixels.",
  "Training pools shared by multiple target years are stored once; validation data never determine weights or sampling.",
  "Candidate inverse-frequency weights are calculated from sampled source-class totals; recompute inside each inner training fit.",
  "Validation is not sampled. Classes absent from training remain explicitly labelled in the evaluation metadata.",
  "These are outer samples for planning/refit; never use them to construct inner validation.",
  "This script prepares samples only; it does not select a budget. Script 06 constructs source-year-only inner splits and recomputes sampling, weights and preprocessing within each training fit.",
  "Next: 05 prepares predictor data; 06A screens class budgets; 06 performs tuned development evaluation. Reserved-test evaluation is a separate stage.",
  paste("Reusable object:",output_path)),
  file.path(report_dir,"Training_Sampling_Evidence.md"))
print(result$run_summary[,.(partitions=.N),by=evaluation_type])
print(result$budget_plan[,.(training_pools=.N,feasible_pools=sum(feasible)),by=budget_label])
message("Saved class-budget plan: ",output_path)
message("No fits. Samples ready for predictor preparation in 05; budget screening and nested tuning occur later.")
