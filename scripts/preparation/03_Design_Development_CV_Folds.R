# 03_Design_Development_CV_Folds.R
# Compare TRAINING/VALIDATION designs within fixed DEVELOPMENT data.
# Candidate evidence is retained; the explicitly reviewed choice is saved below.
# No model is trained.
# Touching alone does not define groups. Reuse 02A location groups and exclude
# all final-test, test-gap-embargo, and reference-excluded records.
library(sf)
library(data.table)

project_dir <- getwd()
cv_block_sizes_m <- c(1000, 2000, 5000, 10000)
cv_fold_counts <- c(3L, 4L, 5L, 6L)
cv_separation_distances_m <- c(0, 250, 500, 1000)
cv_search_iterations <- 100L
random_seed <- 123L
# Agreed after reviewing post-buffer outer/inner support, 2026-10-23.
# Keep the full candidate grid above as evidence; select this working design.
selected_cv_design_id <- "block_10000m_folds_3_buffer_5m_coverage_50pct_gap_250m"
sensitivity_cv_design_id <- "block_10000m_folds_3_buffer_5m_coverage_50pct_gap_500m"
cv_decision_basis <- paste(
  "Reviewed post-buffer design: 5 m buffer, >=50% coverage, 10 km blocks, three outer folds and 250 m gap.",
  "Outer training-field appearance loss is 2.60%; minimum class support is 11 training / 3 validation fields.",
  "All six inner splits retain all classes; minimum support is 3 training / 3 validation fields.",
  "Keep 500 m as sensitivity (4.45% outer field loss, same minimum class support).",
  "Choose 250 m to retain more training data; these diagnostics do not establish an accuracy optimum or decorrelation range."
)
diagnostic_crs <- paste(
  "+proj=tmerc +lat_0=0 +lon_0=-1 +k=0.9996",
  "+x_0=500000 +y_0=0 +datum=WGS84 +units=m +no_defs"
)
stopifnot(all(cv_block_sizes_m > 0), all(cv_fold_counts >= 2),
          all(cv_separation_distances_m >= 0), cv_search_iterations >= 1)
review <- readRDS(file.path(project_dir, "data", "interim", "Reference_Data_Review.rds"))
if (is.null(review$final_split_path)) stop("Choose and save the final test split in 02A first.")
split_path <- review$final_split_path
split <- readRDS(split_path)
split_tag <- tools::file_path_sans_ext(sub(
  "^Development_Test_Split_All_Classes_", "", basename(split_path)
))
diagnostics_path <- file.path(project_dir, "data", "interim", paste0(
  "Development_Buffer_Diagnostics_", split_tag, ".rds"
))
if (!file.exists(diagnostics_path)) stop("Run 02B and 02C before development CV diagnostics.")
buffers <- readRDS(diagnostics_path)
if (is.null(buffers$selection)) stop("Run updated 02C to record the buffer selection first.")
cv_buffer_distances_m <- buffers$selection$buffer_m
cv_coverage_thresholds_pct <- buffers$selection$coverage_threshold_pct
stopifnot(identical(buffers$split_md5, tools::md5sum(split_path)),
          all(cv_buffer_distances_m %in% buffers$buffer_distances_m),
          all(cv_coverage_thresholds_pct %in% buffers$coverage_thresholds_pct))
field_path <- file.path(project_dir, "data", "raw", "CropLabels_QC",
                        "CropLabels_QC_Extraction_Source.geojson")
stopifnot(identical(unname(tools::md5sum(field_path)),
                    unname(split$input_md5[1L])))
fields <- st_read(field_path, quiet = TRUE)
development <- as.data.table(split$field_assignments)[partition == "development"]
stopifnot(nrow(development) > 0, !anyDuplicated(development$sample_id))
# The holdout allocation block is historical evidence, not the CV block.
# Rename it before joining candidate CV blocks so neither column is ambiguous.
if ("block_id" %in% names(development)) {
  setnames(development, "block_id", "holdout_block_id")
}
all_classes <- sort(unique(development$Classname))

# Allocate folds using only fields surviving the agreed buffer/coverage rule.
# Keep inherited location-group IDs: never split a prior overlap group.
# Full original footprints (including non-surviving members of active groups)
# remain the conservative geometry for block markers and distance checks.
full_development <- copy(development)
retained_ids <- buffers$field_retention[
  buffer_m==cv_buffer_distances_m &
    coverage_threshold_pct==cv_coverage_thresholds_pct & eligible_pixels>0, sample_id]
development <- development[sample_id %in% retained_ids]
if (!setequal(all_classes,unique(development$Classname)))
  stop("Selected buffer removes an entire development class; review 02C.")
geometry_fields <- full_development[location_group %in% development$location_group]
development_geometry <- fields[match(geometry_fields$sample_id, fields$sample_id), ]
development_geometry <- st_transform(development_geometry, diagnostic_crs)
development_geometry$location_group <- geometry_fields$location_group
group_geometries <- aggregate(
  development_geometry["geometry"],
  by = list(location_group = development_geometry$location_group), FUN = st_union
)
marker_xy <- st_coordinates(st_point_on_surface(st_geometry(group_geometries)))
marker_groups <- group_geometries$location_group

# Buffer chosen first; balance geographic allocations using surviving fields.
# Class balancing uses ALL classes in a block, not Classname[1].
fold_allocations <- list()
fold_search_evidence <- list()
block_support <- list()
class_available <- as.numeric(table(factor(development$Classname, levels = all_classes)))
for (block_size in cv_block_sizes_m) {
  lookup <- data.table(
    location_group = marker_groups,
    block_id = paste(floor(marker_xy[,1]/block_size),
                     floor(marker_xy[,2]/block_size), sep = "_")
  )
  membership <- merge(development, lookup, by = "location_group")
  blocks <- sort(unique(membership$block_id))
  block_class <- as.matrix(table(
    factor(membership$block_id, levels = blocks),
    factor(membership$Classname, levels = all_classes)
  ))
  block_support[[as.character(block_size)]] <- membership[
    , .(block_size_m = block_size, fields = .N,
        location_groups = uniqueN(location_group),
        occupied_blocks = uniqueN(block_id)), by = Classname
  ]

  for (k in cv_fold_counts) {
    allocation_id <- sprintf("block_%gm_folds_%g", block_size, k)
    if (length(blocks) < k) next
    set.seed(random_seed)
    best_missing <- Inf
    best_imbalance <- Inf
    search <- vector("list", cv_search_iterations)
    best_folds <- NULL
    for (iteration in seq_len(cv_search_iterations)) {
      # Equal numbers of blocks as a starting allocation; reference class
      # composition selects among reproducible random draws.
      block_folds <- sample(rep(seq_len(k), length.out = length(blocks)))
      fold_class <- matrix(0, nrow = k, ncol = length(all_classes))
      for (fold in seq_len(k)) {
        fold_class[fold, ] <- colSums(block_class[block_folds == fold, , drop = FALSE])
      }
      missing <- sum(fold_class == 0) +
        sum(sweep(fold_class, 2, class_available, FUN = "-") == 0)
      class_fractions <- sweep(fold_class, 2, class_available, FUN = "/")
      imbalance <- mean(abs(class_fractions - 1/k)) +
        mean(abs(rowSums(fold_class)/nrow(development) - 1/k))
      search[[iteration]] <- data.table(
        allocation_id = allocation_id, iteration = iteration,
        missing_class_partitions = missing, composition_imbalance = imbalance
      )
      if (missing < best_missing || (missing == best_missing && imbalance < best_imbalance)) {
        best_missing <- missing
        best_imbalance <- imbalance
        best_folds <- block_folds
        best_iteration <- iteration
      }
    }
    block_fold_lookup <- data.table(block_id = blocks, fold = best_folds)
    assignment <- merge(membership, block_fold_lookup, by = "block_id")
    # A location group and its block must each belong to one fold.
    stopifnot(!anyDuplicated(unique(assignment[,.(location_group,fold)])$location_group),
              !anyDuplicated(unique(assignment[,.(block_id,fold)])$block_id))
    fold_allocations[[allocation_id]] <- list(
      block_size_m = block_size, folds = k, assignment = assignment,
      chosen_iteration = best_iteration
    )
    fold_search_evidence[[allocation_id]] <- rbindlist(search)
    message("Prepared development fold allocation: ", allocation_id)
  }
}

# Calculate neighbour distances once from FULL pre-buffer development footprints.
# Using full groups is conservative if a buffered rule retains only part of a group.
max_gap <- max(cv_separation_distances_m)
message("Finding full-development-group neighbours...")
near <- st_intersects(
  st_buffer(st_geometry(group_geometries), dist = max_gap * 1.01 + 1),
  st_geometry(group_geometries)
)
pairs <- rbindlist(lapply(seq_along(near), function(i) {
  j <- near[[i]]; j <- j[j > i]
  data.table(first = rep.int(i, length(j)), second = j)
}))
if (nrow(pairs)) {
  # Chunk vector distances to limit temporary geometry duplication.
  pairs[, distance_m := NA_real_]
  for (offset in seq.int(1L, nrow(pairs), by = 10000L)) {
    rows <- seq.int(offset, min(offset + 9999L, nrow(pairs)))
    distances <- as.numeric(st_distance(
      st_geometry(group_geometries)[pairs$first[rows]],
      st_geometry(group_geometries)[pairs$second[rows]], by_element = TRUE
    ))
    set(pairs, i = rows, j = "distance_m", value = distances)
  }
  pairs <- pairs[distance_m <= max_gap]
} else pairs[, distance_m := numeric()]
pairs[, c("group_1","group_2") := list(marker_groups[first], marker_groups[second])]

# Count all classes, including zeros, in each training/validation/embargo set.
count_support <- function(rows, role) {
  counts <- rows[, .(
    fields = .N, pixels = sum(eligible_pixels),
    location_groups = uniqueN(location_group),
    occupied_blocks = uniqueN(block_id)
  ), by = Classname]
  counts <- merge(data.table(Classname = all_classes), counts, by = "Classname", all.x = TRUE)
  for (column in c("fields","pixels","location_groups","occupied_blocks")) {
    set(counts, which(is.na(counts[[column]])), column, 0L)
  }
  counts[, role := role]
  counts
}

cv_designs <- list()
run_summary_tables <- list()
class_support_tables <- list()
year_class_support_tables <- list()
table_number <- 0L
for (allocation_id in names(fold_allocations)) {
  allocation <- fold_allocations[[allocation_id]]
  for (buffer in cv_buffer_distances_m) {
    for (threshold in cv_coverage_thresholds_pct) {
      retention <- buffers$field_retention[
        buffer_m == buffer & coverage_threshold_pct == threshold,
        .(sample_id, eligible_pixels)
      ]
      # Never sample/balance validation, and never introduce test/embargo fields.
      candidate <- merge(allocation$assignment, retention, by = "sample_id")
      candidate <- candidate[eligible_pixels > 0]
      stopifnot(all(candidate$sample_id %in% development$sample_id))
      for (gap in cv_separation_distances_m) {
        design_id <- sprintf("%s_buffer_%gm_coverage_%gpct_gap_%gm",
                             allocation_id, buffer, threshold, gap)
        runs <- list()
        for (validation_fold_id in seq_len(allocation$folds)) {
          validation <- candidate[fold == validation_fold_id]
          training_candidates <- candidate[fold != validation_fold_id]
          validation_groups <- unique(validation$location_group)
          a <- pairs$group_1 %in% validation_groups
          b <- pairs$group_2 %in% validation_groups
          crossing <- pairs[xor(a,b)]
          crossing[, training_group := ifelse(
            group_1 %in% validation_groups, group_2, group_1
          )]
          excluded_groups <- unique(crossing[distance_m <= gap, training_group])
          training <- training_candidates[!location_group %in% excluded_groups]
          embargo <- training_candidates[location_group %in% excluded_groups]
          stopifnot(
            !any(training$sample_id %in% validation$sample_id),
            !any(training$location_group %in% validation$location_group),
            nrow(training) + nrow(embargo) == nrow(training_candidates),
            !any(crossing[training_group %in% training$location_group, distance_m <= gap])
          )
          support <- rbindlist(list(
            count_support(training, "training"),
            count_support(validation, "validation"),
            count_support(embargo, "embargo")
          ))
          support[, design_id := design_id]
          support[, validation_fold := validation_fold_id]
          tr <- support[role == "training"]
          va <- support[role == "validation"]
          summary <- data.table(
            design_id = design_id, validation_fold = validation_fold_id,
            buffer_m = buffer, coverage_threshold_pct = threshold,
            block_size_m = allocation$block_size_m, folds = allocation$folds,
            separation_m = gap,
            candidate_training_fields = nrow(training_candidates),
            training_fields = nrow(training), validation_fields = nrow(validation),
            embargo_fields = nrow(embargo),
            candidate_training_pixels = sum(training_candidates$eligible_pixels),
            training_pixels = sum(training$eligible_pixels),
            validation_pixels = sum(validation$eligible_pixels),
            embargo_pixels = sum(embargo$eligible_pixels),
            missing_training_classes = sum(tr$fields == 0),
            missing_validation_classes = sum(va$fields == 0),
            minimum_training_fields_per_class = min(tr$fields),
            minimum_validation_fields_per_class = min(va$fields),
            minimum_training_groups_per_class = min(tr$location_groups),
            minimum_validation_groups_per_class = min(va$location_groups),
            minimum_training_blocks_per_class = min(tr$occupied_blocks),
            minimum_validation_blocks_per_class = min(va$occupied_blocks),
            minimum_training_pixels_per_class = min(tr$pixels),
            minimum_validation_pixels_per_class = min(va$pixels)
          )
          table_number <- table_number + 1L
          run_summary_tables[[table_number]] <- summary
          class_support_tables[[table_number]] <- support
          year_counts <- rbindlist(list(
            training[, .(fields=.N,pixels=sum(eligible_pixels)),by=.(Year,Classname)][,role:="training"],
            validation[, .(fields=.N,pixels=sum(eligible_pixels)),by=.(Year,Classname)][,role:="validation"],
            embargo[, .(fields=.N,pixels=sum(eligible_pixels)),by=.(Year,Classname)][,role:="embargo"]
          ))
          # Complete observed DEVELOPMENT year/class combinations, not impossible labels.
          year_grid <- unique(development[,.(Year,Classname)])[
            , .(role=c("training","validation","embargo")), by=.(Year,Classname)
          ]
          year_counts <- merge(year_grid,year_counts,by=c("Year","Classname","role"),all.x=TRUE)
          for (column in c("fields","pixels")) {
            set(year_counts,which(is.na(year_counts[[column]])),column,0L)
          }
          year_counts[, design_id := design_id]
          year_counts[, validation_fold := validation_fold_id]
          year_class_support_tables[[table_number]] <- year_counts
          runs[[as.character(validation_fold_id)]] <- list(
            validation_fold = validation_fold_id,
            training_sample_ids = training$sample_id,
            validation_sample_ids = validation$sample_id,
            embargo_sample_ids = embargo$sample_id,
            training_spatial_groups = unique(training$location_group),
            validation_spatial_groups = validation_groups
          )
        }
        validation_ids <- unlist(lapply(runs, function(x) x$validation_sample_ids),
                                 use.names = FALSE)
        stopifnot(!anyDuplicated(validation_ids),
                  setequal(validation_ids, candidate$sample_id))
        cv_designs[[design_id]] <- list(
          settings = list(
            buffer_distance_m = buffer, minimum_coverage_pct = threshold,
            spatial_block_size_m = allocation$block_size_m,
            n_spatial_folds = allocation$folds,
            train_validation_separation_m = gap, random_seed = random_seed,
            spatial_crs = diagnostic_crs, allocation_id = allocation_id
          ),
          field_fold_assignments = candidate[
            ,.(sample_id,Year,Classname,spatial_group=location_group,fold)
          ],
          cv_runs = runs
        )
      }
    }
  }
  message("Evaluated buffer/gap options for: ",allocation_id)
}
cv_run_summary <- rbindlist(run_summary_tables)
cv_class_support <- rbindlist(class_support_tables)
cv_year_class_support <- rbindlist(year_class_support_tables)
cv_design_comparison <- cv_run_summary[
  , .(
    buffer_m=first(buffer_m),coverage_threshold_pct=first(coverage_threshold_pct),
    block_size_m=first(block_size_m),folds=first(folds),separation_m=first(separation_m),
    missing_training_class_folds=sum(missing_training_classes),
    missing_validation_class_folds=sum(missing_validation_classes),
    minimum_training_fields_per_class=min(minimum_training_fields_per_class),
    minimum_validation_fields_per_class=min(minimum_validation_fields_per_class),
    minimum_training_groups_per_class=min(minimum_training_groups_per_class),
    minimum_validation_groups_per_class=min(minimum_validation_groups_per_class),
    minimum_training_blocks_per_class=min(minimum_training_blocks_per_class),
    minimum_validation_blocks_per_class=min(minimum_validation_blocks_per_class),
    minimum_training_pixels_per_class=min(minimum_training_pixels_per_class),
    minimum_validation_pixels_per_class=min(minimum_validation_pixels_per_class),
    average_training_field_loss_pct=100*sum(embargo_fields)/sum(candidate_training_fields),
    average_training_pixel_loss_pct=100*sum(embargo_pixels)/sum(candidate_training_pixels),
    smallest_validation_fields=min(validation_fields),
    largest_validation_fields=max(validation_fields)
  ),by=design_id
]
setorder(cv_design_comparison,buffer_m,block_size_m,folds,separation_m)
evidence <- list(
  split_id=split$design_id,split_version=split$split_version,
  split_path=split_path,split_md5=tools::md5sum(split_path),
  buffer_diagnostics_path=diagnostics_path,
  buffer_diagnostics_md5=tools::md5sum(diagnostics_path),
  settings=list(block_sizes_m=cv_block_sizes_m,fold_counts=cv_fold_counts,
                separation_distances_m=cv_separation_distances_m,
                buffer_distances_m=cv_buffer_distances_m,
                coverage_thresholds_pct=cv_coverage_thresholds_pct,
                random_seed=random_seed,search_iterations=cv_search_iterations,
                allocation_population="post_buffer_eligible_fields",
                footprint_rule="full_original_footprints_of_active_inherited_groups"),
  eligibility_summary=data.table(before_buffer_fields=nrow(full_development),
    retained_fields=nrow(development),lost_fields=nrow(full_development)-nrow(development)),
  block_class_support=rbindlist(block_support),
  allocation_search=rbindlist(fold_search_evidence),
  allocations=fold_allocations,designs=cv_designs,
  comparison=cv_design_comparison,per_run=cv_run_summary,
  class_fold_support=cv_class_support,year_class_fold_support=cv_year_class_support,
  selection=list(design_id=selected_cv_design_id,
                 sensitivity_design_id=sensitivity_cv_design_id,
                 decision_basis=cv_decision_basis),
  status=if (is.null(selected_cv_design_id)) "diagnostic_only_no_final_cv_or_buffer_selected" else
    "reviewed_working_cv_selected_no_models_trained",
  provenance=list(script_md5=tools::md5sum(file.path(
    project_dir,"scripts","03_Design_Development_CV_Folds.R"
  )),session_info=capture.output(sessionInfo()))
)
evidence_path <- file.path(project_dir,"data","interim",paste0(
  "Development_CV_Design_Evidence_",split_tag,".rds"
))
if (file.exists(evidence_path)) {
  backup <- file.path(project_dir,"archive","design_evidence",
                      format(Sys.time(),"%Y%m%d_%H%M%S"))
  dir.create(backup,recursive=TRUE,showWarnings=FALSE)
  stopifnot(file.copy(evidence_path,file.path(backup,basename(evidence_path))))
  previous_report <- file.path(project_dir,"output","development_cv",split_tag,
                              "Development_CV_Design_Evidence.md")
  if(file.exists(previous_report))
    stopifnot(file.copy(previous_report,file.path(backup,basename(previous_report))))
}
saveRDS(evidence,evidence_path)

if (!is.null(selected_cv_design_id)) {
  if (!selected_cv_design_id %in% names(cv_designs)) stop("Unknown selected_cv_design_id.")
  chosen <- cv_designs[[selected_cv_design_id]]
  summary <- cv_design_comparison[design_id==selected_cv_design_id]
  if (summary$missing_training_class_folds>0 || summary$missing_validation_class_folds>0) {
    stop("Selected CV design loses classes in training or validation. Review the evidence.")
  }
  chosen$split_id <- split$design_id
  chosen$split_md5 <- tools::md5sum(split_path)
  chosen$buffer_diagnostics_path <- diagnostics_path
  chosen$coverage_path <- buffers$coverage_path
  chosen$design_id <- selected_cv_design_id
  chosen$decision_basis <- cv_decision_basis
  chosen$sensitivity_design_id <- sensitivity_cv_design_id
  chosen$class_fold_support <- cv_class_support[design_id==selected_cv_design_id]
  chosen$per_run_summary <- cv_run_summary[design_id==selected_cv_design_id]
  chosen$buffer_diagnostics_md5 <- tools::md5sum(diagnostics_path)
  chosen$coverage_md5 <- tools::md5sum(buffers$coverage_path)
  chosen$status <- "reviewed_working_cv_selected_no_models_trained"
  output_path <- file.path(project_dir,"data","interim",paste0(
    "Development_CV_",split_tag,"_",selected_cv_design_id,".rds"
  ))
  saveRDS(chosen,output_path)
  message("Saved reviewed development CV: ",output_path)
}

report_dir <- file.path(project_dir,"output","development_cv",split_tag)
dir.create(report_dir,recursive=TRUE,showWarnings=FALSE)
table_text <- function(x) {
  fence<-strrep(intToUtf8(96L),3L)
  c(paste0(fence,"text"),capture.output(print(x,nrows=Inf)),fence)
}
writeLines(c(
  "# Development training-validation design evidence","",
  paste("Final test split:",split$design_id,split$split_version),
  paste("Selected working CV:",if (is.null(selected_cv_design_id)) "none" else selected_cv_design_id),
  paste("Sensitivity option:",sensitivity_cv_design_id),
  cv_decision_basis,
  "Final test and its gap-excluded fields never enter these CV designs.",
  "References: Roberts et al. 2017 https://doi.org/10.1111/ecog.02881",
  "Valavi et al. 2019 https://doi.org/10.1111/2041-210X.13107",
  "References justify structured assessment, not these exact distances or fold counts.","",
  "## Method",
  "Reuse positive-overlap location groups from 02A; do not regroup boundary-touching fields.",
  "Allocate groups to geographic blocks by group markers; keep entire blocks in a fold.",
  "Choose among seeded random block allocations using all-class reference counts, not model accuracy.",
  "02C selects the buffer first. Allocate folds using surviving development fields only.",
  "Inherited overlap-group IDs are preserved; full original active-group footprints determine markers and gaps.",
  "Keep assignments fixed across gap comparisons for each block-size/fold-count combination.",
  "Exclude whole training groups within the candidate gap of the full validation group footprints.",
  "Full pre-buffer footprints make this rule conservative when buffering removes part of a group.",
  "CV gaps are distinct from the final development/test gap.",
  "The gap rule is distance <= gap: even the 0 m option excludes touching training groups across validation boundaries.",
  "No tested gap is a demonstrated decorrelation range; losses/representation alone cannot establish independence.",
  "Class-aware sampling is not a probability sample for regional map-area accuracy.",
  "All counts precede complete-embedding screening and training-pixel budgets.",
  "Future inner model tuning must also respect spatial/group separation and fit preprocessing inside training.","",
  "## Buffer eligibility before allocation",table_text(evidence$eligibility_summary),
  "## Block support",table_text(evidence$block_class_support),
  "","## Candidate designs",table_text(cv_design_comparison),
  "","## Round-specific counts and losses",table_text(cv_run_summary),
  "","## Reuse",
  paste("Full class/year/fold support and assignments:",evidence_path),
  "No final buffer or CV setting is selected unless selected_cv_design_id is explicitly set."
),file.path(report_dir,"Development_CV_Design_Evidence.md"))
print(cv_design_comparison,nrows=Inf)
message("Saved CV evidence: ",evidence_path)
message("No models trained. Working CV selection and sensitivity option are recorded in the evidence.")
