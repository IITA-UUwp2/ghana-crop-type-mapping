# 02A_Spatial_Design_And_Test_Split.R
# Audit reference labels and compare geographic development/test designs.
# No models or accuracy scores are used to choose candidate splits.
#
# JUSTIFICATION:
# Positive-area overlaps link shared ground irrespective of class/year.
# Labels stay separate. Boundary touching alone does not link groups.
# Geographic blocks organise allocation; full-polygon separation is checked
# separately. Neither a block nor a location group proves independence.
# References support structured validation, NOT a universal 20% holdout:
# Roberts et al. (2017): https://doi.org/10.1111/ecog.02881
# Valavi et al. (2019): https://doi.org/10.1111/2041-210X.13107
# Olofsson et al. (2014): https://doi.org/10.1016/j.rse.2014.02.015
# The labelled fields are not a probability sample of the whole map area.

library(sf)
library(data.table)

project_dir <- getwd()

# Exploratory candidates; final choices require reviewing their consequences.
holdout_block_sizes_m <- c(1000, 2000, 5000, 10000)
holdout_test_fractions <- c(0.10, 0.20, 0.30)
holdout_separation_distances_m <- c(0, 250, 500, 1000)
holdout_search_iterations <- 100L
holdout_random_seed <- 123L

# Reviewed working choice. Changing these numbers changes the selected design;
# include the chosen values in the candidate grids above when exploring anew.
selected_holdout_block_size_m <- 5000
selected_holdout_test_fraction <- 0.30
selected_holdout_separation_m <- 250
holdout_split_version <- "v1"
selected_holdout_design_id <- sprintf(
  "block_%gm_test_%gpct_gap_%gm",
  selected_holdout_block_size_m,
  100 * selected_holdout_test_fraction,
  selected_holdout_separation_m
)
freeze_test_split <- TRUE

field_path <- file.path(
  project_dir, "data", "raw", "CropLabels_QC",
  "CropLabels_QC_Extraction_Source.geojson"
)

registry_path <- file.path(
  project_dir, "data", "interim",
  "Matched_Pixel_Registry_All_Classes.csv"
)

# Check inputs and diagnostic settings.
stopifnot(
  all(holdout_block_sizes_m > 0),
  all(holdout_test_fractions > 0 & holdout_test_fractions < 1),
  all(holdout_separation_distances_m >= 0),
  holdout_search_iterations >= 1,
  file.exists(field_path),
  file.exists(registry_path)
)

# Load reference geometry and registry identifiers.
fields <- st_read(field_path, quiet = TRUE)

registry <- fread(
  registry_path,
  select = c("sample_id", "Year", "Classname", "observation_id", "pixel_id")
)

# Stop on missing, repeated, unmatched, or contradictory source identifiers.
stopifnot(
  !anyNA(fields$sample_id), !anyDuplicated(fields$sample_id),
  !anyNA(registry$sample_id), !anyNA(registry$pixel_id),
  !anyNA(registry$Year), !anyNA(registry$Classname),
  all(nzchar(trimws(registry$Classname))),
  !anyNA(registry$observation_id), !anyDuplicated(registry$observation_id),
  all(registry$sample_id %in% fields$sample_id)
)
reference_positions <- match(registry$sample_id, fields$sample_id)
stopifnot(
  all(registry$Year == fields$Year[reference_positions]),
  all(registry$Classname == fields$Classname[reference_positions])
)

# Identify reference fields represented in the extracts.
fields$has_extracted_pixels <-
  fields$sample_id %in% registry$sample_id

# Describe geometry without repairing or removing records.
geometry_status <- data.table(
  sample_id = fields$sample_id,
  Year = fields$Year,
  Classname = fields$Classname,
  geometry_type = as.character(st_geometry_type(fields)),
  empty = st_is_empty(fields),
  valid = st_is_valid(fields),
  has_extracted_pixels = fields$has_extracted_pixels
)

geometry_summary <- geometry_status[
  , .(field_records = .N),
  by = .(
    geometry_type, empty, valid, has_extracted_pixels
  )
]

print(geometry_summary)


# Select fields represented in the existing extracts.
represented_fields <- fields[fields$has_extracted_pixels, ]
stopifnot(
  all(!st_is_empty(represented_fields)),
  all(st_is_valid(represented_fields)),
  all(as.character(st_geometry_type(represented_fields)) %in%
        c("POLYGON", "MULTIPOLYGON"))
)

# Use one metre-based coordinate system for spatial diagnostics.
diagnostic_crs <- paste(
  "+proj=tmerc +lat_0=0 +lon_0=-1 +k=0.9996",
  "+x_0=500000 +y_0=0 +datum=WGS84 +units=m +no_defs"
)

represented_fields <- st_transform(
  represented_fields,
  crs = diagnostic_crs
)

# Find intersecting pairs, including fields that only touch.
neighbours <- st_intersects(represented_fields)

# Store each pair once; omit self-comparisons.
pair_indices <- rbindlist(
  lapply(seq_along(neighbours), function(i) {
    j <- neighbours[[i]]
    j <- j[j > i]

    data.table(
      field_1 = rep.int(i, length(j)),
      field_2 = j
    )
  })
)

# Calculate the shared area for each pair.
relationships <- rbindlist(
  lapply(seq_len(nrow(pair_indices)), function(k) {

    i <- pair_indices$field_1[k]
    j <- pair_indices$field_2[k]

    shared_geometry <- st_intersection(
      st_geometry(represented_fields[i, ]),
      st_geometry(represented_fields[j, ])
    )

    shared_area <- sum(as.numeric(st_area(shared_geometry)))

    data.table(
      sample_id_1 = represented_fields$sample_id[i],
      sample_id_2 = represented_fields$sample_id[j],
      year_1 = represented_fields$Year[i],
      year_2 = represented_fields$Year[j],
      class_1 = represented_fields$Classname[i],
      class_2 = represented_fields$Classname[j],
      overlap_area_m2 = shared_area,
      relationship = if (shared_area > 0) {
        "Positive-area overlap"
      } else {
        "Boundary touching only"
      }
    )
  })
)

relationships[
  , `:=`(
    same_year = year_1 == year_2,
    same_class = class_1 == class_2
  )
]

relationship_summary <- relationships[
  , .(pairs = .N),
  by = .(relationship, same_year, same_class)
]

print(relationship_summary)   #### check overlap summary 

# Calculate each represented field's area.
field_areas <- data.table(
  sample_id = represented_fields$sample_id,
  area_m2 = as.numeric(st_area(represented_fields))
)

# Add both field areas to every relationship.
relationships[
  , area_1_m2 := field_areas$area_m2[
    match(sample_id_1, field_areas$sample_id)
  ]
]

relationships[
  , area_2_m2 := field_areas$area_m2[
    match(sample_id_2, field_areas$sample_id)
  ]
]

relationships[
  , `:=`(
    overlap_pct_1 = 100 * overlap_area_m2 / area_1_m2,
    overlap_pct_2 = 100 * overlap_area_m2 / area_2_m2
  )
]

# Refresh the potential-conflict table.
potential_conflicts <- relationships[
  relationship == "Positive-area overlap" &
    same_year &
    !same_class
][order(-overlap_area_m2)]


options(scipen = 999)
print(
  potential_conflicts[
    , .(
      sample_id_1, sample_id_2,
      class_1, class_2,
      overlap_area_m2,
      overlap_pct_1, overlap_pct_2
    )
  ],
  nrows = Inf
)


# Count shared extracted pixel IDs for each conflicting field pair.
conflict_pixel_checks <- rbindlist(
  lapply(seq_len(nrow(potential_conflicts)), function(i) {

    pair <- potential_conflicts[i]

    pixels_1 <- registry[
      sample_id == pair$sample_id_1 &
        Year == pair$year_1,
      unique(pixel_id)
    ]

    pixels_2 <- registry[
      sample_id == pair$sample_id_2 &
        Year == pair$year_2,
      unique(pixel_id)
    ]

    data.table(
      sample_id_1 = pair$sample_id_1,
      sample_id_2 = pair$sample_id_2,
      class_1 = pair$class_1,
      class_2 = pair$class_2,
      extracted_pixels_1 = length(pixels_1),
      extracted_pixels_2 = length(pixels_2),
      shared_pixel_ids = length(intersect(pixels_1, pixels_2))
    )
  })
)

print(conflict_pixel_checks, nrows = Inf)


# Find conflicting keys first. Only those few keys need detailed label lists;
# building strings separately for every one of 500,000+ pixels is unnecessary.
pixel_label_counts <- unique(registry[, .(Year, pixel_id, Classname)])[
  , .(number_of_classes = .N), by = .(Year, pixel_id)
]
conflict_keys <- pixel_label_counts[
  number_of_classes > 1, .(Year, pixel_id)
]
conflicting_pixels <- registry[
  conflict_keys, on = .(Year, pixel_id), nomatch = 0L
][
  , .(
    number_of_classes = uniqueN(Classname),
    number_of_fields = uniqueN(sample_id),
    assigned_classes = paste(sort(unique(Classname)), collapse = " | ")
  ), by = .(Year, pixel_id)
]

# Flag every assignment of those year-pixel combinations.
registry_review <- merge(
  registry,
  conflicting_pixels[
    , .(Year, pixel_id, label_conflict = TRUE)
  ],
  by = c("Year", "pixel_id"),
  all.x = TRUE,
  sort = FALSE
)

# Other assignments have no detected same-year class conflict.
registry_review[
  is.na(label_conflict),
  label_conflict := FALSE
]

stopifnot(
  nrow(registry_review) == nrow(registry),
  !anyDuplicated(registry_review$observation_id)
)

# Count usable and conflicting assignments per field.
field_conflict_summary <- registry_review[
  , .(
    extracted_pixel_records = .N,
    conflicting_pixel_records = sum(label_conflict),
    unconflicted_pixel_records = sum(!label_conflict)
  ),
  by = .(Year, Classname, sample_id)
]

cat("Distinct conflicting year-pixel combinations:",
    nrow(conflicting_pixels), "\n")

print(
  field_conflict_summary[conflicting_pixel_records > 0],
  nrows = Inf
)


# Assemble conflict information for downstream selection and evaluation.
conflict_review <- list(
  rule = "Exclude every assignment of a same-year pixel with different class labels",
  conflicting_pixels = conflicting_pixels,
  excluded_assignments = registry_review[
    label_conflict == TRUE
  ],
  field_summary = field_conflict_summary
)

# Inspect same-year overlaps carrying the same class label.
same_class_overlaps <- copy(
  relationships[
    relationship == "Positive-area overlap" &
      same_year &
      same_class
  ]
)

# Rank pairs by how extensively both polygons overlap.
same_class_overlaps[
  , smaller_overlap_pct := pmin(overlap_pct_1, overlap_pct_2)
]

setorder(same_class_overlaps, -smaller_overlap_pct)

print(
  head(
    same_class_overlaps[
      , .(
        sample_id_1, sample_id_2,
        Year = year_1,
        Classname = class_1,
        overlap_pct_1,
        overlap_pct_2
      )
    ],
    15
  )
)


# Check whether each same-year, same-class pair has equal geometry.
same_class_overlaps[
  , geometry_equal := vapply(
    seq_len(.N),
    function(i) {

      first <- match(
        sample_id_1[i],
        represented_fields$sample_id
      )

      second <- match(
        sample_id_2[i],
        represented_fields$sample_id
      )

      st_equals(
        st_geometry(represented_fields[first, ]),
        st_geometry(represented_fields[second, ]),
        sparse = FALSE
      )[1, 1]
    },
    logical(1)
  )
]

print(
  same_class_overlaps[
    , .(pairs = .N),
    by = geometry_equal
  ]
)

# Collect IDs involved in confirmed equal-geometry pairs.
equal_pairs <- same_class_overlaps[geometry_equal == TRUE]

duplicate_ids <- sort(unique(c(
  equal_pairs$sample_id_1,
  equal_pairs$sample_id_2
)))

# Initially give each record its own group.
group_labels <- seq_along(duplicate_ids)

# Connect records linked by equal-geometry pairs.
repeat {
  previous_labels <- group_labels

  for (i in seq_len(nrow(equal_pairs))) {

    first <- match(equal_pairs$sample_id_1[i], duplicate_ids)
    second <- match(equal_pairs$sample_id_2[i], duplicate_ids)

    labels_to_join <- group_labels[c(first, second)]

    group_labels[group_labels %in% labels_to_join] <-
      min(labels_to_join)
  }

  if (identical(previous_labels, group_labels)) break
}

duplicate_members <- data.table(
  sample_id = duplicate_ids,
  duplicate_group = group_labels
)

# Attach the reference year and class.
field_attributes <- as.data.table(
  st_drop_geometry(represented_fields)
)[, .(sample_id, Year, Classname)]

duplicate_members <- merge(
  duplicate_members,
  field_attributes,
  by = "sample_id"
)

duplicate_groups <- duplicate_members[
  , .(
    record_count = .N,
    field_ids = paste(sort(sample_id), collapse = ", ")
  ),
  by = .(duplicate_group, Year, Classname)
]

print(duplicate_groups, nrows = Inf)

cat(
  "Additional duplicate records:",
  sum(duplicate_groups$record_count - 1L),
  "\n"
)


# Compare pixel inventories within each duplicate group.
duplicate_inventory_checks <- duplicate_members[
  , {
    member_ids <- sample_id

    pixel_sets <- lapply(member_ids, function(id) {
      unique(registry[sample_id == id, pixel_id])
    })

    .(
      record_count = .N,
      same_pixel_inventory = all(vapply(
        pixel_sets,
        function(ids) setequal(ids, pixel_sets[[1]]),
        logical(1)
      ))
    )
  },
  by = .(duplicate_group, Year, Classname)
]

print(duplicate_inventory_checks, nrows = Inf)


# Stop if a duplicate group has different pixel inventories.
stopifnot(all(duplicate_inventory_checks$same_pixel_inventory))

# Extract the numeric part of each GH identifier.
duplicate_members[
  , id_number := as.integer(sub("^GH_", "", sample_id))
]

stopifnot(!anyNA(duplicate_members$id_number))

# Retain the lowest numeric ID within each duplicate group.
duplicate_members[
  , representative_id := sample_id[which.min(id_number)],
  by = duplicate_group
]

duplicate_members[
  , exclude_duplicate := sample_id != representative_id
]

# Display the extra copies to exclude.
print(
  duplicate_members[
    exclude_duplicate == TRUE,
    .(Year, Classname, sample_id, representative_id)
  ],
  nrows = Inf
)


reference_review <- list(
  label_conflicts = conflict_review,
  duplicate_fields = duplicate_members
)

# Combine both exclusion rules without modifying the raw registry.
duplicate_field_ids <- duplicate_members[
  exclude_duplicate == TRUE,
  sample_id
]

registry_review[
  , duplicate_field := sample_id %in% duplicate_field_ids
]

registry_review[
  , eligible_before_buffer := !label_conflict & !duplicate_field
]

field_eligibility <- registry_review[
  , .(
    duplicate_field = any(duplicate_field),
    extracted_pixel_records = .N,
    eligible_pixel_records = sum(eligible_before_buffer)
  ),
  by = .(sample_id, Year, Classname)
]

field_eligibility[
  , eligible_field := eligible_pixel_records > 0
]

# Every original assignment is retained, with explicit eligibility flags.
stopifnot(
  nrow(registry_review) == nrow(registry),
  !anyDuplicated(registry_review$observation_id),
  !anyNA(registry_review$eligible_before_buffer),
  sum(field_eligibility$extracted_pixel_records) == nrow(registry),
  sum(field_eligibility$eligible_pixel_records) ==
    sum(registry_review$eligible_before_buffer)
)

eligibility_summary <- field_eligibility[
  , .(
    field_records = .N,
    eligible_pixel_records = sum(eligible_pixel_records)
  ),
  by = .(duplicate_field, eligible_field)
]

print(eligibility_summary)

reference_review$pixel_eligibility <- registry_review[
  , .(
    observation_id, sample_id, Year, Classname,
    label_conflict, duplicate_field, eligible_before_buffer
  )
]

reference_review$field_eligibility <- field_eligibility

# Diagnose relationships remaining after reference exclusions.
eligible_field_ids <- field_eligibility[
  eligible_field == TRUE,
  sample_id
]

eligible_relationships <- relationships[
  sample_id_1 %in% eligible_field_ids &
    sample_id_2 %in% eligible_field_ids
]

# Different-year overlaps may reflect repeated sampling, crop rotation,
# land-cover change, or partially overlapping boundaries. They are not
# same-year label conflicts and are not excluded by this diagnostic.
cross_year_overlaps <- copy(eligible_relationships[
  relationship == "Positive-area overlap" & !same_year
])

cross_year_overlaps[
  , `:=`(
    earlier_year = pmin(year_1, year_2),
    later_year = pmax(year_1, year_2),
    smaller_overlap_pct = pmin(overlap_pct_1, overlap_pct_2)
  )
]

cross_year_summary <- cross_year_overlaps[
  , .(
    overlap_pairs = .N,
    distinct_field_records = uniqueN(c(sample_id_1, sample_id_2))
  ),
  by = .(earlier_year, later_year, same_class)
][order(earlier_year, later_year, same_class)]

cat("\nDifferent-year overlaps among eligible fields:\n")
print(cross_year_summary)

cat("\nFirst 15 pairs ranked by overlap percentage in both fields:\n")
print(head(
  cross_year_overlaps[order(-smaller_overlap_pct), .(
    sample_id_1, sample_id_2, year_1, year_2,
    class_1, class_2, overlap_pct_1, overlap_pct_2
  )],
  15
))

# Preserve relationships for the geographic grouping step.
reference_review$eligible_relationships <- eligible_relationships

# Candidate location groups: connect positive-area overlaps only.
# Class and year do not change this geographic constraint. These groups
# do not assign development/test membership and do not combine labels.
location_links <- eligible_relationships[
  relationship == "Positive-area overlap",
  .(sample_id_1, sample_id_2)
]

location_ids <- sort(eligible_field_ids)
location_labels <- seq_along(location_ids)
link_first <- match(location_links$sample_id_1, location_ids)
link_second <- match(location_links$sample_id_2, location_ids)

stopifnot(!anyNA(link_first), !anyNA(link_second))

repeat {
  previous_labels <- location_labels

  for (i in seq_len(nrow(location_links))) {
    joined_labels <- location_labels[c(link_first[i], link_second[i])]
    location_labels[location_labels %in% joined_labels] <- min(joined_labels)
  }

  if (identical(previous_labels, location_labels)) break
}

location_membership <- data.table(
  sample_id = location_ids,
  location_group = match(location_labels, sort(unique(location_labels)))
)

location_membership <- merge(
  location_membership,
  field_eligibility[eligible_field == TRUE, .(
    sample_id, Year, Classname, eligible_pixel_records
  )],
  by = "sample_id"
)

stopifnot(
  nrow(location_membership) == length(eligible_field_ids),
  !anyDuplicated(location_membership$sample_id)
)

# Pre-buffer class support for documenting the split design.
# Location groups connect overlapping polygons; they do not guarantee
# geographic separation. Geographic-block support is assessed separately.
class_location_support <- location_membership[
  , .(
    fields = .N,
    location_groups = uniqueN(location_group),
    candidate_pixels = sum(eligible_pixel_records)
  ),
  by = Classname
][order(location_groups, Classname)]

cat("\nClass support before buffering and geographic holdout selection:\n")
print(class_location_support)

reference_review$class_location_support <- class_location_support

location_group_summary <- location_membership[
  , .(
    field_records = .N,
    eligible_pixel_records = sum(eligible_pixel_records),
    number_of_classes = uniqueN(Classname),
    number_of_years = uniqueN(Year)
  ),
  by = location_group
]

location_design_summary <- data.table(
  eligible_fields = nrow(location_membership),
  candidate_location_groups = nrow(location_group_summary),
  single_field_groups = sum(location_group_summary$field_records == 1L),
  multi_field_groups = sum(location_group_summary$field_records > 1L),
  largest_group_fields = max(location_group_summary$field_records),
  groups_with_multiple_classes = sum(location_group_summary$number_of_classes > 1L),
  groups_with_multiple_years = sum(location_group_summary$number_of_years > 1L)
)

cat("\nCandidate geographic grouping summary (not a test split):\n")
print(location_design_summary)

reference_review$candidate_location_grouping <- list(
  rule = "Connected positive-area polygon overlaps; boundary touching alone does not link fields",
  membership = location_membership,
  group_summary = location_group_summary,
  status = "candidate_not_final_holdout"
)


# ---------------------------------------------------------------------
# Geographic support and diagnostic candidate allocations
# ---------------------------------------------------------------------
group_fields <- represented_fields[
  match(location_membership$sample_id, represented_fields$sample_id),
]
group_fields$location_group <- location_membership$location_group
group_geometries <- aggregate(
  group_fields["geometry"],
  by = list(location_group = group_fields$location_group), FUN = st_union
)
group_markers <- st_point_on_surface(st_geometry(group_geometries))
marker_xy <- st_coordinates(group_markers)
marker_groups <- group_geometries$location_group
all_classes <- sort(unique(location_membership$Classname))
all_years <- sort(unique(location_membership$Year))
available_year_classes <- location_membership[
  , .(available_fields = .N), by = .(Year, Classname)
]
class_available <- as.numeric(table(factor(
  location_membership$Classname, levels = all_classes
)))
year_available <- as.numeric(table(factor(
  location_membership$Year, levels = all_years
)))
block_memberships <- list()
block_support_tables <- list()
block_year_support_tables <- list()

for (block_size in holdout_block_sizes_m) {
  block_lookup <- data.table(
    location_group = marker_groups,
    block_id = paste(floor(marker_xy[, 1] / block_size),
                     floor(marker_xy[, 2] / block_size), sep = "_")
  )
  membership <- merge(location_membership, block_lookup, by = "location_group")
  block_memberships[[as.character(block_size)]] <- membership
  block_support_tables[[as.character(block_size)]] <- membership[
    , .(block_size_m = block_size, fields = .N,
        location_groups = uniqueN(location_group),
        occupied_blocks = uniqueN(block_id),
        candidate_pixels = sum(eligible_pixel_records)), by = Classname
  ]
  block_year_support_tables[[as.character(block_size)]] <- membership[
    , .(block_size_m = block_size, fields = .N,
        location_groups = uniqueN(location_group),
        occupied_blocks = uniqueN(block_id),
        candidate_pixels = sum(eligible_pixel_records)), by = .(Year, Classname)
  ]
}
block_class_support <- rbindlist(block_support_tables)
block_year_class_support <- rbindlist(block_year_support_tables)
cat("\nBlocks containing each class:\n")
print(dcast(block_class_support, Classname ~ block_size_m,
            value.var = "occupied_blocks"))

# Each size/fraction keeps the random allocation with fewer missing classes
# and observed year/class combinations, then smaller field-fraction deviations.
# Reference composition only: no accuracy, predictor values, or fitted models.
# This constrained search is NOT equal-probability regional assessment sampling.
holdout_candidates <- list()
search_records <- list()
search_record_number <- 0L

for (block_size in holdout_block_sizes_m) {
  membership <- block_memberships[[as.character(block_size)]]
  blocks <- sort(unique(membership$block_id))
  stopifnot(length(blocks) >= 2L)
  for (fraction in holdout_test_fractions) {
    candidate_id <- sprintf("block_%gm_test_%gpct", block_size, 100 * fraction)
    n_test_blocks <- max(1L, min(
      length(blocks) - 1L, round(fraction * length(blocks))
    ))
    set.seed(holdout_random_seed)
    best_missing <- Inf
    best_deviation <- Inf
    best <- NULL
    for (iteration in seq_len(holdout_search_iterations)) {
      test_blocks <- sample(blocks, n_test_blocks)
      is_test <- membership$block_id %in% test_blocks
      class_test <- as.numeric(table(factor(
        membership$Classname[is_test], levels = all_classes
      )))
      year_test <- as.numeric(table(factor(
        membership$Year[is_test], levels = all_years
      )))
      year_class_test <- membership[
        is_test, .(test_fields = .N), by = .(Year, Classname)
      ]
      year_class_counts <- merge(
        available_year_classes, year_class_test,
        by = c("Year", "Classname"), all.x = TRUE
      )
      year_class_counts[is.na(test_fields), test_fields := 0L]
      missing_classes <- sum(class_test == 0) + sum(class_test == class_available)
      missing_year_classes <- sum(year_class_counts$test_fields == 0) +
        sum(year_class_counts$test_fields == year_class_counts$available_fields)
      missing_count <- missing_classes + missing_year_classes
      deviation <- abs(mean(is_test) - fraction) +
        mean(abs(class_test / class_available - fraction)) +
        mean(abs(year_test / year_available - fraction))
      search_record_number <- search_record_number + 1L
      search_records[[search_record_number]] <- data.table(
        candidate_id = candidate_id, iteration = iteration,
        missing_class_partitions = missing_classes,
        missing_year_class_partitions = missing_year_classes,
        composition_deviation = deviation, test_fields = sum(is_test)
      )
      if (missing_count < best_missing ||
          (missing_count == best_missing && deviation < best_deviation)) {
        best_missing <- missing_count
        best_deviation <- deviation
        best <- list(
          candidate_id = candidate_id, block_size_m = block_size,
          target_fraction = fraction, chosen_iteration = iteration,
          composition_deviation = deviation, test_blocks = test_blocks
        )
      }
    }
    best$assignment <- copy(membership)
    best$assignment[, candidate_partition := ifelse(
      block_id %in% best$test_blocks, "test", "development"
    )]
    holdout_candidates[[candidate_id]] <- best
    message("Prepared candidate: ", candidate_id)
  }
}
holdout_search_evidence <- rbindlist(search_records)

# ---------------------------------------------------------------------
# Check distances between FULL group footprints, not allocation markers.
# A slightly expanded buffer query finds neighbours efficiently; actual
# distances then come from st_distance, not buffer-arc approximation.
# ---------------------------------------------------------------------
max_gap <- max(holdout_separation_distances_m)
message("Finding full-geometry neighbours for separation diagnostics...")
near_groups <- st_intersects(
  st_buffer(st_geometry(group_geometries), dist = max_gap * 1.01 + 1),
  st_geometry(group_geometries)
)
distance_pairs <- rbindlist(lapply(seq_along(near_groups), function(i) {
  j <- near_groups[[i]]
  j <- j[j > i]
  data.table(first = rep.int(i, length(j)), second = j)
}))
if (nrow(distance_pairs) > 0L) {
  distance_pairs[, distance_m := as.numeric(st_distance(
    st_geometry(group_geometries)[first],
    st_geometry(group_geometries)[second], by_element = TRUE
  ))]
  distance_pairs <- distance_pairs[distance_m <= max_gap]
} else {
  distance_pairs[, distance_m := numeric()]
}
distance_pairs[, c("group_1", "group_2") := list(
  marker_groups[first], marker_groups[second]
)]
message("Near-group pairs: ", nrow(distance_pairs))

class_support_for_partition <- function(assignment) {
  base <- CJ(Classname = all_classes,
             partition = c("development", "test", "embargo"))
  counts <- assignment[
    , .(fields = .N, location_groups = uniqueN(location_group),
        occupied_blocks = uniqueN(block_id), pixels = sum(eligible_pixel_records)),
    by = .(Classname, partition)
  ]
  result <- merge(base, counts, by = c("Classname", "partition"), all.x = TRUE)
  for (column in c("fields", "location_groups", "occupied_blocks", "pixels")) {
    set(result, which(is.na(result[[column]])), column, 0L)
  }
  result
}
holdout_designs <- list()
comparison_rows <- list()
comparison_number <- 0L

for (candidate in holdout_candidates) {
  assignment <- candidate$assignment
  test_groups <- unique(assignment[candidate_partition == "test", location_group])
  first_test <- distance_pairs$group_1 %in% test_groups
  second_test <- distance_pairs$group_2 %in% test_groups
  crossing <- distance_pairs[xor(first_test, second_test)]
  crossing[, development_group := ifelse(
    group_1 %in% test_groups, group_2, group_1
  )]
  for (gap in holdout_separation_distances_m) {
    design_id <- paste0(candidate$candidate_id, "_gap_", gap, "m")
    embargo_groups <- unique(crossing[distance_m <= gap, development_group])
    design_assignment <- copy(assignment)
    design_assignment[, partition := candidate_partition]
    design_assignment[
      partition == "development" & location_group %in% embargo_groups,
      partition := "embargo"
    ]
    # A gap-0 design excludes cross-split boundary contacts, not all neighbours.
    # Embargo groups are excluded from development, not moved to testing.
    stopifnot(!any(crossing[
      !development_group %in% embargo_groups, distance_m <= gap
    ]))
    support <- class_support_for_partition(design_assignment)
    year_support <- design_assignment[
      , .(fields = .N, pixels = sum(eligible_pixel_records)),
      by = .(Year, Classname, partition)
    ]
    test_support <- support[partition == "test"]
    dev_support <- support[partition == "development"]
    initial_dev_fields <- assignment[candidate_partition == "development", .N]
    initial_dev_pixels <- assignment[
      candidate_partition == "development", sum(eligible_pixel_records)
    ]
    comparison_number <- comparison_number + 1L
    summary <- data.table(
      design_id = design_id,
      block_size_m = candidate$block_size_m,
      target_test_pct = 100 * candidate$target_fraction,
      separation_m = gap,
      chosen_iteration = candidate$chosen_iteration,
      test_fields = sum(test_support$fields),
      test_field_pct = round(100 * sum(test_support$fields) / nrow(assignment), 2),
      test_pixels = sum(test_support$pixels),
      development_fields = sum(dev_support$fields),
      development_pixels = sum(dev_support$pixels),
      embargo_fields = design_assignment[partition == "embargo", .N],
      development_field_loss_pct = round(
        100 * (1 - sum(dev_support$fields) / initial_dev_fields), 2
      ),
      development_pixel_loss_pct = round(
        100 * (1 - sum(dev_support$pixels) / initial_dev_pixels), 2
      ),
      missing_test_classes = sum(test_support$fields == 0),
      missing_development_classes = sum(dev_support$fields == 0),
      minimum_test_fields_per_class = min(test_support$fields),
      minimum_test_groups_per_class = min(test_support$location_groups),
      minimum_test_blocks_per_class = min(test_support$occupied_blocks),
      minimum_development_fields_per_class = min(dev_support$fields),
      minimum_development_groups_per_class = min(dev_support$location_groups),
      minimum_development_blocks_per_class = min(dev_support$occupied_blocks)
    )
    comparison_rows[[comparison_number]] <- summary
    holdout_designs[[design_id]] <- list(
      settings = list(
        block_size_m = candidate$block_size_m,
        target_test_fraction = candidate$target_fraction,
        separation_m = gap, random_seed = holdout_random_seed,
        search_iterations = holdout_search_iterations,
        chosen_iteration = candidate$chosen_iteration
      ),
      assignment = design_assignment, class_support = support,
      year_class_support = year_support, summary = summary
    )
  }
}
holdout_design_comparison <- rbindlist(comparison_rows)
setorder(holdout_design_comparison, block_size_m, target_test_pct, separation_m)

# Illustrative planning counts only, NOT achieved spatial accuracy intervals:
# independent Bernoulli outcomes, p=0.5, normal 95% approximation, no clustering.
precision_planning <- data.table(target_half_width_pct = c(10, 15, 20))
precision_planning[, nominal_independent_units := ceiling(
  1.96^2 * 0.25 / (target_half_width_pct / 100)^2
)]
precision_planning[, note :=
  "Illustration only; spatial dependence/class metrics require appropriate analysis"]

reference_review$block_class_support <- block_class_support
reference_review$block_year_class_support <- block_year_class_support
reference_review$candidate_holdouts <- list(
  block_sizes_m = holdout_block_sizes_m,
  target_test_fractions = holdout_test_fractions,
  separation_distances_m = holdout_separation_distances_m,
  random_seed = holdout_random_seed,
  search_iterations = holdout_search_iterations,
  search_evidence = holdout_search_evidence,
  allocation_candidates = holdout_candidates,
  designs = holdout_designs, comparison = holdout_design_comparison,
  precision_planning = precision_planning,
  status = "diagnostic_only_no_final_test_assignment"
)
# Retain verification evidence, not just assertions in console output.
design_validation <- rbindlist(lapply(names(holdout_designs), function(id) {
  design <- holdout_designs[[id]]
  a <- design$assignment
  group_partitions <- unique(a[, .(location_group, partition)])
  data.table(
    design_id = id,
    every_eligible_field_once = nrow(a) == nrow(location_membership) &&
      !anyDuplicated(a$sample_id),
    location_groups_intact = !anyDuplicated(group_partitions$location_group),
    field_totals_match = sum(design$class_support$fields) == nrow(location_membership),
    pixel_totals_match = sum(design$class_support$pixels) ==
      sum(location_membership$eligible_pixel_records)
  )
}))
validation_columns <- setdiff(names(design_validation), "design_id")
stopifnot(all(as.matrix(design_validation[, ..validation_columns])))

fixed_test_validation <- rbindlist(lapply(holdout_candidates, function(base) {
  expected_test_ids <- sort(base$assignment[candidate_partition == "test", sample_id])
  unchanged <- vapply(holdout_separation_distances_m, function(gap) {
    id <- paste0(base$candidate_id, "_gap_", gap, "m")
    identical(expected_test_ids, sort(holdout_designs[[id]]$assignment[
      partition == "test", sample_id
    ]))
  }, logical(1))
  data.table(candidate_id = base$candidate_id, test_unchanged_across_gaps = all(unchanged))
}))
stopifnot(all(fixed_test_validation$test_unchanged_across_gaps))
reference_review$candidate_holdouts$validation <- list(
  per_design = design_validation,
  fixed_test_membership = fixed_test_validation,
  geometry_gap_assertions_passed = TRUE
)

reference_review$provenance <- list(
  generated_at_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
  input_files = c(field_path, registry_path),
  input_md5 = tools::md5sum(c(field_path, registry_path)),
  script_md5 = tools::md5sum(file.path(
    project_dir, "scripts", "preparation", "02A_Spatial_Design_And_Test_Split.R"
  )),
  session_info = capture.output(sessionInfo()),
  no_models_or_accuracy_used = TRUE
)

# ---------------------------------------------------------------------
# Freeze only after an explicit design decision. Diagnostics never pick one.
# ---------------------------------------------------------------------
if (freeze_test_split) {
  if (is.null(selected_holdout_design_id) ||
      !selected_holdout_design_id %in% names(holdout_designs)) {
    stop("Choose a reviewed design ID before freezing the split.")
  }
  chosen <- holdout_designs[[selected_holdout_design_id]]
  if (chosen$summary$missing_test_classes > 0L ||
      chosen$summary$missing_development_classes > 0L) {
    stop("The chosen design loses a class from development or testing.")
  }
  field_partition <- merge(
    field_eligibility,
    chosen$assignment[, .(sample_id, location_group, block_id, partition)],
    by = "sample_id", all.x = TRUE
  )
  field_partition[eligible_field == FALSE, partition := "excluded_reference"]
  field_partition[, exclusion_reason := fifelse(
    duplicate_field, "duplicate_field",
    fifelse(!eligible_field, "no_unconflicted_pixels",
      fifelse(partition == "embargo", "within_development_test_gap", NA_character_))
  )]
  stopifnot(!anyNA(field_partition$partition))
  pixel_partition <- merge(
    reference_review$pixel_eligibility,
    field_partition[, .(sample_id, field_partition = partition)],
    by = "sample_id", all.x = TRUE
  )
  pixel_partition[, partition := fifelse(
    !eligible_before_buffer, "excluded_reference", field_partition
  )]
  stopifnot(nrow(pixel_partition) == nrow(registry),
            !anyNA(pixel_partition$partition))
  group_partition_check <- chosen$assignment[
    , .(partitions = uniqueN(partition)), by = location_group
  ]
  stopifnot(all(group_partition_check$partitions == 1L))
  final_split <- list(
    design_id = selected_holdout_design_id,
    split_version = holdout_split_version,
    settings = chosen$settings,
    field_assignments = field_partition, pixel_assignments = pixel_partition,
    class_support = chosen$class_support, year_class_support = chosen$year_class_support,
    input_md5 = reference_review$provenance$input_md5,
    decision_basis = paste(
      "Working design selected after reviewing geographic class support and",
      "development-data losses across candidate block sizes, allocations and gaps.",
      "No model accuracy used; the gap is not a proven decorrelation distance."
    ),
    status = "frozen_before_buffer_and_model_selection"
  )
  split_path <- file.path(
    project_dir, "data", "interim",
    sprintf(
      "Development_Test_Split_All_Classes_%s_Seed_%s_%s.rds",
      selected_holdout_design_id, chosen$settings$random_seed, holdout_split_version
    )
  )
  if (file.exists(split_path)) {
    # Compare saved content, not data.table's session-specific internal pointer.
    if (!isTRUE(all.equal(readRDS(split_path), final_split, tolerance = 0))) {
      stop("A different frozen split exists; review before replacing it.")
    }
  } else {
    saveRDS(final_split, split_path)
  }
  reference_review$final_split <- final_split
  reference_review$final_split_path <- split_path
}

# Save one reusable evidence object, not a separate file for every diagnostic.
dir.create(file.path(project_dir, "data", "interim"),
           recursive = TRUE, showWarnings = FALSE)
review_path <- file.path(project_dir, "data", "interim", "Reference_Data_Review.rds")
saveRDS(reference_review, review_path)

# Also retain a readable methods/evidence report for discussion.
report_dir <- file.path(project_dir, "output", "spatial_design")
dir.create(report_dir, recursive = TRUE, showWarnings = FALSE)
report_path <- file.path(report_dir, "Spatial_Design_Evidence.md")
format_evidence_table <- function(x) {
  fence <- strrep(intToUtf8(96L), 3L)
  c(paste0(fence, "text"), capture.output(print(x, nrows = Inf)), fence)
}
report <- c(
  "# Geographic development/test design evidence", "",
  paste("Frozen final split:", freeze_test_split), "",
  if (freeze_test_split) c(
    "## Reviewed working design",
    paste("Design ID:", selected_holdout_design_id),
    paste("Version:", holdout_split_version),
    paste("Saved field/pixel assignments:", split_path),
    final_split$decision_basis,
    format_evidence_table(chosen$summary),
    format_evidence_table(chosen$class_support), ""
  ) else character(),
  "## Purpose and grouping",
  "Assess transfer to held-out locations within the supplied reference dataset.",
  "A change of crop label/year does not make shared ground a new geographic location.",
  "Candidate location groups connect positive-area overlaps, not boundary touching alone.",
  "Transitive overlap links stay on one side. Year/class labels and original polygons remain separate.",
  "Contradictory same-year pixel assignments and extra equal-geometry field copies are flagged before splitting.",
  "Conflicts use matching native-grid pixel IDs, not an exhaustive test of every possible mixed sensor footprint.",
  "",
  "## Blocks and separation",
  "A representative point assigns a whole location group to an allocation block; full footprints may cross block edges.",
  "Development/test separation uses distances between full group union geometries, not marker points.",
  "Groups within the candidate gap of test locations are embargoed from development, never moved into test.",
  "Gap 0 removes boundary contacts across the split but does not establish spatial independence.",
  "No candidate gap is an empirically estimated decorrelation distance. Larger gaps lose development data.",
  "",
  "## Candidate allocations",
  paste("Block sizes (m):", paste(holdout_block_sizes_m, collapse = ", ")),
  paste("Candidate test fractions:", paste(holdout_test_fractions, collapse = ", ")),
  paste("Separation distances (m):", paste(holdout_separation_distances_m, collapse = ", ")),
  paste("Random search draws per size/fraction:", holdout_search_iterations),
  paste("Random seed:", holdout_random_seed),
  "These are exploratory settings, not reference-prescribed optimum values.",
  "Random candidates are ranked first by missing class/year-class partitions, then field-fraction deviations.",
  "No model predictions or accuracy scores are used. The same allocation is assessed at every gap.",
  "Class-aware constrained allocation does not give equal inclusion probabilities or unbiased regional map accuracy.",
  "",
  "## Reference eligibility", format_evidence_table(eligibility_summary),
  "", "## Location grouping", format_evidence_table(location_design_summary),
  "", "## Class support", format_evidence_table(class_location_support),
  "", "## Block support",
  format_evidence_table(dcast(block_class_support, Classname ~ block_size_m,
                              value.var = "occupied_blocks")),
  "", "## Candidate designs",
  format_evidence_table(holdout_design_comparison),
  "", "## Precision planning caveat", format_evidence_table(precision_planning),
  "Field, connected-location and block counts are not demonstrated effective sample sizes.",
  "The planning formula is not a confidence interval for the spatial test or class-specific producer/user accuracy.",
  "Rare classes may need additional reference locations rather than a different percentage of this dataset.",
  "",
  "## Downstream use",
  "These counts precede edge buffering, complete-embedding screening, and training sampling.",
  "Later scripts must apply the saved reference exclusions and, once frozen, the saved field/pixel partitions.",
  "Buffer choice, preprocessing, sampling, CV and tuning use development data, not test or embargo records.",
  "Apply the chosen rule to test data and report attrition; do not replace fields after seeing results.",
  "The geographic test measures location transfer across represented years, not an unseen-year forecast.",
  "External validation requires its own reference sampling and response design.",
  "",
  "## References",
  "Roberts et al. (2017): https://doi.org/10.1111/ecog.02881",
  "Valavi et al. (2019): https://doi.org/10.1111/2041-210X.13107",
  "Olofsson et al. (2014): https://doi.org/10.1016/j.rse.2014.02.015",
  "These support structured assessment, not a universal 20% test fraction or the exact distances tested.",
  "",
  "## Reproduction",
  paste("Evidence RDS:", review_path),
  paste("Input MD5:", paste(names(reference_review$provenance$input_md5),
                            reference_review$provenance$input_md5, collapse = "; ")),
  capture.output(sessionInfo())
)
writeLines(report, report_path)
cat("\nHoldout design comparison:\n")
print(holdout_design_comparison, nrows = Inf)
message("Saved reusable evidence: ", review_path)
message("Saved readable justification: ", report_path)
message(if (freeze_test_split) "Reviewed test split frozen." else
  "No final split frozen. Review representation and separation losses first.")
