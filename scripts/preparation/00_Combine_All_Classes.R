# 00_Combine_All_Classes.R
# Purpose: combine existing extracts with Cowpea and Sorghum additions.
# Run from the project root.

library(data.table)

project_dir <- getwd()

# Input files.
original_registry_path <- file.path(
  project_dir, "data", "raw",
  "Matched_Pixel_Registry_2023_2025_Local.csv"
)

additional_registry_path <- file.path(
  project_dir, "data", "raw", "sentinel",
  "Matched_Pixel_Registry_2025_Cowpea_Sorghum_Local.csv"
)

# Stop if an input is missing.
for (path in c(original_registry_path, additional_registry_path)) {
  if (!file.exists(path)) {
    stop("Input not found: ", path)
  }
}

# Load both registries.
original_registry <- fread(original_registry_path)
additional_registry <- fread(additional_registry_path)

# Check identifiers before combining.
stopifnot(
  !anyNA(original_registry$observation_id),
  !anyNA(additional_registry$observation_id),
  !anyDuplicated(original_registry$observation_id),
  !anyDuplicated(additional_registry$observation_id),
  !any(
    additional_registry$observation_id %in%
      original_registry$observation_id
  )
)

# Display input counts.
registry_inputs <- data.table(
  input = c("Original registry", "Additional-class registry"),
  records = c(nrow(original_registry), nrow(additional_registry))
)

print(registry_inputs)

# Show differences between the registry columns.
print(list(
  only_in_original = setdiff(
    names(original_registry),
    names(additional_registry)
  ),
  only_in_additional = setdiff(
    names(additional_registry),
    names(original_registry)
  )
))

# Combine rows, matching columns by name.
combined_registry <- rbindlist(
  list(original_registry, additional_registry),
  use.names = TRUE,
  fill = TRUE
)

# Confirm that no records were lost or duplicated.
stopifnot(
  nrow(combined_registry) ==
    nrow(original_registry) + nrow(additional_registry),
  !anyDuplicated(combined_registry$observation_id)
)

# Summarise the combined registry.
combined_registry_counts <- combined_registry[
  , .(
    represented_fields = uniqueN(sample_id),
    pixel_records = .N
  ),
  by = .(Year, Classname)
]

setorder(combined_registry_counts, Year, Classname)

print(combined_registry_counts, nrows = Inf)
cat("Total registry records:", nrow(combined_registry), "\n")



# Save the combined registry for later scripts.
interim_dir <- file.path(project_dir, "data", "interim")

dir.create(
  interim_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

combined_registry_path <- file.path(
  interim_dir,
  "Matched_Pixel_Registry_All_Classes.csv"
)

fwrite(combined_registry, combined_registry_path)

message("Saved combined registry: ", combined_registry_path)

# Load the original and additional 2025 Sentinel measurements.
original_sentinel_path <- file.path(
  project_dir, "data", "raw", "sentinel",
  "Monthly_Sentinel_2025_v3_Local.csv"
)

additional_sentinel_path <- file.path(
  project_dir, "data", "raw", "sentinel",
  "Monthly_Sentinel_2025_Cowpea_Sorghum_Complete_Columns.csv"
)

stopifnot(
  file.exists(original_sentinel_path),
  file.exists(additional_sentinel_path)
)

original_sentinel <- fread(original_sentinel_path)
additional_sentinel <- fread(additional_sentinel_path)

# Require every original monthly measurement/QA column.
monthly_columns <- grep(
  "^(S2|S1_ASC|S1_DES)_m",
  names(original_sentinel),
  value = TRUE
)

stopifnot(
  all(monthly_columns %in% names(additional_sentinel)),
  !anyNA(original_sentinel$observation_id),
  !anyNA(additional_sentinel$observation_id),
  !anyDuplicated(original_sentinel$observation_id),
  !anyDuplicated(additional_sentinel$observation_id),
  !any(
    additional_sentinel$observation_id %in%
      original_sentinel$observation_id
  )
)

# Stack the measurements, preserving differently named metadata columns.
combined_sentinel_2025 <- rbindlist(
  list(original_sentinel, additional_sentinel),
  use.names = TRUE,
  fill = TRUE
)

# Compare against the combined 2025 registry.
registry_2025 <- combined_registry[Year == 2025]

stopifnot(
  nrow(combined_sentinel_2025) == nrow(registry_2025),
  !anyDuplicated(combined_sentinel_2025$observation_id),
  setequal(
    combined_sentinel_2025$observation_id,
    registry_2025$observation_id
  )
)

# Match registry rows to measurement rows and verify their labels.
registry_order <- match(
  combined_sentinel_2025$observation_id,
  registry_2025$observation_id
)

stopifnot(
  all(combined_sentinel_2025$Year == 2025),
  all(
    combined_sentinel_2025$sample_id ==
      registry_2025$sample_id[registry_order]
  ),
  all(
    combined_sentinel_2025$Classname ==
      registry_2025$Classname[registry_order]
  )
)

# Display the combined counts.
print(
  combined_sentinel_2025[
    , .(
      represented_fields = uniqueN(sample_id),
      pixel_records = .N
    ),
    by = Classname
  ][order(Classname)]
)

cat("Total 2025 Sentinel records:",
    nrow(combined_sentinel_2025), "\n")

# Save the combined measurements for later scripts.
combined_sentinel_path <- file.path(
  interim_dir,
  "Monthly_Sentinel_2025_All_Classes.rds"
)

saveRDS(combined_sentinel_2025, combined_sentinel_path)

message("Saved combined Sentinel data: ", combined_sentinel_path)