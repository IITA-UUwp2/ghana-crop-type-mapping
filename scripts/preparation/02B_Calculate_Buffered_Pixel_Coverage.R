# 02B_Calculate_Buffered_Pixel_Coverage.R
# Calculate fixed-grid pixel overlap with inward-buffered source polygons.
# Default scope is DEVELOPMENT ONLY. No buffer is selected using test results.
# Run 00, 01, and 02A first. Raw inputs are never edited.

library(sf)
library(data.table)

project_dir <- getwd()
buffer_distances_m <- c(0, 5, 10)
pixel_size_m <- 10 # Native embedding grid verified in GEE.
processing_partitions <- "development"
footprint_check_tolerance_pp <- 0.01 # Numerical diagnostic, not selection tolerance.

review_path <- file.path(project_dir, "data", "interim", "Reference_Data_Review.rds")
field_path <- file.path(project_dir, "data", "raw", "CropLabels_QC",
                        "CropLabels_QC_Extraction_Source.geojson")
registry_path <- file.path(project_dir, "data", "interim",
                           "Matched_Pixel_Registry_All_Classes.csv")
stopifnot(all(file.exists(c(review_path, field_path, registry_path))),
          all(is.finite(buffer_distances_m)), all(buffer_distances_m >= 0),
          !anyDuplicated(buffer_distances_m),
          pixel_size_m > 0,
          length(processing_partitions) > 0,
          all(processing_partitions %in% c("development", "test")))
buffer_distances_m <- sort(buffer_distances_m)
review <- readRDS(review_path)
if (is.null(review$final_split_path) || !file.exists(review$final_split_path)) {
  stop("Review and save the development/test split in 02A before buffering.")
}
split_path <- review$final_split_path
split <- readRDS(split_path)
stopifnot(split$status == "frozen_before_buffer_and_model_selection")
current_md5 <- tools::md5sum(c(field_path, registry_path))
stopifnot(identical(unname(current_md5), unname(split$input_md5)))

registry <- fread(registry_path, select = c(
  "observation_id", "sample_id", "pixel_id", "Year", "Classname",
  "coverage_pct", "grid_crs", "x_m", "y_m"
))
fields <- st_read(field_path, quiet = TRUE)
assignment <- as.data.table(split$pixel_assignments)
stopifnot(!anyDuplicated(registry$observation_id),
          setequal(registry$observation_id, assignment$observation_id))
positions <- match(registry$observation_id, assignment$observation_id)
registry[, partition := assignment$partition[positions]]
registry[, eligible_before_buffer := assignment$eligible_before_buffer[positions]]
pixels <- registry[
  partition %in% processing_partitions & eligible_before_buffer
]
stopifnot(nrow(pixels) > 0, all(is.finite(pixels$x_m)),
          all(is.finite(pixels$y_m)),
          all(pixels$grid_crs %in% c("EPSG:32630", "EPSG:32631")))
source_positions <- match(pixels$sample_id, fields$sample_id)
stopifnot(!anyNA(source_positions),
          all(pixels$Classname == fields$Classname[source_positions]),
          all(pixels$Year == fields$Year[source_positions]))
selected_fields <- fields[fields$sample_id %in% pixels$sample_id, ]
stopifnot(all(st_is_valid(selected_fields)), all(!st_is_empty(selected_fields)),
          all(as.character(st_geometry_type(selected_fields)) %in%
                c("POLYGON", "MULTIPOLYGON")))

# Construct square footprints; centres, grid, and pixel size never move.
make_pixel_squares <- function(rows, crs_code, side_m) {
  half <- side_m / 2
  shapes <- lapply(seq_len(nrow(rows)), function(i) {
    x <- rows$x_m[i]; y <- rows$y_m[i]
    st_polygon(list(matrix(c(
      x-half,y-half, x+half,y-half, x+half,y+half,
      x-half,y+half, x-half,y-half
    ), ncol = 2, byrow = TRUE)))
  })
  st_sf(pixel_row = seq_len(nrow(rows)),
        geometry = st_sfc(shapes, crs = crs_code))
}

coverage_of <- function(squares, core) {
  coverage <- numeric(nrow(squares))
  if (all(st_is_empty(core))) return(coverage)
  # The sole attribute is an ID; it intentionally follows each fragment.
  overlap <- withCallingHandlers(
    st_intersection(squares, st_geometry(core)),
    warning = function(w) {
      if (grepl("attribute variables are assumed to be spatially constant",
                conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning")
    }
  )
  if (nrow(overlap)) {
    areas <- data.table(pixel_row = overlap$pixel_row,
                       area_m2 = as.numeric(st_area(overlap)))[
      , .(area_m2 = sum(area_m2)), by = pixel_row
    ]
    coverage[areas$pixel_row] <- 100 * areas$area_m2 /
      as.numeric(st_area(squares))[areas$pixel_row]
  }
  stopifnot(all(is.finite(coverage)),
            all(coverage >= -1e-6 & coverage <= 100 + 1e-6))
  pmin(100, pmax(0, coverage))
}
coverage_column <- function(distance) paste0(
  "coverage_buffer_", format(distance, scientific = FALSE, trim = TRUE), "m_pct"
)

# Essential footprint check on both available native coordinate systems.
# This checks the exported GEE polygon, not the older local shapefile.
check_rows <- pixels[coverage_pct > 50 & coverage_pct < 100][
  , head(.SD, 5), by = grid_crs
]
footprint_checks <- rbindlist(lapply(seq_len(nrow(check_rows)), function(i) {
  p <- check_rows[i]
  f <- st_transform(fields[fields$sample_id == p$sample_id, ], p$grid_crs)
  calculated <- coverage_of(make_pixel_squares(p, p$grid_crs, pixel_size_m), f)
  data.table(observation_id = p$observation_id, grid_crs = p$grid_crs,
             stored_pct = p$coverage_pct, reconstructed_pct = calculated,
             difference_pp = calculated - p$coverage_pct)
}))
if (nrow(footprint_checks) &&
    any(abs(footprint_checks$difference_pp) > footprint_check_tolerance_pp)) {
  stop("Source geometry/grid footprint check failed; inspect footprint_checks.")
}

results <- list()
core_status_tables <- list()
result_number <- 0L
status_number <- 0L
for (crs_code in sort(unique(pixels$grid_crs))) {
  zone_pixels <- pixels[grid_crs == crs_code]
  zone_fields <- st_transform(
    selected_fields[selected_fields$sample_id %in% zone_pixels$sample_id, ],
    crs_code
  )
  cores <- lapply(buffer_distances_m, function(distance) {
    if (distance == 0) zone_fields else st_buffer(zone_fields, dist = -distance)
  })
  for (b in seq_along(buffer_distances_m)) {
    status_number <- status_number + 1L
    core_status_tables[[status_number]] <- data.table(
      sample_id = zone_fields$sample_id, grid_crs = crs_code,
      buffer_m = buffer_distances_m[b], has_core = !st_is_empty(cores[[b]])
    )
  }
  field_rows <- split(seq_len(nrow(zone_pixels)), zone_pixels$sample_id)
  field_positions <- match(names(field_rows), zone_fields$sample_id)
  stopifnot(!anyNA(field_positions))

  for (j in seq_along(field_rows)) {
    rows <- zone_pixels[field_rows[[j]]]
    result <- copy(rows[, .(
      observation_id, sample_id, pixel_id, Year, Classname, partition,
      original_coverage_pct = coverage_pct
    )])
    # Build each field's pixel footprints once, reuse for every buffer.
    nonempty <- vapply(cores, function(x) !st_is_empty(x[field_positions[j], ]),
                       logical(1))
    squares <- if (any(nonempty)) make_pixel_squares(rows, crs_code, pixel_size_m) else NULL
    for (b in seq_along(buffer_distances_m)) {
      values <- if (nonempty[b]) {
        coverage_of(squares, cores[[b]][field_positions[j], ])
      } else numeric(nrow(rows))
      set(result, j = coverage_column(buffer_distances_m[b]), value = values)
    }
    result_number <- result_number + 1L
    results[[result_number]] <- result
    if (j %% 250L == 0L) message(crs_code, ": ", j, "/", length(field_rows), " fields")
  }
  message("Finished ", crs_code)
}
pixel_coverage <- rbindlist(results)
stopifnot(nrow(pixel_coverage) == nrow(pixels),
          !anyDuplicated(pixel_coverage$observation_id),
          setequal(pixel_coverage$observation_id, pixels$observation_id))
coverage_columns <- vapply(buffer_distances_m, coverage_column, character(1))
for (i in seq_len(length(coverage_columns) - 1L)) {
  stopifnot(all(pixel_coverage[[coverage_columns[i+1L]]] <=
                  pixel_coverage[[coverage_columns[i]]] + 1e-6))
}

# Collapse duplicate zone representations of a field for core-area summaries.
core_status <- rbindlist(core_status_tables)[
  , .(has_core = any(has_core)), by = .(sample_id, buffer_m)
]
baseline_fields <- pixels[
  , .(baseline_pixels = .N), by = .(sample_id, Year, Classname, partition)
]

# Buffer 0 is a reproducibility diagnostic, not an assumed exact GEE match.
baseline_check <- NULL
if (0 %in% buffer_distances_m) {
  zero_column <- coverage_column(0)
  zero_keep <- pixel_coverage[[zero_column]] >= 50
  baseline_check <- data.table(
    candidate_records = nrow(pixel_coverage),
    zero_buffer_ge50_records = sum(zero_keep),
    zero_buffer_below50_records = sum(!zero_keep)
  )
}
split_tag <- tools::file_path_sans_ext(sub(
  "^Development_Test_Split_All_Classes_", "", basename(split_path)
))
scope_tag <- paste(sort(processing_partitions), collapse = "_")
output_path <- file.path(project_dir, "data", "interim", paste0(
  "Buffered_Pixel_Coverage_", split_tag, "_", scope_tag, ".rds"
))
result <- list(
  settings = list(buffer_distances_m = buffer_distances_m,
                  pixel_size_m = pixel_size_m,
                  processing_partitions = processing_partitions,
                  footprint_check_tolerance_pp = footprint_check_tolerance_pp),
  split_id = split$design_id, split_version = split$split_version,
  split_path = split_path, split_md5 = tools::md5sum(split_path),
  input_md5 = current_md5,
  footprint_checks = footprint_checks, zero_buffer_check = baseline_check,
  baseline_fields = baseline_fields, core_status = core_status,
  pixel_coverage = pixel_coverage,
  provenance = list(script_md5 = tools::md5sum(file.path(
    project_dir, "scripts", "02B_Calculate_Buffered_Pixel_Coverage.R"
  )), session_info = capture.output(sessionInfo()))
)
saveRDS(result, output_path)
print(baseline_check)
message("Saved coverage: ", output_path)
message("Run 02C to compare DEVELOPMENT retention. Test outcomes have not selected a buffer.")
