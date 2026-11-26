# 02C_Compare_Development_Buffer_Options.R
# Compare field/pixel retention on DEVELOPMENT only. No accuracy results,
# test data, or embargo records are used to choose a buffer.
library(data.table)
library(ggplot2)

project_dir <- getwd()
coverage_thresholds_pct <- c(50) # Add stricter thresholds without rerunning 02B.
selected_buffer_m <- 5
selected_coverage_pct <- 50
buffer_decision_basis <- paste(
  "Select 5 m inward buffering with >=50% buffered pixel coverage before CV allocation.",
  "Development retention provides a compromise between edge exclusion and field/class coverage.",
  "This is a working eligibility choice, not an accuracy-proven optimum."
)
stopifnot(length(coverage_thresholds_pct) > 0,
          all(coverage_thresholds_pct >= 50 & coverage_thresholds_pct <= 100))
review <- readRDS(file.path(project_dir, "data", "interim", "Reference_Data_Review.rds"))
if (is.null(review$final_split_path)) stop("Save a reviewed split in 02A first.")
split_path <- review$final_split_path
split <- readRDS(split_path)
split_tag <- tools::file_path_sans_ext(sub(
  "^Development_Test_Split_All_Classes_", "", basename(split_path)
))
coverage_path <- file.path(project_dir, "data", "interim", paste0(
  "Buffered_Pixel_Coverage_", split_tag, "_development.rds"
))
if (!file.exists(coverage_path)) stop("Run 02B for development data first: ", coverage_path)
coverage <- readRDS(coverage_path)
stopifnot(identical(coverage$split_md5, tools::md5sum(split_path)),
          identical(coverage$split_id, split$design_id),
          identical(coverage$settings$processing_partitions, "development"),
          all(coverage$pixel_coverage$partition == "development"))
baseline <- as.data.table(coverage$baseline_fields)
stopifnot(all(baseline$partition == "development"))
baseline_support <- baseline[
  , .(baseline_fields = .N, baseline_pixels = sum(baseline_pixels)),
  by = .(Year, Classname)
]
field_tables <- list()
index <- 0L
for (buffer in coverage$settings$buffer_distances_m) {
  column <- paste0("coverage_buffer_",
                   format(buffer, scientific = FALSE, trim = TRUE), "m_pct")
  for (threshold in coverage_thresholds_pct) {
    kept <- coverage$pixel_coverage[
      get(column) > 0 & get(column) >= threshold
    ]
    counts <- kept[, .(eligible_pixels = .N), by = sample_id]
    per_field <- merge(baseline, counts, by = "sample_id", all.x = TRUE)
    per_field[is.na(eligible_pixels), eligible_pixels := 0L]
    per_field <- merge(
      per_field, coverage$core_status[buffer_m == buffer, .(sample_id, has_core)],
      by = "sample_id", all.x = TRUE
    )
    stopifnot(!anyNA(per_field$has_core),
              all(per_field$eligible_pixels <= per_field$baseline_pixels))
    per_field[, buffer_m := buffer]
    per_field[, coverage_threshold_pct := threshold]
    per_field[, loss_reason := fifelse(
      eligible_pixels > 0, "retained",
      fifelse(!has_core, "empty_buffered_core", "no_pixel_meets_coverage")
    )]
    index <- index + 1L
    field_tables[[index]] <- per_field
  }
}
field_retention <- rbindlist(field_tables)
counts <- field_retention[
  , .(
    baseline_fields = .N,
    baseline_pixels = sum(baseline_pixels),
    fields_with_core = sum(has_core),
    retained_fields = sum(eligible_pixels > 0),
    retained_pixels = sum(eligible_pixels),
    lost_fields = sum(eligible_pixels == 0),
    empty_core_fields = sum(!has_core),
    nonempty_core_no_pixel_fields = sum(has_core & eligible_pixels == 0)
  ), by = .(buffer_m, coverage_threshold_pct, Year, Classname)
]
# Display every class/year, including genuinely absent reference combinations.
grid <- CJ(
  buffer_m = coverage$settings$buffer_distances_m,
  coverage_threshold_pct = coverage_thresholds_pct,
  Year = sort(unique(baseline$Year)),
  Classname = sort(unique(baseline$Classname))
)
by_year_class <- merge(grid, counts,
                       by = c("buffer_m", "coverage_threshold_pct", "Year", "Classname"),
                       all.x = TRUE)
count_columns <- setdiff(names(counts),
                        c("buffer_m", "coverage_threshold_pct", "Year", "Classname"))
for (column in count_columns) {
  set(by_year_class, which(is.na(by_year_class[[column]])), column, 0L)
}
add_retention <- function(x) {
  x[, retained_field_pct := fifelse(
    baseline_fields > 0, 100 * retained_fields / baseline_fields, NA_real_
  )]
  x[, retained_pixel_pct := fifelse(
    baseline_pixels > 0, 100 * retained_pixels / baseline_pixels, NA_real_
  )]
  x
}
by_year_class <- add_retention(by_year_class)
by_class <- by_year_class[
  , lapply(.SD, sum), by = .(buffer_m, coverage_threshold_pct, Classname),
  .SDcols = count_columns
]
by_class <- add_retention(by_class)
overall <- by_year_class[
  , lapply(.SD, sum), by = .(buffer_m, coverage_threshold_pct),
  .SDcols = count_columns
]
overall <- add_retention(overall)
setorder(overall, coverage_threshold_pct, buffer_m)
class_presence <- by_class[
  , .(classes_with_pixels = sum(retained_fields > 0)),
  by = .(buffer_m, coverage_threshold_pct)
]
overall <- merge(overall, class_presence,
                 by = c("buffer_m", "coverage_threshold_pct"))
losses <- by_year_class[baseline_fields > 0 & retained_fields == 0,
                       .(buffer_m, coverage_threshold_pct, Year, Classname,
                         baseline_fields, baseline_pixels)]
print(overall)
cat("\nClass/year combinations lost completely:\n")
print(losses, nrows = Inf)

# These reusable diagnostics are inputs to development-CV design in 03.
diagnostics_path <- file.path(project_dir, "data", "interim", paste0(
  "Development_Buffer_Diagnostics_", split_tag, ".rds"
))
diagnostics <- list(
  split_id = split$design_id, split_version = split$split_version,
  split_path = split_path, split_md5 = tools::md5sum(split_path),
  coverage_path = coverage_path, coverage_md5 = tools::md5sum(coverage_path),
  buffer_distances_m = coverage$settings$buffer_distances_m,
  coverage_thresholds_pct = coverage_thresholds_pct,
  field_retention = field_retention, overall = overall,
  by_class = by_class, by_year_class = by_year_class,
  lost_class_year_combinations = losses,
  selection = list(buffer_m=selected_buffer_m, coverage_threshold_pct=selected_coverage_pct,
                   decision_basis=buffer_decision_basis),
  status = "development_buffer_selected_before_cv_allocation",
  rule = "Fixed 10 m pixel squares; inward field buffer; coverage >= threshold; reference exclusions applied",
  provenance = list(script_md5 = tools::md5sum(file.path(
    project_dir, "scripts", "02C_Compare_Development_Buffer_Options.R"
  )), session_info = capture.output(sessionInfo()))
)
stopifnot(selected_buffer_m %in% diagnostics$buffer_distances_m,
          selected_coverage_pct %in% coverage_thresholds_pct)
# Preserve previous evidence before replacing it; never remove model checkpoints.
if (file.exists(diagnostics_path)) {
  backup <- file.path(project_dir,"archive","design_evidence",
                      format(Sys.time(),"%Y%m%d_%H%M%S"))
  dir.create(backup,recursive=TRUE,showWarnings=FALSE)
  stopifnot(file.copy(diagnostics_path,file.path(backup,basename(diagnostics_path))))
}
saveRDS(diagnostics, diagnostics_path)

report_dir <- file.path(project_dir, "output", "buffer_diagnostics", split_tag)
dir.create(report_dir, recursive = TRUE, showWarnings = FALSE)
table_text <- function(x) {
  fence <- strrep(intToUtf8(96L), 3L)
  c(paste0(fence, "text"), capture.output(print(x, nrows = Inf)), fence)
}
writeLines(c(
  "# Development-only buffer evidence", "",
  paste("Fixed split:", split$design_id, split$split_version),
  "Test and embargo records are excluded from these comparisons.",
  "All values are after label-conflict/duplicate exclusions, before embedding completeness and training sampling.",
  "The original extraction only includes >=50% original-field pixels; this is not a new exhaustive raster extraction.",
  "Non-empty core area does not guarantee any qualifying pixel.",
  "Absent class/year reference combinations have zero counts and undefined (NA) retention percentages.",
  "Greater retention does not prove better label purity or classification performance.",
  buffer_decision_basis, "",
  "## Overall retention", table_text(overall),
  "", "## Class retention across years", table_text(by_class),
  "", "## Year/class retention", table_text(by_year_class),
  "", "## Lost class/year combinations", table_text(losses),
  "", "## Numerical baseline check", table_text(coverage$zero_buffer_check),
  "", "## Reuse", paste("Diagnostics:", diagnostics_path),
  paste("Coverage:", coverage_path)
), file.path(report_dir, "Development_Buffer_Evidence.md"))

# Visual review reads existing geometry and saved coverage values.
source(file.path(project_dir,"scripts/lib/Buffer_Review_Plots.R"))
write_buffer_review_pdf(coverage, by_class,
  file.path(project_dir,"data/raw/CropLabels_QC/CropLabels_QC_Extraction_Source.geojson"),
  file.path(project_dir,"data/interim/Matched_Pixel_Registry_All_Classes.csv"),report_dir,
  overall,diagnostics$selection)
message("Saved development diagnostics: ", diagnostics_path)
message("Saved report/plots: ", report_dir)
message("Selected buffer: ",selected_buffer_m," m; coverage >=",selected_coverage_pct,
        "%. Run 03 next. Test data were not used for selection.")
