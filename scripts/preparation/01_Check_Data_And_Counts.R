# 01_Check_Data_And_Counts.R
# Purpose: check reference data and count fields and pixel records.
# Run from the IITA project root.

#Load the packages used by this script. ----
library(data.table)
library(sf)

# 01_Check_Data_And_Counts.R ----

# Use the current working directory as the project root.
project_dir <- getwd()
minimum_coverage_pct <- 50

# Define input locations relative to that root.
field_path <- file.path(
  project_dir,
  "data", "raw", "CropLabels_QC",  "CropLabels_QC_Extraction_Source.geojson"
)

registry_path <- file.path(
  project_dir,
  "data", "interim",
  "Matched_Pixel_Registry_All_Classes.csv"
)

# Stop with a clear message if an input cannot be found.
if (!file.exists(field_path)) {
  stop("Reference GeoJSON not found: ", field_path)
}

if (!file.exists(registry_path)) {
  stop("Pixel registry not found: ", registry_path)
}

#Read polygons and the required registry columns. ----
fields <- st_read(field_path, quiet = TRUE)

# Include every non-missing, non-blank reference class.
classes <- sort(unique(
  fields$Classname[
    !is.na(fields$Classname) &
      nzchar(trimws(fields$Classname))
  ]
))

print(classes)

registry <- fread(
  registry_path,
  select = c(
    "sample_id", "pixel_id", "observation_id",
    "Year", "Classname", "coverage_pct",
    "grid_crs", "x_m", "y_m"
  )
)

# Create a field attribute table without geometry.
field_table <- as.data.table(st_drop_geometry(fields))

# Include all reference classes identified above.
field_scope <- field_table[Classname %in% classes]
pixel_scope <- registry[Classname %in% classes]

# Display full-input and selected-class counts.
input_summary <- data.table(
  dataset = c(
    "All reference records",
    "Selected-class reference records",
    "All pixel records",
    "Selected-class pixel records"
  ),
  records = c(
    nrow(field_table),
    nrow(field_scope),
    nrow(registry),
    nrow(pixel_scope)
  )
)

print(input_summary)



# Check repeated identifiers before counting. ----
identifier_checks <- data.table(
  check = c(
    "Repeated field sample_id",
    "Repeated pixel observation_id",
    "Repeated field-year-pixel assignment"
  ),
  repeated_rows = c(
    sum(duplicated(field_scope$sample_id)),
    sum(duplicated(pixel_scope$observation_id)),
    sum(duplicated(
      pixel_scope,
      by = c("sample_id", "Year", "pixel_id")
    ))
  )
)

print(identifier_checks)

# Stop if these identifiers contain duplicates.
if (any(identifier_checks$repeated_rows > 0)) {
  stop("Repeated identifiers found. Review them before counting.")
}

# Count reference records by year and class.
field_counts <- field_scope[
  , .(reference_fields = .N),
  by = .(Year, Classname)
]

# Count fields and pixel records meeting the coverage rule.
coverage_counts <- pixel_scope[
  coverage_pct >= minimum_coverage_pct,
  .(
    fields_ge50 = uniqueN(sample_id),
    pixel_records_ge50 = .N
  ),
  by = .(Year, Classname)
]

# Include every year-class combination, even when its count is zero.
year_class_grid <- CJ(
  Year = sort(unique(field_scope$Year)),
  Classname = classes
)

class_counts <- merge(
  year_class_grid,
  field_counts,
  by = c("Year", "Classname"),
  all.x = TRUE
)

class_counts <- merge(
  class_counts,
  coverage_counts,
  by = c("Year", "Classname"),
  all.x = TRUE
)

# Replace absent combinations with zero.
count_columns <- c(
  "reference_fields", "fields_ge50", "pixel_records_ge50"
)

for (column in count_columns) {
  set(
    class_counts,
    i = which(is.na(class_counts[[column]])),
    j = column,
    value = 0L
  )
}

setorder(class_counts, Year, Classname)

print(class_counts, nrows = Inf)


# Sum each class across all years.----
class_totals <- class_counts[
  , lapply(.SD, sum),
  by = Classname,
  .SDcols = count_columns
]

# Sum each year across all selected classes.
year_totals <- class_counts[
  , lapply(.SD, sum),
  by = Year,
  .SDcols = count_columns
]

print(class_totals, nrows = Inf)
print(year_totals, nrows = Inf)


# Count existing >=50% pixel records for each represented polygon.----
pixels_per_field_before_buffer <- pixel_scope[
  coverage_pct >= minimum_coverage_pct,
  .(pixel_records_ge50 = .N),
  by = .(Year, Classname, sample_id)
]

setorder(
  pixels_per_field_before_buffer,
  Year, Classname, sample_id
)

print(head(pixels_per_field_before_buffer, 20))