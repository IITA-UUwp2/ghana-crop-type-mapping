# Decisions for Francis's review. This file does not execute any work.
workflow_settings <- list(
  francis_approved = FALSE,             # Set TRUE only after the actual decision.
  experiment = "embeddings",          # sentinel1 / sentinel2 / sentinel1_sentinel2 / sentinel1_sentinel2_embeddings
  learner = NA_character_,             # random_forest / xgboost / svm_linear
  selection_reason = "",              # Development evidence; never test-based selection.
  final_label = "final_embeddings_v1", # NEW label for each experiment/selection.
  development_run_label = "nested_embeddings_v1",
  training_years = c(2023L,2024L,2025L),
  final_class_budget = NA_integer_,     # Full development may need >1000 to include every field.
  tuning_evals = 20L,
  seed = 123L,
  threads = 4L,
  embedding_source_years_verified = FALSE,
  embedding_dataset_versions_verified = FALSE,
  independent_reference_years_confirmed = FALSE,
  independent_class_mapping_confirmed = FALSE,
  independent_geography_policy = NA_character_, # "exclude_overlap" or "report_only"; document interpretation.
  map_year = 2025L,
  map_predictor_dir = "data/raw/map_predictors/embeddings_2025",
  independent_predictor_dir = "data/raw/independent_predictors",
  study_area = "data/interim/studyarea/northern_ghana_study_area.shp",
  reference_2020 = "data/interim/independent data/GomezDans_2022_CropTypes_NSavannah_2020.shp",
  reference_2021 = "data/interim/independent data/GomezDans_2022_CropTypes_NSavannah_2021.shp"
)
