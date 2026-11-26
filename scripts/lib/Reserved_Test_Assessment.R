# Reserved-test definitions only; called explicitly from revised 07.
verify_hashes <- function(saved) {
    now <- tools::md5sum(names(saved))
    if (!identical(unname(now), unname(saved))) 
        stop("Source files changed; review provenance before continuing.")
}

table_text <- function(x) {
    f <- strrep(intToUtf8(96L), 3L)
    c(paste0(f, "text"), capture.output(print(x, nrows = Inf)), f)
}

test_coverage <- function(project_dir, split, final, h) {
    verify_hashes(split$input_md5)
    registry <- fread(file.path(project_dir, "data/interim/Matched_Pixel_Registry_All_Classes.csv"), select = c("observation_id", 
        "sample_id", "pixel_id", "Year", "Classname", "coverage_pct", "grid_crs", "x_m", "y_m"))
    assignment <- split$pixel_assignments
    allowed <- assignment[partition == "test" & eligible_before_buffer == TRUE, observation_id]
    pixels <- registry[observation_id %in% allowed]
    stopifnot(setequal(pixels$observation_id, allowed), !anyDuplicated(pixels$observation_id), all(pixels$Classname %in% 
        final$fitted$classes), all(pixels$coverage_pct >= 50), all(is.finite(pixels$x_m)), all(is.finite(pixels$y_m)), 
        all(pixels$grid_crs %in% c("EPSG:32630", "EPSG:32631")))
    fields <- st_read(file.path(project_dir, "data/raw/CropLabels_QC/CropLabels_QC_Extraction_Source.geojson"), 
        quiet = TRUE)
    j <- match(pixels$sample_id, fields$sample_id)
    stopifnot(!anyNA(j), all(pixels$Year == fields$Year[j]), all(pixels$Classname == fields$Classname[j]))
    pixels[, `:=`(buffered_coverage_pct, 0)]
    checks <- list()
    check_number <- 0L
    for (crs in sort(unique(pixels$grid_crs))) {
        zone_rows <- which(pixels$grid_crs == crs)
        zone_fields <- st_transform(fields[fields$sample_id %in% pixels$sample_id[zone_rows], ], crs)
        stopifnot(all(st_is_valid(zone_fields)), all(!st_is_empty(zone_fields)))
        cores <- if (final$settings$buffer_distance_m == 0) 
            zone_fields
        else st_buffer(zone_fields, dist = -final$settings$buffer_distance_m)
        partial <- zone_rows[pixels$coverage_pct[zone_rows] > 50 & pixels$coverage_pct[zone_rows] < 100]
        for (i in head(partial, 5L)) {
            f <- match(pixels$sample_id[i], zone_fields$sample_id)
            calc <- h$coverage_of(h$make_pixel_squares(pixels[i], crs, final$pixel_size_m), zone_fields[f, ])
            check_number <- check_number + 1L
            checks[[check_number]] <- data.table(observation_id = pixels$observation_id[i], stored_pct = pixels$coverage_pct[i], 
                reconstructed_pct = calc)
            if (abs(calc - pixels$coverage_pct[i]) > 0.01) 
                stop("Test geometry/grid reproduction failed.")
        }
        field_rows <- split(zone_rows, pixels$sample_id[zone_rows])
        for (name in names(field_rows)) {
            rows <- field_rows[[name]]
            f <- match(name, zone_fields$sample_id)
            if (!st_is_empty(cores[f, ])) {
                squares <- h$make_pixel_squares(pixels[rows], crs, final$pixel_size_m)
                set(pixels, rows, "buffered_coverage_pct", h$coverage_of(squares, cores[f, ]))
            }
        }
        message("Calculated reserved-test coverage: ", crs)
    }
    list(pixels = pixels, footprint_checks = rbindlist(checks))
}

test_predictors <- function(project_dir, pixels, final) {
    ids <- c("observation_id", "sample_id", "Year", "Classname")
    schema <- final$predictor_schema
    features <- final$requested_features
    raw <- copy(pixels[, ..ids])
    verify_labels <- function(x) {
        stopifnot(!anyDuplicated(x$observation_id))
        j <- match(x$observation_id, raw$observation_id)
        stopifnot(!anyNA(j), all(x$sample_id == raw$sample_id[j]), all(x$Classname == raw$Classname[j]), all(x$Year == 
            raw$Year[j]))
    }
    embedding <- fread(file.path(project_dir, "data/raw/embeddings/PixelEmbeddings_GTE50_2023_2025.csv"), select = c(ids, 
        "embedding_status", schema$embeddings))
    embedding <- embedding[observation_id %in% raw$observation_id]
    verify_labels(embedding)
    embedding[, `:=`(embedding_complete, !is.na(embedding_status) & embedding_status == "complete" & Reduce(`&`, 
        lapply(.SD, is.finite))), .SDcols = schema$embeddings]
    j <- match(raw$observation_id, embedding$observation_id)
    available <- embedding$embedding_complete[j]
    available[is.na(available)] <- FALSE
    emb_features <- intersect(features, schema$embeddings)
    for (f in emb_features) set(raw, j = f, value = embedding[[f]][j])
    rm(embedding)
    sentinel_features <- intersect(features, c(schema$sentinel1, schema$sentinel2))
    paths <- c(file.path(project_dir, "data/raw/sentinel/Monthly_Sentinel_2023_v3_Local.csv"), file.path(project_dir, 
        "data/raw/sentinel/Monthly_Sentinel_2024_v3_Local.csv"), file.path(project_dir, "data/interim/Monthly_Sentinel_2025_All_Classes.rds"))
    tables <- lapply(paths, function(path) {
        if (grepl("[.]rds$", path)) {
            x <- as.data.table(readRDS(path))
            x <- x[, c(ids, sentinel_features), with = FALSE]
        }
        else x <- fread(path, select = c(ids, sentinel_features))
        x <- x[observation_id %in% raw$observation_id]
        verify_labels(x)
        x[, c("observation_id", sentinel_features), with = FALSE]
    })
    sentinel <- rbindlist(tables)
    stopifnot(!anyDuplicated(sentinel$observation_id))
    j <- match(raw$observation_id, sentinel$observation_id)
    for (f in sentinel_features) set(raw, j = f, value = sentinel[[f]][j])
    availability <- data.table(observation_id = raw$observation_id, embedding_complete = available, sentinel_record_present = !is.na(j))
    availability[, `:=`(predictor_eligible, embedding_complete & sentinel_record_present)]
    stopifnot(all(features %in% names(raw)))
    list(raw = raw, availability = availability)
}

evaluate_test <- function(project_dir, split, paths, h, current_split_path) {
    if (!file.exists(paths$model)) 
        stop("Fit and save the selected final development model first.")
    final <- readRDS(paths$model)
    verify_hashes(final$input_md5)
    stopifnot(identical(final$split_id, split$design_id), identical(normalizePath(final$split_path), normalizePath(current_split_path)))
    requested <- list(learner = selected_learner, experiment = selected_experiment, weighting = selected_weighting)
    for (key in names(requested)) if (!is.null(requested[[key]]) && !identical(requested[[key]], final$selection[[key]])) 
        stop("Selection differs from the saved final model.")
    assessment_path <- file.path(paths$report, "Test_Evaluation.rds")
    if (file.exists(assessment_path)) {
        previous <- readRDS(assessment_path)
        if (!identical(previous$final_model_md5, tools::md5sum(paths$model))) 
            stop("Existing test assessment belongs to another model.")
        message("Assessment already saved; inspect existing results. No repeat prediction performed.")
        return(invisible(NULL))
    }
    coverage <- test_coverage(project_dir, split, final, h)
    predictors <- test_predictors(project_dir, coverage$pixels, final)
    pixels <- coverage$pixels
    j <- match(pixels$observation_id, predictors$availability$observation_id)
    pixels[, `:=`(predictor_eligible, predictors$availability$predictor_eligible[j])]
    pixels[, `:=`(unbuffered_eligible, coverage_pct >= 50 & predictor_eligible)]
    pixels[, `:=`(buffered_eligible, buffered_coverage_pct > 0 & buffered_coverage_pct >= final$settings$minimum_coverage_pct & 
        predictor_eligible)]
    field_counts <- pixels[, .(baseline_pixels = .N, geometric_buffer_pixels = sum(buffered_coverage_pct >= final$settings$minimum_coverage_pct), 
        predictor_eligible_pixels = sum(predictor_eligible), unbuffered_pixels = sum(unbuffered_eligible), buffered_pixels = sum(buffered_eligible)), 
        by = .(sample_id, Year, Classname)]
    all_fields <- split$field_assignments[partition == "test", .(sample_id, Year, Classname)]
    field_counts <- merge(all_fields, field_counts, by = c("sample_id", "Year", "Classname"), all.x = TRUE)
    columns <- setdiff(names(field_counts), c("sample_id", "Year", "Classname"))
    for (f in columns) set(field_counts, which(is.na(field_counts[[f]])), f, 0L)
    results <- list()
    scores <- list()
    per_class <- list()
    for (view in c("buffered", "unbuffered")) {
        flag <- paste0(view, "_eligible")
        ids <- pixels[get(flag) == TRUE, observation_id]
        rows <- match(ids, predictors$raw$observation_id)
        if (!length(rows)) 
            stop("No evaluable pixels for test view: ", view)
        probs <- h$predict_one(final$fitted, predictors$raw, rows, final$fit_settings$prediction_batch_size)
        predictions <- h$prediction_tables(predictors$raw, rows, probs, final$fitted$classes)
        metrics <- list(pixel = h$score_predictions(predictions$pixel, final$fitted$classes), field = h$score_predictions(predictions$field, 
            final$fitted$classes))
        results[[view]] <- list(predictions = predictions, metrics = metrics)
        for (level in c("field", "pixel")) {
            mm <- metrics[[level]]
            scores[[paste(view, level)]] <- data.table(view = view, level = level, records = if (level == "field") 
                nrow(predictions$field)
            else nrow(predictions$pixel), accuracy = mm$accuracy, macro_f1 = mm$macro_f1, balanced_accuracy = mm$balanced_accuracy)
            cc <- copy(mm$per_class)
            cc[, `:=`(view = view, level = level)]
            per_class[[paste(view, level)]] <- cc
        }
    }
    common <- intersect(results$buffered$predictions$field$sample_id, results$unbuffered$predictions$field$sample_id)
    common_metrics <- lapply(results, function(result) {
        if (!length(common)) 
            return(NULL)
        h$score_predictions(result$predictions$field[sample_id %in% common], final$fitted$classes)
    })
    common_scores <- rbindlist(lapply(names(common_metrics), function(view) {
        mm <- common_metrics[[view]]
        if (is.null(mm)) 
            return(NULL)
        data.table(view = view, fields = length(common), accuracy = mm$accuracy, macro_f1 = mm$macro_f1, balanced_accuracy = mm$balanced_accuracy)
    }))
    scores <- rbindlist(scores)
    per_class <- rbindlist(per_class)
    coverage_summary <- field_counts[, .(assigned_test_fields = .N, baseline_pixels = sum(baseline_pixels), unbuffered_fields = sum(unbuffered_pixels > 
        0), unbuffered_pixels = sum(unbuffered_pixels), buffered_fields = sum(buffered_pixels > 0), buffered_pixels = sum(buffered_pixels)), 
        by = .(Year, Classname)]
    assessment <- list(selection = final$selection, final_model_path = paths$model, final_model_md5 = tools::md5sum(paths$model), 
        results = results, scores = scores, per_class = per_class, common_field_ids = common, common_field_metrics = common_metrics, 
        common_field_scores = common_scores, coverage_summary = coverage_summary, field_eligibility = field_counts, 
        pixel_eligibility = pixels, footprint_checks = coverage$footprint_checks, predictor_availability = predictors$availability, 
        provenance = list(script_md5 = tools::md5sum(file.path(project_dir, "scripts/assessment/07_Fit_Final_Model_And_Evaluate_Test.R")), 
            input_md5 = final$input_md5, session_info = capture.output(sessionInfo())), interpretation = "Two overlapping eligibility views of the same held-out fields, not independent assessments or an edge-only comparison")
    saveRDS(assessment, assessment_path)
    fwrite(scores, file.path(paths$report, "Test_Metrics.csv"))
    fwrite(per_class, file.path(paths$report, "Test_Class_Metrics.csv"))
    fwrite(coverage_summary, file.path(paths$report, "Test_Coverage_By_Year_Class.csv"))
    fwrite(field_counts, file.path(paths$report, "Test_Field_Eligibility.csv"))
    grDevices::pdf(file.path(paths$report, "Test_Confusion_Matrices.pdf"), width = 12, height = 9)
    tryCatch({
        for (view in names(results)) for (level in c("field", "pixel")) print(h$confusion_plot(results[[view]]$metrics[[level]]$confusion, 
            paste("Reserved geographic test", view, level, sep = " / ")))
    }, finally = grDevices::dev.off())
    plot_data <- melt(per_class[level == "field"], id.vars = c("Classname", "view"), measure.vars = c("producer_accuracy", 
        "user_accuracy", "f1"), variable.name = "metric", value.name = "score")
    p <- ggplot(plot_data, aes(Classname, score, color = view)) + geom_point(position = position_dodge(0.4), na.rm = TRUE) + 
        facet_wrap(~metric) + theme_bw() + coord_flip(ylim = c(0, 1)) + labs(title = "Reserved test: field-level class metrics", 
        x = NULL, y = "Score", color = "Pixel eligibility")
    ggsave(file.path(paths$report, "Test_Field_Class_Metrics.pdf"), p, width = 13, height = 8)
    writeLines(c("# Reserved geographic test assessment", table_text(scores), "Same selected fitted model in both views. No test-based refitting, tuning or preprocessing.", 
        "Unbuffered means original >=50% candidates, after reference and common predictor eligibility checks.", 
        "Buffered means the same candidates filtered by the selected inward-buffer coverage rule.", "Views share pixels/fields and can have different field/class composition; they are not independent.", 
        "Their difference alone does not isolate boundary effects. Paired common-field metrics are in the RDS.", 
        "Common cohort requires complete embeddings and a Sentinel record, even for Sentinel-only final models.", 
        "Report losses and classes without reference support; do not replace excluded test fields.", "Macro-F1 averages classes present in the reference view; predictions outside that subset remain errors.", 
        "Maximum probability is not a calibrated uncertainty guarantee.", "The test concerns held-out geography across represented years, not unseen-year temporal transfer.", 
        "Model/method changes after inspecting this assessment require disclosure; this is not another tuning set.", 
        "", "## Same evaluable fields in both views", table_text(common_scores), "", "## Eligibility by year and class", 
        table_text(coverage_summary)), file.path(paths$report, "Test_Assessment.md"))
    print(scores)
    message("Saved reserved test assessment: ", paths$report)
}

