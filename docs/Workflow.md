# Workflow and execution order

Open `IITA.Rproj` and run scripts from the project root. Numbered scripts are entry points; files in `scripts/lib/` are supporting functions and are not separate workflow stages. Files in `scripts/checks/` are optional checks, not steps to run before every analysis.

## 1. Reference data and training design

Run only when preparing or changing the corresponding inputs:

| Order | Entry point | Purpose |
|---|---|---|
| 1 | `scripts/preparation/00_Combine_All_Classes.R` | Combine extracted reference inputs |
| 2 | `scripts/preparation/01_Check_Data_And_Counts.R` | Initial identifier and count checks |
| 3 | `scripts/preparation/02A_Spatial_Design_And_Test_Split.R` | Reference exclusions and training/test/embargo allocation |
| 4 | `scripts/preparation/02B_Calculate_Buffered_Pixel_Coverage.R` | Coverage of original pixel footprints under inward buffers |
| 5 | `scripts/preparation/02C_Compare_Development_Buffer_Options.R` | Compare buffer retention and class support |
| 6 | `scripts/preparation/03_Design_Development_CV_Folds.R` | Candidate geographic cross-validation designs |
| 7 | `scripts/preparation/03B_Check_Candidate_Inner_Splits.R` | Check inner-split class support |
| 8 | `scripts/preparation/03D_Save_Reviewed_CV_Choice.R` | Save the reviewed cross-validation design |
| 9 | `scripts/preparation/03E_Define_Year_Transfer_Partitions.R` | Spatial, temporal and spatio-temporal partitions |
| 10 | `scripts/preparation/04_Sample_Training_Pixels.R` | Candidate field-aware class-budget samples |
| 11 | `scripts/preparation/05_Prepare_Model_Data.R` | Shared predictor table and model input specifications |

These stages have already been completed for the reported embeddings experiment. Do not rerun them merely because the scripts were moved.

## 2. Model comparison

| Entry point | Purpose |
|---|---|
| `scripts/modelling/06A_Screen_Class_Budgets.R` | Fixed-setting budget screen on three example training pools |
| `scripts/modelling/06B_Rebuild_Budget_Screen_Reports.R` | Rebuild screen reports from saved results without fitting |
| `scripts/modelling/06C_Compare_Sampling_Allocation.R` | Optional sampling-allocation comparison |
| `scripts/modelling/06_Train_And_Evaluate_Nested_Spatial_Models.R` | Nested tuning and held-out model evaluation |

Read [the budget guide](Budget_Screen_Guide.md) and [model guide](Model_Run_Guide.md). The completed embeddings run has 45 model fits and 81 evaluations. These should be read for reporting, not recomputed as part of folder organisation.

## 3. Remaining final assessment and mapping

1. Review `scripts/Workflow_Settings.R`: final learner, sampling budget, source checks and assessment policy remain explicit decisions.
2. Use `scripts/assessment/07_Fit_Final_Model_And_Evaluate_Test.R` for final fitting and the separate reserved-test assessment modes.
3. Use `scripts/preparation/07B_Prepare_Independent_Reference.R` for independent-label preparation, the `gee/` extraction scripts for corresponding-year inputs, and `scripts/assessment/07C_Evaluate_Independent_Data.R` for independent assessment.
4. Use `scripts/mapping/08_Predict_Crop_Map.R` for prediction mapping after final-model and predictor checks.

Read [the assessment guide](Assessment_Run_Guide.md). Configured checks remain in place; grouping did not select a model, approve a sampling budget or execute an assessment.

## 4. Reporting

| Entry point | Purpose |
|---|---|
| `scripts/reporting/09_Draw_Workflow_Overview.R` | Redraw only the current workflow; edit its function in Script 13 |
| `scripts/reporting/10_Render_Workflow_Reports.R` | Original saved-data diagnostic reports |
| `scripts/reporting/13_Render_Embeddings_Report.R` | Current embeddings figures, summary tables and workflow |
| `scripts/reporting/14_Build_Embeddings_Report.ps1` | Current Word report and separate appendix |

PNG figures are overwritten directly in `reports/figures/`. Working summary tables remain under `output/report_20261124/`. Script 14 requires Microsoft Word: it backs up and updates the current `reports/Embeddings_Report.docx` and `reports/Embeddings_Appendix.docx`, preserving the main narrative while refreshing images and appendix page references. Save and close both documents first. It does not create PDFs. The reviewed sharing files are under `reports/`; historical drafts and backups remain local.

## Design and terminology

Training/test allocation uses 5 km blocks, a 30% test target and a 250 m gap. The selected 5 m inward buffer and ≥50% pixel-overlap rule retain 2,943 training fields and 302,229 pixel assignments. Geographic cross-validation uses 10 km blocks, three folds and a 250 m gap. The spatial-design comparisons measured retention and class support, not predictive accuracy.

The preliminary budget screen compared 1,000/2,000/5,000 pixels per class on three example pools. The evaluated 1,000-pixel limit was feasible within the training subsets; a final fit must address all 1,077 maize fields. Final-model and test decisions remain separate from completed validation.

Reports use “training”. Historical identifiers and filenames containing `development` are retained to preserve their connection to saved artifacts.

## Reorganisation and historical fingerprints

The old-to-new path map is in [File_Reorganisation.csv](File_Reorganisation.csv). The original script tree is preserved locally under `archive/reorganisation_20261124/scripts_before_grouping/`. Superseded report scripts are under `archive/scripts/superseded_reporting/`; the scratch script is under `archive/scripts/scratch/`.

Data files, models, partitions and run manifests were not moved or rewritten. Code fingerprints may change after path updates; never modify old manifests to force checkpoint reuse. Use archived code for an exact historical continuation, or choose a new run version for a changed analysis. No model training was performed during grouping.


### Actual training/test separation map

The saved-geometry example is in `reports/figures/Training_Test_Separation_Zoom.png`. It uses the same metric CRS and original polygons as the frozen allocation. Load Script 09, then call `render_report_figure('separation')` to redraw only this map. An explicit `anchor_id` and `half_width_m` can be supplied. Figure preparation does not change the split. Editable QGIS layers are local in `data/interim/map/Training_Test_Separation_Example.gpkg`. See `reports/Training_Test_Separation_Notes.txt` for the caption, distance checks and QGIS styling.
