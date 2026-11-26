# Local data and reproducibility

## Inputs

The data and model folders are local research artifacts, excluded by `.gitignore`. They are not automatically downloaded by the scripts.

| Location | Required content |
|---|---|
| `data/raw/CropLabels_QC/` | Reference polygons and the extraction-source GeoJSON, including `sample_id`, `Year` and `Classname` |
| `data/interim/Matched_Pixel_Registry_All_Classes.csv` | Registered observations, grid CRS and original pixel-centre coordinates |
| `data/interim/Reference_Data_Review.rds` | Reviewed exclusions, geographic groups and saved training/test/embargo allocation |
| `data/interim/Development_Buffer_Diagnostics_*.rds` | Saved overall, class and class–year buffer-retention counts |
| `data/interim/Buffered_Pixel_Coverage_*.rds` | Saved 0/5/10 m footprint coverage for original registered pixels |
| `data/interim/Development_CV_*.rds` | Selected geographic folds and design evidence |
| `data/processed/Model_Data_*.rds` | Fit inputs and predefined spatial/year-transfer pools |
| `output/4b.class_budget_screen/class_budget_screen_embeddings_v1/` | Saved sampling-budget screen summaries |
| `output/6.development_models/nested_embeddings_v1/train/` | Embeddings models, evaluation artifacts and predictions |
| `output/design_comparisons/block_5000m_test_30pct_gap_250m_Seed_123_v1/` | Saved allocation comparison CSV tables |
| `output/report_20261115/` | Saved study-area PNG, count CSVs, JM output and confusion-matrix cell tables |

Original independent reference observations are from Gómez-Dans et al. (2022), https://doi.org/10.5194/essd-14-5387-2022. Administrative boundaries are GADM version 4.1. The supplied AEZ_Africa_Clip classification lacks a documented original publisher/release date; do not invent that attribution.

## Counts and interpretation

- Reference cleaning: 30 redundant field copies removed; 28 same-year conflicting pixel locations produced 56 excluded assignments. These are separate checks.
- Eligible allocation population: 5,917 fields and 522,314 pixel assignments.
- Before buffering: Training 4,028 fields / 356,599 assignments; Test 1,778 / 147,161; Embargo 111 / 18,554.
- Selected training eligibility: 2,943 fields / 302,229 assignments after 5 m buffering and ≥50% footprint coverage.
- The 10 m rule loses all 2023 soybean samples, not the pooled soybean class.
- All 64 embedding features enter the experiment. Fit-specific preprocessing uses training observations only.
- The evaluated class budget allows every field in each training subset to contribute. Full-training fitting needs a separate budget decision because maize has 1,077 fields.
- Spatial and class-budget choices were made using training data. The reserved test remains separate for final assessment.

Internal identifiers may still use `development`; report text calls this partition `training`. Historical run IDs and saved artifact names are retained to preserve provenance.

## Rebuilding and validation

Scripts `scripts/reporting/13_Render_Embeddings_Report.R` and `scripts/reporting/14_Build_Embeddings_Report.ps1` render figures and Word documents from existing evidence only. They do not train models or evaluate reserved/independent test data. Script 14 reads the current reviewed main report, preserves its narrative and refreshes embedded images and appendix references. It rebuilds the separate appendix from saved figures and backs up both Word files before replacing them. Save and close the documents before running it. Narrative changes remain manual and must be checked against saved summaries.

The report builder requires Windows PowerShell, .NET and Microsoft Word for pagination. Both current Word files under reports/ must exist. Word page references must be refreshed after layout changes. R figure rendering requires `data.table`, `ggplot2`, `sf` and base `grid`. The actual field-buffer illustration also needs the original geometries and registry.

Validation for this revision includes R/PowerShell syntax checks, count consistency checks, valid XML in the Word packages, figure-reference checks and visual review of the key plots. A complete fresh end-to-end analysis was not rerun. Package versions are recorded, but a tested dependency lockfile and automated acquisition of original data are not supplied.

## Publication preparation

`.gitignore` excludes raw/intermediate/model data, archives, scratch code and session files. The sharing copy is grouped under `reports/`; its Word documents, figures and aggregate tables are included. All working outputs under `output/` remain ignored. Historical outputs and backups remain local. Redundant per-figure PDFs were removed from the current report figure folders; current renderers save PNGs only. No open-source licence has been selected. Local Git preparation is separate from the user-run GitHub push; see GitHub_Setup.md.


## Grouped script paths

See [Workflow.md](Workflow.md) and [Script_Index.md](Script_Index.md). Historical run inputs and manifests are unchanged. Code-path updates can change fingerprints; do not bypass a mismatch to resume a historical run. The pre-grouping script backup is local under `archive/reorganisation_20261124/scripts_before_grouping/`.

## Separate drive handover

The separate handover contains the complete data/ and output/ folders, keeping those paths inside ghana-crop-type-mapping_data-and-results_2026-11-26.zip. Extract them into the GitHub project root so they sit beside scripts/. The local archive is not part of this handover. Use the current repository scripts and saved results; exact continuation of historical runs remains subject to the fingerprint limitations above.
