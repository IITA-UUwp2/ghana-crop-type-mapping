Historical review notes retained for context. For current paths and instructions, start with [Workflow.md](Workflow.md). Status statements below may reflect earlier review stages.

# Review package: next stages

Prepared 28 October 2026. No final model, reserved-test score, external-test score or prediction map has been produced by this preparation.

## What is ready

| File | Role | Default |
|---|---|---|
| `Workflow_Settings.R` | One place for experiment, learner, final budget, model label, source checks and review decisions | Decisions pending |
| `07_Fit_Final_Model_And_Evaluate_Test.R` | Native mlr3 final development tuning/refit; separate reserved-test assessment | `check` |
| `07B_Prepare_Independent_Reference.R` | Review mappings, duplicate/conflict flags and shared training geography; local GEE-upload GeoJSON preparation | `check` |
| `js/01_Prepare_External_And_Map_Predictors.js` | Annual availability/provenance checks; matching-year external extraction or study-area tile exports | `MODE='check'; JOB='availability'` |
| `07C_Evaluate_Independent_Data.R` | Apply the saved model to reviewed 2020/2021 predictor tables, without tuning | `check` |
| `08_Predict_Crop_Map.R` | Apply the same saved model to native-grid study-area tiles | `check` |
| `09_Draw_Workflow_Overview.R` | Current colour workflow figure: PDF, SVG and PNG | Documentation only |
| `10_Render_Workflow_Reports.R` | One entry point for visual reports from saved results | Reports only |

The final fitting and assessment scripts use the same current `FieldBudgetLearner`/mlr3 pipeline as Script 06. They do not import or execute Script 06's main routine. No manual parameter-search loop was introduced.

## Decisions needed before execution

### Sampling allocation comparison (pending)

Before changing the final sampling policy, use `06C_Compare_Sampling_Allocation.R`.
The default `run_mode='check'` fits no models and writes class-level sampling counts
and full-development feasibility to `output/4c.sampling_allocation/allocation_embeddings_v1/check`.

The fixed class budget is 1,000. Compare the existing every-field baseline with
two candidate allocations starting with half or a quarter of the eligible field
count (bounded by the budget), selected at random separately within each class.
Add further randomly ordered fields if their combined pixel capacity cannot
reach the budget. Sample pixels randomly within selected fields and allocate
in rounds: first pixels, then second pixels, etc., until the class budget is met.
This prevents a few large fields from filling the budget while other selected
fields still have unused allowances. Classes with <=1,000 eligible pixels retain
all their pixels, irrespective of policy. These fractions are comparison settings,
not accepted final choices or literature-prescribed values.

`run_mode='smoke'` uses pools 01 (spatial), 12 (temporal 2025) and 13
(spatio-temporal 2025), one sampling seed and all three learners.
`run_mode='run'` covers all 15 pools, sampling seeds 123/456/789 and all three
learners. Separate mode folders prevent smoke results being mistaken for a full
comparison. Review the saved workload before fitting; the full run has 405 jobs.
Both modes use existing inner validation arrangements, unchanged gaps, fixed
learner parameters from 06A and inverse-frequency weighting recalculated from
selected training pixels. There is no hyperparameter search in this comparison.
No reserved-test, independent-test or map predictions are made.

The sampler is applied to training rows before native mlr3 custom resampling.
The existing learner receives only those sampled rows with its additional
sampling disabled; its training-only imputation, scaling and class weighting
remain intact. The production sampler and previous output files are unchanged.
Saved evidence includes field/pixel contribution counts and weights, sampled
training IDs, unchanged validation IDs, field predictions, field/pixel F1 and OA,
class precision/recall/F1, runtime and boxplots of per-pool means across sampling
seeds. Seeds and overlapping pools are dependent; plot variation is descriptive,
not evidence from independent replicates. No selection occurs automatically.

The existing baseline remains infeasible for final full-development fitting at
1,000 because Maize has 1,077 fields. The alternatives explicitly allow some
fields to be omitted. Neither a revised participation rule nor a larger final
budget has been selected. Final fitting still stops under the existing guard.

1. Confirm whether the embeddings-only development findings support proceeding, or whether Sentinel comparisons should come first. Learner remains a placeholder; none is chosen automatically.
2. Confirm final training years. The current proposal is all development reference years, 2023-2025.
3. Decide the final class budget: full development contains **1,077 Maize fields**. A cap of 1,000 cannot retain at least one pixel from every final training field. The earlier 1,000 cap was feasible for smaller outer pools. Set a reviewed cap >=1,077, or explicitly revise the field-participation policy. Code does not silently increase it. Final tuning must use the cap used for the final refit.
4. Verify actual embedding source calendar years and dataset compatibility. Google's currently visible catalogue lists 2017-2024, whereas local extracts carry 2025 labels. This discrepancy does **not** by itself prove the local data wrong; the live GEE collection and extraction provenance must settle it. No year substitution is allowed.
5. Confirm the independent reference class mapping and campaign years; decide whether shared training geography is excluded or merely flagged. These are separate source-year transfer assessments, not direct validation of the 2025 map.
6. Confirm 2025 map production, conditional on verified same-year predictors. If source imagery is unavailable, revisit the target year rather than re-label another year's image.

## External data and provenance

We already had the local GomezDans layers. Original published files were additionally downloaded from [Zenodo, DOI 10.5281/zenodo.6632083](https://zenodo.org/records/6632083) into `data/raw/external_sources/GomezDans_2022/`, with the published MD5 checksums verified. The [dataset paper](https://essd.copernicus.org/articles/14/5387/2022/) documents 2020/2021 campaigns.

- Official 2020: 518 points. Local layer: 516. The 516 local geometries match published records; both additional original records fall outside the study area. No extra in-area reference is missing on this geometric check.
- Official 2021: 375 multipolygons; all 375 match the local layer geometrically.
- Candidate common labels: Maize, Groundnut, Cowpea, Sorghum, Rice, Soybean. Other labels are not automatically collapsed into OtherCrops.
- Existing in-area counts before cleaning: 351 common-class point records (2020), 364 common-class polygon records (2021). Exact duplicates, ambiguous native pixels and shared geography can reduce evaluable counts.
- The study boundary is repaired as a working copy; original files are preserved.

Matching predictors still need to be extracted in the user's GEE session. The GEE file contains the inherited monthly Sentinel recipe (cloud-score threshold 0.60, SCL masks, monthly medians/indices, ASC radar features) plus native annual embeddings. It exposes all five experiment names. Exports preserve the native embedding grid; Sentinel resampling is nearest-neighbour, not new spatial detail.

Official embedding source: [Google Satellite Embedding V1 catalogue](https://developers.google.com/earth-engine/datasets/catalog/GOOGLE_SATELLITE_EMBEDDING_V1_ANNUAL). The availability mode prints actual source dates and versions for 2020, 2021, 2023, 2024 and 2025. Live GEE extraction/export has **not** been executed or validated here. Registered assets and actual task completion remain user actions.

## Execution after the actual review decision

1. Fill `Workflow_Settings.R`: learner/reason, experiment, new final label, final budget, source-verification flags and actual `francis_approved` decision. Do not mark checks complete merely to bypass a stop.
2. Run 07 in `check`, review the full-development counts, then set `run_mode='fit'` and run it yourself. This tunes with development-only geographic splits and saves a fresh full-development fit. Final inner scores are parameter-selection evidence, not independent final performance.
3. Separately set 07 to `evaluate_reserved`. The same saved model is used for 5 m interior and original >=50% boundary-inclusive pixel views. Report attrition and paired common fields. The two views overlap and do not constitute independent tests or a pure edge-only comparison.
4. Run 07B in `check`, confirm mapping/year/geography policy, then `prepare`. Upload the reviewed local GeoJSONs and study boundary to GEE yourself. No source records are silently overwritten; output names require version review if already present.
5. In the GEE file, run `JOB='availability'` first. Replace asset placeholders; choose `JOB='independent'`, one year and experiment at a time. Use `MODE='check'` before `'export'`. Start the created tasks yourself. Place downloaded tables under `independent_predictor_dir` with names `Independent_2020_<experiment>.csv` and `Independent_2021_<experiment>.csv`.
6. Run 07C in `check`, then `'evaluate'` after the required inputs and source checks are complete. Source-year class absences remain errors, never silently dropped. Sentinel missing values use the saved imputer; complete embeddings define common eligibility. Predictions outside the six reference classes still count as errors. Point and polygon assessments are kept distinct.
7. Set GEE `JOB='map'`, `YEAR=2025` and the experiment. Download native predictor GeoTIFF tiles and `Map_Source_Manifest.csv` to `map_predictor_dir`. Run 08 in `check`, then `'predict'`. Output remains in native tiles; each has class ID and maximum probability plus a separate legend. Maximum probability is not calibrated uncertainty.

## Repeating for another experiment

Use the existing common pixel IDs/partitions. In 06, change the experiment and choose a new development run label; changing only the report name does not select new pixels. Review whether the fixed budget transfers adequately. In `Workflow_Settings.R`, use the matching experiment, learner/reason, development run label, final label and predictor directories. The final-fit/test/map readers use the experiment's exact feature names. GEE source checks and native-grid metadata still apply.

Do not use reserved or external test scores to select the learner or experiment. Further refitting that includes assessed labels would create a new mapping model and must not inherit the previous model's test scores.

## Report consolidation

Use `10_Render_Workflow_Reports.R`, selecting `report_sections` as needed. Plot functions live under `scripts/lib`. Old standalone entry scripts are preserved under `archive/scripts/consolidated_report_entries_20261028`. Detailed audits were moved under `scripts/checks`; they do not train models. Existing data/model RDS files and original training fingerprints were not regenerated.

The flowchart is `output/workflow/Workflow_Overview.pdf` (also PNG and editable SVG). Francis's specific wording comments can be applied when supplied; none were invented or treated as method changes.

## Validation scope

R parsing, read-only checks and synthetic probability/label handling checks are run locally. No final model is fitted and no real test predictions are made. Full model fitting, Earth Engine server-side execution, and mapping real exported tiles remain to be exercised after review; default check modes do not certify those unexecuted operations.
