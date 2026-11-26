# Modelling entry points

The embeddings comparison is complete. This guide documents how the modelling scripts are operated; it is not an instruction to restart training. Sentinel experiments are deferred.

Run from the project root and edit `scripts/modelling/06_Train_And_Evaluate_Nested_Spatial_Models.R` deliberately:

- `run_mode = "check"`: inspect prepared data, partitions, class support and workload; no model fitting.
- `run_mode = "smoke"`: a small debugging run; its scores are not final evidence.
- `run_mode = "train"`: the configured experiment, learners and tuning budget.

The script defaults to check mode. Confirm `experiment_name`, `run_version`, class budget and learner settings before any subsequent run. Prepared inputs support embeddings and Sentinel combinations, but the report concerns embeddings only.

The embeddings run uses 15 training pools, three learners and 20 random-search candidates per learner/pool. The saved comparison comprises 45 final pool–learner fits and 81 evaluations. Field macro-F1 is the inner tuning criterion. Sampling, class weights, median imputation, constant removal and SVM scaling are calculated within the training observations of each fit.

Existing results are in `output/6.development_models/nested_embeddings_v1/train/`. Keep this historical run unchanged. Changing the run label alone does not select a different predictor cohort; inspect the experiment and prepared input configuration.

## Related scripts

- `scripts/modelling/06A_Screen_Class_Budgets.R`: preliminary fixed-setting budget screen.
- `scripts/modelling/06B_Rebuild_Budget_Screen_Reports.R`: report-only recovery from saved screen results.
- `scripts/modelling/06C_Compare_Sampling_Allocation.R`: optional allocation comparison; not required for the present report.

Read [the budget guide](Budget_Screen_Guide.md) and [workflow](Workflow.md). Grouping changed code paths and therefore may affect recorded fingerprints. Do not bypass a manifest mismatch. Retain historical artifacts and use archived code or a new run version as appropriate.
