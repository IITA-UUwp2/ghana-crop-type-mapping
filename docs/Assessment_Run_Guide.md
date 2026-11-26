# Final fitting, testing and independent assessment

These stages remain pending. Read [the workflow](Workflow.md) and review `scripts/Workflow_Settings.R` before enabling an action.

## Final fit and reserved test

Entry point: `scripts/assessment/07_Fit_Final_Model_And_Evaluate_Test.R`.

- `check`: inspect training counts and feasible final class budget; no fitting or test scoring.
- `fit`: tune using training-only spatial cross-validation and fit on the configured full training population, saving the model and preprocessing.
- `evaluate_reserved`: assess the saved model on reserved test data, without fitting preprocessing or selecting parameters on the test observations.

The full training set has 1,077 maize fields, so a maximum of 1,000 pixels per class cannot represent every maize field. The final learner, sampling budget and source-verification settings must be explicitly resolved. Existing decision checks remain unchanged by folder grouping.

The reserved assessment can compare 5 m interior and original ≥50% footprint-overlap views, including attrition and common-field results. These overlapping views do not isolate edge effects and do not constitute an unseen-year forecast.

## Independent references and prediction mapping

- Reference preparation: `scripts/preparation/07B_Prepare_Independent_Reference.R`.
- Earth Engine extraction: see [gee/README.md](../gee/README.md).
- Independent assessment: `scripts/assessment/07C_Evaluate_Independent_Data.R`.
- Prediction mapping: `scripts/mapping/08_Predict_Crop_Map.R`.

Confirm independent reference years, class mapping, predictor completeness and geographic-overlap policy. The final tests and map have not been generated during report preparation or folder grouping. Use a new final label for a changed analysis; historical results and manifests remain untouched.
