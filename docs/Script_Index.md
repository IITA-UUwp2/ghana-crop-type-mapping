# Script index

Run entry scripts from the project root. Numbers preserve their connection to the original workflow; not every file is a separate execution step.

## Preparation

- [00_Combine_All_Classes.R](../scripts/preparation/00_Combine_All_Classes.R)
- [01_Check_Data_And_Counts.R](../scripts/preparation/01_Check_Data_And_Counts.R)
- [02A_Spatial_Design_And_Test_Split.R](../scripts/preparation/02A_Spatial_Design_And_Test_Split.R)
- [02B_Calculate_Buffered_Pixel_Coverage.R](../scripts/preparation/02B_Calculate_Buffered_Pixel_Coverage.R)
- [02C_Compare_Development_Buffer_Options.R](../scripts/preparation/02C_Compare_Development_Buffer_Options.R)
- [03_Design_Development_CV_Folds.R](../scripts/preparation/03_Design_Development_CV_Folds.R)
- [03B_Check_Candidate_Inner_Splits.R](../scripts/preparation/03B_Check_Candidate_Inner_Splits.R)
- [03D_Save_Reviewed_CV_Choice.R](../scripts/preparation/03D_Save_Reviewed_CV_Choice.R)
- [03E_Define_Year_Transfer_Partitions.R](../scripts/preparation/03E_Define_Year_Transfer_Partitions.R)
- [04_Sample_Training_Pixels.R](../scripts/preparation/04_Sample_Training_Pixels.R)
- [05_Prepare_Model_Data.R](../scripts/preparation/05_Prepare_Model_Data.R)
- [07B_Prepare_Independent_Reference.R](../scripts/preparation/07B_Prepare_Independent_Reference.R)

## Modelling

- [06_Train_And_Evaluate_Nested_Spatial_Models.R](../scripts/modelling/06_Train_And_Evaluate_Nested_Spatial_Models.R)
- [06A_Screen_Class_Budgets.R](../scripts/modelling/06A_Screen_Class_Budgets.R)
- [06B_Rebuild_Budget_Screen_Reports.R](../scripts/modelling/06B_Rebuild_Budget_Screen_Reports.R)
- [06C_Compare_Sampling_Allocation.R](../scripts/modelling/06C_Compare_Sampling_Allocation.R)

## Assessment

- [07_Fit_Final_Model_And_Evaluate_Test.R](../scripts/assessment/07_Fit_Final_Model_And_Evaluate_Test.R)
- [07C_Evaluate_Independent_Data.R](../scripts/assessment/07C_Evaluate_Independent_Data.R)

## Mapping

- [08_Predict_Crop_Map.R](../scripts/mapping/08_Predict_Crop_Map.R)

## Reporting

- [09_Draw_Workflow_Overview.R](../scripts/reporting/09_Draw_Workflow_Overview.R)
- [10_Render_Workflow_Reports.R](../scripts/reporting/10_Render_Workflow_Reports.R)
- [13_Render_Embeddings_Report.R](../scripts/reporting/13_Render_Embeddings_Report.R)
- [14_Build_Embeddings_Report.ps1](../scripts/reporting/14_Build_Embeddings_Report.ps1)

## Shared functions

- [Budget_Review_Plots.R](../scripts/lib/Budget_Review_Plots.R)
- [Buffer_Review_Plots.R](../scripts/lib/Buffer_Review_Plots.R)
- [Class_Budget_Screening.R](../scripts/lib/Class_Budget_Screening.R)
- [CV_Review_Plots.R](../scripts/lib/CV_Review_Plots.R)
- [Development_Result_Plots.R](../scripts/lib/Development_Result_Plots.R)
- [Development_Training_Workflow.R](../scripts/lib/Development_Training_Workflow.R)
- [GEE_Upload_Files.R](../scripts/lib/GEE_Upload_Files.R)
- [Mlr3_Training_Engine.R](../scripts/lib/Mlr3_Training_Engine.R)
- [Postdevelopment_Workflow.R](../scripts/lib/Postdevelopment_Workflow.R)
- [Predictor_Cache.R](../scripts/lib/Predictor_Cache.R)
- [README_Predictor_Cache.md](../scripts/lib/README_Predictor_Cache.md)
- [Reserved_Test_Assessment.R](../scripts/lib/Reserved_Test_Assessment.R)
- [Sampling_Allocation_Comparison.R](../scripts/lib/Sampling_Allocation_Comparison.R)
- [Sampling_Review_Plots.R](../scripts/lib/Sampling_Review_Plots.R)
- [Starting_Data_Review_Plots.R](../scripts/lib/Starting_Data_Review_Plots.R)

## Checks and diagnostics

- [Check_Budget_Screening.R](../scripts/checks/Check_Budget_Screening.R)
- [Check_Development_Reports.R](../scripts/checks/Check_Development_Reports.R)
- [Check_Mlr3_Engine.R](../scripts/checks/Check_Mlr3_Engine.R)
- [Check_Postdevelopment_Workflow.R](../scripts/checks/Check_Postdevelopment_Workflow.R)
- [Check_Predictor_Cache.R](../scripts/checks/Check_Predictor_Cache.R)
- [Check_Sampling_Allocation.R](../scripts/checks/Check_Sampling_Allocation.R)
- [Check_Transfer_Scoring.R](../scripts/checks/Check_Transfer_Scoring.R)
- [Document_Completed_Development_Runs.R](../scripts/checks/Document_Completed_Development_Runs.R)
- [Review_Completed_Embeddings.R](../scripts/checks/Review_Completed_Embeddings.R)
- [Review_Embedding_Alignment.R](../scripts/checks/Review_Embedding_Alignment.R)

## Google Earth Engine

- [01_Prepare_External_And_Map_Predictors.js](../gee/01_Prepare_External_And_Map_Predictors.js)
- [02_Extract_Independent_Predictors_2021.js](../gee/02_Extract_Independent_Predictors_2021.js)
- [03_Extract_Map_Predictors_2025.js](../gee/03_Extract_Map_Predictors_2025.js)
- [04_View_Reference_Polygons_And_Pixels.js](../gee/04_View_Reference_Polygons_And_Pixels.js)
- [README.md](../gee/README.md)

## Configuration

- [Workflow_Settings.R](../scripts/Workflow_Settings.R): explicit final-fit, test and mapping decisions.

## Local archive

The superseded Scripts 11 and 12 and rough.R remain in the ignored local archive. A complete original-script backup is under archive/reorganisation_20261124/scripts_before_grouping/. No source script was deleted.

See [File_Reorganisation.csv](File_Reorganisation.csv) for every move.
