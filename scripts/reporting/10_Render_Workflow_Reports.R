# Single entry point for saved-data visual reports. No resampling, fits, test
# evaluation or external exports. Change report_sections to render a subset.
library(data.table)
library(ggplot2)
library(sf)
report_sections <- c('starting','buffer','cv','sampling','budget','results','flowchart')
experiment_run_label <- 'nested_embeddings_v1'
budget_screen_label <- 'class_budget_screen_embeddings_v1'
source('scripts/lib/Starting_Data_Review_Plots.R')
source('scripts/lib/Buffer_Review_Plots.R')
source('scripts/lib/CV_Review_Plots.R')
source('scripts/lib/Sampling_Review_Plots.R')
source('scripts/lib/Budget_Review_Plots.R')
source('scripts/lib/Development_Result_Plots.R')
review<-readRDS('data/interim/Reference_Data_Review.rds')
tag<-tools::file_path_sans_ext(sub('^Development_Test_Split_All_Classes_','',basename(review$final_split_path)))
field_path<-'data/raw/CropLabels_QC/CropLabels_QC_Extraction_Source.geojson'
registry_path<-'data/interim/Matched_Pixel_Registry_All_Classes.csv'
if('starting' %in% report_sections)write_starting_data_review('output/1.spatial_design')
if('buffer' %in% report_sections) {
  d<-readRDS(file.path('data/interim',paste0('Development_Buffer_Diagnostics_',tag,'.rds')))
  write_buffer_review_pdf(readRDS(file.path('data/interim',basename(d$coverage_path))),d$by_class,field_path,registry_path,
    file.path('output/2.buffer_diagnostics',tag),d$overall,d$selection)
}
if('cv' %in% report_sections) {
  e<-readRDS(file.path('data/interim',paste0('Development_CV_Design_Evidence_',tag,'.rds')))
  cv<-readRDS(file.path('data/interim',paste0('Development_CV_',tag,'_',e$selection$design_id,'.rds')))
  write_cv_review_pdf(e,cv,st_read(field_path,quiet=TRUE),file.path('output/3.development_cv',tag))
}
if('sampling' %in% report_sections)write_sampling_review_pdf(file.path('output/4a.training_sampling',tag))
if('budget' %in% report_sections)write_budget_choice_pdf(file.path('output/4b.class_budget_screen',budget_screen_label))
if('results' %in% report_sections)write_development_result_pdf(file.path('output/6.development_models',experiment_run_label,'train'))
if('flowchart' %in% report_sections)source('scripts/reporting/09_Draw_Workflow_Overview.R')
message('Saved-data reports rendered. No scientific data, partitions, models or test scores were generated.')
