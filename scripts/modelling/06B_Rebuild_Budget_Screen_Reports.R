# Reports only: reads completed checkpoints; never fits or resumes models.
library(data.table)
library(ggplot2)
library(mlr3)
source("scripts/lib/Class_Budget_Screening.R")
screen_label <- "class_budget_screen_embeddings_v1"
directory <- file.path("output/class_budget_screen",screen_label)
config <- readRDS(file.path(directory,"Run_Manifest.rds"))$config
paths <- unlist(lapply(unname(config$pool_ids),function(pid)
  unlist(lapply(config$experiments,function(ex)
    unlist(lapply(config$learners,function(learner)
      file.path(directory,paste0(pid,"__",ex,"__",learner,"__budget_",config$budgets,".rds"))))))))
stopifnot(length(paths)>0,all(file.exists(paths)))
write_budget_screen_reports(paths,directory,config)
source('scripts/lib/Budget_Review_Plots.R')
write_budget_choice_pdf(directory)
message("Reports rebuilt from ",length(paths)," saved checkpoints. No models fitted. ",directory)
