# Small fixed-setting learning curves. Does not execute or change Script 06.
library(data.table)
library(mlr3)
library(mlr3learners)
library(mlr3pipelines)
library(sf)
library(ggplot2)
source(file.path(getwd(),"scripts/lib/Mlr3_Training_Engine.R"))
source(file.path(getwd(),"scripts/lib/Predictor_Cache.R"))
source(file.path(getwd(),"scripts/lib/Development_Training_Workflow.R"))
source(file.path(getwd(),"scripts/lib/Class_Budget_Screening.R"))

# Editable screening settings. First run check; then set run_mode to "run".
run_mode <- "run"
screen_label <- "class_budget_screen_embeddings_v1"
screen_pool_ids <- c(spatial="training_pool_01",temporal="training_pool_12",
                     spatio_temporal="training_pool_13")
# Temporal/spatio-temporal examples train on 2025, which contains all 11 classes.
class_budgets <- c(1000L,2000L,5000L)
experiments <- c(
  "embeddings"
  # , "sentinel1_sentinel2"
)
# Later inputs: uncomment above and use a NEW screen_label to preserve this run.
learners <- c("random_forest","xgboost","svm_linear")
fixed_parameters <- list(
  random_forest=list(mtry.ratio=.5,min.node.size=5L,sample.fraction=.8),
  xgboost=list(eta=.05,max_depth=4L,min_child_weight=1,subsample=.8,
               colsample_bytree=.8,nrounds=250L),
  svm_linear=list(cost=1))
seed <- 123L
n_threads <- max(1L,min(4L,as.integer(parallelly::availableCores())-1L))
rf_num_trees <- 500L

run_class_budget_screen(list(mode=run_mode,label=screen_label,pool_ids=screen_pool_ids,
  budgets=class_budgets,experiments=experiments,learners=learners,
  parameters=fixed_parameters,seed=seed,threads=n_threads,rf_trees=rf_num_trees))
