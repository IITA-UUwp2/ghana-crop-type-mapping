# A separate development-only comparison; completed runs remain unchanged.
library(data.table)
library(mlr3)
library(mlr3learners)
library(mlr3pipelines)
library(sf)
library(ggplot2)
source('scripts/lib/Mlr3_Training_Engine.R')
source('scripts/lib/Predictor_Cache.R')
source('scripts/lib/Development_Training_Workflow.R')
source('scripts/lib/Postdevelopment_Workflow.R')
source('scripts/lib/Class_Budget_Screening.R')
source('scripts/lib/Sampling_Allocation_Comparison.R')

run_mode <- 'check' # check: all counts, no fits; smoke: 3 pools/1 seed; run: all 15 pools/3 seeds.
comparison_label <- 'allocation_embeddings_v1'
experiment <- 'embeddings'
class_budget <- 1000L
sampling_seeds <- c(123L,456L,789L)
learners <- c('random_forest','xgboost','svm_linear')
# Identical to the previous fixed-setting budget screen; no new tuning search.
parameters <- list(
  random_forest=list(mtry.ratio=.5,min.node.size=5L,sample.fraction=.8),
  xgboost=list(eta=.05,max_depth=4L,min_child_weight=1,subsample=.8,colsample_bytree=.8,nrounds=250L),
  svm_linear=list(cost=1))
run_allocation_comparison(list(mode=run_mode,label=comparison_label,experiment=experiment,
  budget=class_budget,sampling_seeds=sampling_seeds,learners=learners,parameters=parameters,
  model_seed=123L,threads=max(1L,min(4L,as.integer(parallelly::availableCores())-1L))))
