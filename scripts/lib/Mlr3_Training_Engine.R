# Native mlr3 tuning adapter. Sourcing this file defines helpers only: no fits.
# Custom code is confined to field sampling, fit-specific weights and field score.
for(p in c("data.table","mlr3","mlr3learners","mlr3tuning","mlr3pipelines","paradox","R6"))
  if(!requireNamespace(p,quietly=TRUE)) stop("Install required package: ",p)

make_development_task <- function(raw,features,classes=sort(unique(raw$Classname))) {
  stopifnot(!anyDuplicated(raw$observation_id),all(c("sample_id","Classname") %in% names(raw)),
            all(features %in% names(raw)),!any(features %in% c("sample_id","observation_id","Year","Classname")))
  d<-data.table::copy(raw[,c("observation_id","sample_id","Classname",features),with=FALSE])
  for(n in features) {v<-d[[n]];v[!is.finite(v)]<-NA_real_;data.table::set(d,j=n,value=v)}
  d[,Classname:=factor(Classname,levels=classes)]
  if(anyNA(d$Classname)) stop("Task contains labels outside its training-year class universe.")
  task<-mlr3::TaskClassif$new("development",backend=d,target="Classname")
  task$set_col_roles("sample_id",roles="name")
  task$set_col_roles("observation_id",roles=character())
  stopifnot(setequal(task$feature_names,features))
  task
}

# Nested deterministic samples: increasing budgets reuse the initial per-field
# random order. At least one pixel per training field; no replacement.
# A budget smaller than a class's field count is INVALID, never silently raised.
field_budget_rows <- function(task,budget,seed) {
  ids<-task$row_ids
  d<-task$data(rows=ids,cols=c("sample_id","observation_id",task$target_names))
  data.table::setnames(d,task$target_names,"Classname")
  d[,row_id:=ids];data.table::setorder(d,Classname,sample_id,observation_id)
  if(budget==0L) return(list(rows=ids,counts=d[,.(pixels=.N,fields=data.table::uniqueN(sample_id)),by=Classname]))
  stopifnot(length(budget)==1L,budget>=1,budget==floor(budget))
  counts<-d[,.(pixels=.N,fields=data.table::uniqueN(sample_id)),by=Classname]
  if(any(counts$fields>budget)) stop("Class budget is below training-field count; every field must contribute.")
  old_seed<-if(exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)) get(".Random.seed",envir=.GlobalEnv) else NULL
  on.exit(if(is.null(old_seed)) {if(exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)) rm(".Random.seed",envir=.GlobalEnv)} else assign(".Random.seed",old_seed,envir=.GlobalEnv),add=TRUE)
  set.seed(seed)
  # One field at a time: give every field its first pixel. Then use a common
  # weighted random order for remaining pixels; larger remaining capacity gives
  # larger expected contribution. This preserves nested samples across budgets.
  d[,random_order:=sample.int(.N),by=sample_id]
  first<-d[random_order==1L,row_id]
  remaining<-d[random_order>1L]
  remaining[,priority:=runif(.N)]
  data.table::setorder(remaining,Classname,priority,observation_id)
  extra<-remaining[,head(row_id,max(0L,min(budget,counts[Classname==.BY$Classname,pixels])-
      counts[Classname==.BY$Classname,fields])),by=Classname]$V1
  selected<-c(first,extra)
  stopifnot(!anyDuplicated(selected),setequal(d$sample_id,d[row_id %in% selected,sample_id]))
  list(rows=selected,counts=d[row_id %in% selected,.(pixels=.N,fields=data.table::uniqueN(sample_id)),by=Classname])
}

engine_param_set <- function(name) {
  common<-list(class_budget=paradox::p_int(lower=0,default=0L,tags="train"))
  specific<-switch(name,
    random_forest=list(mtry.ratio=paradox::p_dbl(.1,1,default=.5,tags="train"),
      min.node.size=paradox::p_int(1,20,default=5L,tags="train"),
      sample.fraction=paradox::p_dbl(.6,1,default=.8,tags="train")),
    xgboost=list(eta=paradox::p_dbl(.01,.2,default=.05,tags="train"),
      max_depth=paradox::p_int(2,8,default=4L,tags="train"),
      min_child_weight=paradox::p_dbl(1,10,default=1,tags="train"),
      subsample=paradox::p_dbl(.6,1,default=.8,tags="train"),
      colsample_bytree=paradox::p_dbl(.6,1,default=.8,tags="train"),
      nrounds=paradox::p_int(100,500,default=250L,tags="train")),
    multinomial_logistic=list(decay=paradox::p_dbl(1e-6,1,default=.01,tags="train")),
    svm_linear=list(cost=paradox::p_dbl(.01,100,default=1,tags="train")),
    stop("Unknown learner: ",name))
  do.call(paradox::ps,c(common,specific))
}

expand_source_probabilities <- function(prob,classes) {
  stopifnot(all(colnames(prob) %in% classes),all(is.finite(prob)))
  out<-matrix(0,nrow=nrow(prob),ncol=length(classes),dimnames=list(NULL,classes))
  out[,colnames(prob)]<-prob
  stopifnot(all(abs(rowSums(out)-1)<1e-5))
  out
}

make_preprocessing_learner <- function(native,scale_features=FALSE) {
  graph<-mlr3pipelines::po("imputemedian") %>>% mlr3pipelines::po("removeconstants")
  if(scale_features) graph<-graph %>>% mlr3pipelines::po("scale")
  pipeline<-mlr3::as_learner(graph %>>% native)
  pipeline$predict_type<-"prob"
  pipeline
}

FieldBudgetLearner <- R6::R6Class("FieldBudgetLearner",inherit=mlr3::LearnerClassif,
  public=list(
    learner_name=NULL,weighting=NULL,settings=NULL,
    initialize=function(name,weighting="inverse_frequency",settings=list(seed=123L,n_threads=4L,
      rf_num_trees=500L,multinom_maxit=3000L)) {
      stopifnot(weighting %in% c("unweighted","inverse_frequency"))
      self$learner_name<-name;self$weighting<-weighting;self$settings<-settings
      super$initialize(id=paste0("field_budget_",name),param_set=engine_param_set(name),
        predict_types=c("response","prob"),feature_types=c("integer","numeric"),
        properties=c("twoclass","multiclass","missings"),
        packages=c("mlr3learners","mlr3pipelines"),label="Training-only field budget and class weighting")
      self$predict_type<-"prob"
    }
  ),private=list(
    .train=function(task) {
      pv<-self$param_set$values
      budget<-if(is.null(pv$class_budget)) 0L else pv$class_budget
      sampling_seed<-if(is.null(self$settings$sampling_seed)) 123L else self$settings$sampling_seed
      selected<-field_budget_rows(task,budget,sampling_seed)
      d<-task$data(rows=selected$rows,cols=c(task$feature_names,task$target_names))
      y<-d[[task$target_names]]
      observed<-sort(unique(as.character(y)))
      if(length(observed)<2L) stop("Training split contains fewer than two observed classes.")
      # Native learner sees only observed classes. Keep the source-task universe
      # in the wrapper so missing-class validation cases remain scored as errors.
      d[,(task$target_names):=factor(as.character(y),levels=observed)]
      counts<-table(factor(y,levels=observed))
      weights<-setNames(if(self$weighting=="inverse_frequency") length(y)/(length(counts)*as.numeric(counts)) else rep(1,length(counts)),names(counts))
      native<-switch(self$learner_name,
        random_forest=mlr3::lrn("classif.ranger",predict_type="prob",num.trees=self$settings$rf_num_trees,
          num.threads=self$settings$n_threads,oob.error=FALSE,seed=self$settings$seed),
        xgboost=mlr3::lrn("classif.xgboost",predict_type="prob",nthread=self$settings$n_threads,
          seed=self$settings$seed,verbosity=0),
        multinomial_logistic=mlr3::lrn("classif.multinom",predict_type="prob",MaxNWts=100000L,
          maxit=self$settings$multinom_maxit,trace=FALSE),
        svm_linear=mlr3::lrn("classif.svm",predict_type="prob",kernel="linear",scale=FALSE,type="C-classification"))
      pv$class_budget<-NULL
      native$param_set$values<-utils::modifyList(native$param_set$values,pv)
      weighted<-self$weighting=="inverse_frequency"
      if(weighted && self$learner_name=="random_forest") native$param_set$values$class.weights<-unname(weights)
      if(weighted && self$learner_name=="svm_linear") native$param_set$values$class.weights<-weights
      inner_task<-mlr3::TaskClassif$new("fit",backend=d,target=task$target_names)
      if(weighted && self$learner_name %in% c("xgboost","multinomial_logistic")) {
        d[,case_weight:=unname(weights[as.character(y)])]
        inner_task<-mlr3::TaskClassif$new("fit",backend=d,target=task$target_names)
        inner_task$set_col_roles("case_weight",roles="weights_learner")
      }
      pipeline<-make_preprocessing_learner(native,
        self$learner_name %in% c("multinomial_logistic","svm_linear"))
      pipeline$train(inner_task)
      if(self$learner_name=="multinomial_logistic") {
        terminal<-pipeline$graph$pipeops[[native$id]]$learner$model
        if(!is.null(terminal$convergence) && terminal$convergence!=0)
          stop("Multinomial optimisation did not converge; inspect iteration allowance/regularisation.")
      }
      list(pipeline=pipeline,weights=weights,sampled_rows=selected$rows,
        sample_counts=selected$counts,class_budget=budget,classes=task$class_names,
        fitted_classes=observed,missing_training_classes=setdiff(task$class_names,observed))
    },
    .predict=function(task) {
      p<-self$model$pipeline$predict_newdata(task$data(cols=task$feature_names))
      list(prob=expand_source_probabilities(p$prob,self$model$classes))
    }
  ))

# This operator only constructs the native pipeline; it never fits at source time.
`%>>%` <- mlr3pipelines::`%>>%`

MeasureFieldMacroF1 <- R6::R6Class("MeasureFieldMacroF1",inherit=mlr3::MeasureClassif,
  public=list(initialize=function() super$initialize(id="classif.field_macro_f1",range=c(0,1),
    minimize=FALSE,predict_type="prob",properties="requires_task",label="Field-level macro-F1")),
  private=list(.score=function(prediction,task,...) {
    d<-data.table::data.table(sample_id=task$data(rows=prediction$row_ids,cols="sample_id")[[1]],
      truth=as.character(prediction$truth))
    classes<-colnames(prediction$prob)
    pn<-paste0("p",seq_along(classes));d[,(pn):=data.table::as.data.table(prediction$prob)]
    if(any(d[,data.table::uniqueN(truth),by=sample_id]$V1!=1L)) stop("Field has inconsistent labels.")
    f<-d[,c(list(truth=truth[1]),lapply(.SD,mean)),by=sample_id,.SDcols=pn]
    pred<-classes[max.col(as.matrix(f[,..pn]),ties.method="first")]
    cm<-table(factor(f$truth,levels=task$class_names),factor(pred,levels=task$class_names))
    denom<-rowSums(cm)+colSums(cm)
    present<-rowSums(cm)>0
    mean((2*diag(cm)/denom)[present],na.rm=TRUE)
  }))

make_spatial_autotuner <- function(task,inner_train_sets,inner_validation_sets,name,
    budget,term_evals=20L,weighting="inverse_frequency",settings=list(seed=123L,n_threads=4L,
      rf_num_trees=500L,multinom_maxit=3000L)) {
  stopifnot(length(inner_train_sets)==length(inner_validation_sets),length(inner_train_sets)>=2L)
  for(i in seq_along(inner_train_sets)) stopifnot(!any(inner_train_sets[[i]] %in% inner_validation_sets[[i]]),
    all(c(inner_train_sets[[i]],inner_validation_sets[[i]]) %in% task$row_ids))
  resampling<-mlr3::rsmp("custom")
  resampling$instantiate(task,train_sets=inner_train_sets,test_sets=inner_validation_sets)
  learner<-FieldBudgetLearner$new(name,weighting,settings)
  learner$param_set$values$class_budget<-as.integer(budget)
  search<-switch(name,
    random_forest=paradox::ps(mtry.ratio=paradox::p_dbl(.1,1),min.node.size=paradox::p_int(1,20),sample.fraction=paradox::p_dbl(.6,1)),
    xgboost=paradox::ps(eta=paradox::p_dbl(log(.01),log(.2),trafo=exp),max_depth=paradox::p_int(2,8),
      min_child_weight=paradox::p_dbl(1,10),subsample=paradox::p_dbl(.6,1),colsample_bytree=paradox::p_dbl(.6,1),nrounds=paradox::p_int(100,500)),
    multinomial_logistic=paradox::ps(decay=paradox::p_dbl(log(1e-6),log(1),trafo=exp)),
    svm_linear=paradox::ps(cost=paradox::p_dbl(log(.01),log(100),trafo=exp)))
  mlr3tuning::auto_tuner(tuner=mlr3tuning::tnr("random_search"),learner=learner,
    resampling=resampling,measure=MeasureFieldMacroF1$new(),term_evals=term_evals,
    search_space=search,store_tuning_instance=TRUE,store_benchmark_result=FALSE)
}
