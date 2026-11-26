# Definitions only. No changes to the production sampler or completed runs.
allocation_rows <- function(task, budget, seed, fraction = 1) {
  stopifnot(budget > 0, budget == floor(budget), fraction > 0, fraction <= 1)
  if (fraction == 1) return(field_budget_rows(task, budget, seed))
  ids <- task$row_ids
  d <- task$data(rows=ids, cols=c('sample_id','observation_id',task$target_names))
  setnames(d, task$target_names, 'Classname')
  d[, row_id := ids]; setorder(d, Classname, sample_id, observation_id)
  old <- if (exists('.Random.seed', .GlobalEnv, inherits=FALSE)) get('.Random.seed', .GlobalEnv) else NULL
  on.exit(if (is.null(old)) {
    if (exists('.Random.seed', .GlobalEnv, inherits=FALSE)) rm('.Random.seed', envir=.GlobalEnv)
  } else assign('.Random.seed', old, .GlobalEnv))
  set.seed(seed)
  selected <- unlist(lapply(sort(unique(d$Classname)), function(cl) {
    z <- d[Classname == cl]; target <- min(budget, nrow(z))
    if (nrow(z) <= budget) return(z$row_id) # Never discard scarce class pixels.
    fields <- z[, .(capacity=.N), by=sample_id]
    fields <- fields[sample.int(nrow(fields))]
    initial <- max(1L, ceiling(min(nrow(fields), budget) * fraction))
    enough <- which(cumsum(fields$capacity) >= target)[1]
    chosen <- fields$sample_id[seq_len(max(initial, enough))]
    # Random pixels within each field; take first pixels across all selected
    # fields before taking second pixels, etc. Random ties avoid ID ordering bias.
    candidates <- z[sample_id %in% chosen]
    candidates[, within_field := sample.int(.N), by=sample_id]
    candidates[, tie := runif(.N)]
    setorder(candidates, within_field, tie)
    head(candidates$row_id, target)
  }), use.names=FALSE)
  stopifnot(!anyDuplicated(selected))
  list(rows=selected, counts=d[row_id %in% selected,
    .(pixels=.N, fields=uniqueN(sample_id)), by=Classname])
}

allocation_audit <- function(task, rows) {
  d <- task$data(rows=task$row_ids, cols=c('sample_id',task$target_names))
  setnames(d, task$target_names, 'Classname'); d[, row_id := task$row_ids]
  available <- d[, .(available_fields=uniqueN(sample_id), available_pixels=.N), by=Classname]
  per_field <- d[row_id %in% rows, .(pixels=.N), by=.(Classname,sample_id)]
  selected <- per_field[, .(selected_fields=.N, selected_pixels=sum(pixels),
    minimum_pixels_per_field=min(pixels), median_pixels_per_field=median(pixels),
    maximum_pixels_per_field=max(pixels)), by=Classname]
  out <- merge(available, selected, by='Classname')
  out[, `:=`(omitted_fields=available_fields-selected_fields,
    class_weight=sum(selected_pixels)/(.N*selected_pixels))]
  out
}

run_allocation_comparison <- function(cfg) {
  stopifnot(cfg$mode %in% c('check','smoke','run'))
  message('Reading prepared development data; no fits during planning.')
  prepared <- read_current_prepared(); model <- prepared$model
  hashes <- model$provenance$input_md5
  stopifnot(identical(unname(tools::md5sum(names(hashes))), unname(hashes)))
  cv <- readRDS(model$cv_path)
  # Identical inner geometry, source-year restrictions and gap rule as Script 06.
  signature <- list(metadata=model$field_metadata,
    rows=lapply(model$training_pools,function(p)p$training_candidate_rows),
    source_md5=tools::md5sum(file.path(getwd(),'data/raw/CropLabels_QC/CropLabels_QC_Extraction_Source.geojson')),
    settings=cv$settings, inner_rule_md5=digest::digest(deparse(body(build_pool_inner_partitions)),algo='md5'))
  cache <- file.path('data/interim',paste0('Training_Pool_Inner_',digest::digest(signature,algo='md5'),'.rds'))
  message(if(file.exists(cache)) 'Reusing saved inner partitions.' else 'Checking spatial inner partitions; no fits.')
  inner <- if(file.exists(cache)) readRDS(cache) else build_pool_inner_partitions(
    model,cv,prepared$split,sf::st_read('data/raw/CropLabels_QC/CropLabels_QC_Extraction_Source.geojson',quiet=TRUE))
  pools <- names(model$training_pools)
  seeds <- cfg$sampling_seeds
  if(cfg$mode=='smoke') { pools <- c('training_pool_01','training_pool_12','training_pool_13'); seeds <- seeds[1] }
  dir <- file.path('output/4c.sampling_allocation',cfg$label,cfg$mode)
  dir.create(dir,recursive=TRUE,showWarnings=FALSE)
  fwrite(model$pool_summary[training_pool_id %in% pools],file.path(dir,'Pool_Definitions.csv'))
  fractions <- c(existing=1, half_fields=.5, quarter_fields=.25)
  plans <- list(); audits <- list(); k <- 0L
  for(pid in pools) {
    message('Checking sampling allocations: ',pid)
    p <- model$training_pools[[pid]]; stopifnot(inner$pools[[pid]]$usable)
    raw <- model$raw_predictors[p$training_candidate_rows]
    task <- make_development_task(raw,model$experiments[[cfg$experiment]],p$source_classes)
    for(seed in seeds) for(policy in names(fractions)) {
      key <- paste(pid,seed,policy,sep='__'); splits <- inner$pools[[pid]]$splits
      train <- lapply(seq_along(splits),function(j) {
        tt <- task$clone(deep=TRUE); tt$filter(splits[[j]]$train)
        chosen <- allocation_rows(tt,cfg$budget,seed,fractions[[policy]])
        a <- allocation_audit(tt,chosen$rows)
        a[, `:=`(training_pool_id=pid,sampling_seed=seed,policy=policy,inner_round=j)]
        audits[[paste(key,j)]] <<- a
        stopifnot(!any(chosen$rows %in% splits[[j]]$validation))
        chosen$rows
      })
      plans[[key]] <- list(pool=pid,seed=seed,policy=policy,train=train,
        validation=lapply(splits,`[[`,'validation'))
    }
  }
  audit <- rbindlist(audits)
  fwrite(audit,file.path(dir,'Sampling_Counts_By_Class.csv'))
  full <- make_development_task(model$raw_predictors,model$experiments[[cfg$experiment]],sort(unique(model$raw_predictors$Classname)))
  full_audit <- rbindlist(lapply(names(fractions),function(policy) {
    z <- tryCatch(allocation_audit(full,allocation_rows(full,cfg$budget,seeds[1],fractions[[policy]])$rows),error=identity)
    if(inherits(z,'error')) return(data.table(policy=policy,status=conditionMessage(z)))
    z[,`:=`(policy=policy,status='feasible')]; z
  }),fill=TRUE)
  fwrite(full_audit,file.path(dir,'Full_Development_Feasibility.csv'))
  workload <- data.table(pools=length(pools),policies=length(fractions),sampling_seeds=length(seeds),
    learners=length(cfg$learners),jobs=length(plans)*length(cfg$learners),
    fits=sum(vapply(plans,function(p)length(p$train),integer(1)))*length(cfg$learners))
  fwrite(workload,file.path(dir,'Workload.csv')); print(workload)
  if(cfg$mode=='check') { message('CHECK ONLY: counts saved; no models fitted.'); return(invisible(workload)) }
  # Production learner uses class_budget=0 ONLY on the preselected training rows.
  # This preserves its native preprocessing and weights without sampling twice.
  manifest <- list(config=cfg,model_md5=tools::md5sum(prepared$model_path),
    plans=digest::digest(plans),code_md5=tools::md5sum(c('scripts/modelling/06C_Compare_Sampling_Allocation.R',
      'scripts/lib/Sampling_Allocation_Comparison.R','scripts/lib/Mlr3_Training_Engine.R',
      'scripts/lib/Development_Training_Workflow.R','scripts/lib/Class_Budget_Screening.R',
      'scripts/lib/Predictor_Cache.R','scripts/lib/Postdevelopment_Workflow.R')),
    packages=vapply(c('mlr3','mlr3pipelines','ranger','xgboost','e1071'),function(p)as.character(packageVersion(p)),character(1)))
  mp <- file.path(dir,'Run_Manifest.rds')
  if(file.exists(mp)) stopifnot(identical(readRDS(mp),manifest)) else saveRDS(manifest,mp)
  paths <- character()
  for(key in names(plans)) for(name in cfg$learners) {
    plan <- plans[[key]]; path <- file.path(dir,paste0(key,'__',name,'.rds')); paths <- c(paths,path)
    if(file.exists(path)) { message('Resume: ',basename(path)); next }
    p <- model$training_pools[[plan$pool]]; raw <- model$raw_predictors[p$training_candidate_rows]
    task <- make_development_task(raw,model$experiments[[cfg$experiment]],p$source_classes)
    rs <- mlr3::rsmp('custom'); rs$instantiate(task,train_sets=plan$train,test_sets=plan$validation)
    learner <- FieldBudgetLearner$new(name,'inverse_frequency',list(seed=cfg$model_seed,
      sampling_seed=plan$seed,n_threads=cfg$threads,rf_num_trees=500L,multinom_maxit=3000L))
    learner$param_set$values <- c(list(class_budget=0L),cfg$parameters[[name]])
    message('Allocation comparison: ',key,' / ',name)
    started <- proc.time()[['elapsed']]; set.seed(cfg$model_seed)
    rr <- mlr3::resample(task,learner,rs,store_models=FALSE)
    if(nrow(rr$errors)) stop('Resampling errors; inspect console. Failed job is not checkpointed.')
    metrics <- list(); classes <- list(); preds <- list()
    pp <- rr$predictions()
    for(j in seq_along(pp)) {
      tables <- transfer_prediction_tables(raw,pp[[j]]$row_ids,pp[[j]]$prob)
      preds[[j]] <- tables$field
      for(level in c('field','pixel')) {
        m <- score_transfer_view(tables[[level]],sort(unique(model$raw_predictors$Classname)),p$source_classes)
        meta <- list(training_pool_id=plan$pool,sampling_seed=plan$seed,policy=plan$policy,
          learner=name,inner_round=j,level=level)
        metrics[[paste(j,level)]] <- as.data.table(c(meta,list(macro_f1=m$macro_f1,oa=m$accuracy)))
        cm <- copy(m$per_class)
        for(n in names(meta)) set(cm,j=n,value=meta[[n]])
        classes[[paste(j,level)]] <- cm
      }
    }
    record <- list(metrics=rbindlist(metrics),class_metrics=rbindlist(classes),field_predictions=preds,
      training_observation_ids=lapply(plan$train,function(rows)raw$observation_id[rows]),
      validation_observation_ids=lapply(plan$validation,function(rows)raw$observation_id[rows]),
      elapsed_seconds=proc.time()[['elapsed']]-started,warnings=rr$warnings)
    tmp <- paste0(path,'.partial');saveRDS(record,tmp);stopifnot(file.rename(tmp,path))
    rm(rr);gc(verbose=FALSE)
  }
  records <- lapply(paths,readRDS)
  metrics <- rbindlist(lapply(records,`[[`,'metrics')); classes <- rbindlist(lapply(records,`[[`,'class_metrics'))
  fwrite(metrics,file.path(dir,'Inner_Metrics.csv')); fwrite(classes,file.path(dir,'Class_Metrics.csv'))
  runtimes <- rbindlist(lapply(records,function(z) {
    out <- unique(z$metrics[,.(training_pool_id,sampling_seed,policy,learner)])
    out[,elapsed_seconds:=z$elapsed_seconds];out
  }))
  fwrite(runtimes,file.path(dir,'Job_Runtime.csv'))
  # Average inner rounds first; show separate pools and sampling seeds.
  means <- metrics[,.(macro_f1=mean(macro_f1),oa=mean(oa)),by=.(training_pool_id,sampling_seed,policy,learner,level)]
  fwrite(means,file.path(dir,'Pool_Seed_Metrics.csv'))
  pdf(file.path(dir,'Sampling_Allocation_Comparison.pdf'),width=13,height=9)
  tryCatch(for(l in c('field','pixel')) for(n in cfg$learners) print(ggplot(means[level==l & learner==n],aes(policy,macro_f1,colour=policy))+
    geom_boxplot(outlier.shape=NA)+geom_point(position=position_jitter(width=.1,height=0,seed=123),size=1.2)+
    facet_wrap(~training_pool_id,ncol=5)+theme_minimal()+theme(axis.text.x=element_text(angle=60,hjust=1),legend.position='none')+
    labs(title=paste(n,l,'macro-F1 | class budget',cfg$budget),x=NULL,y='Inner validation macro-F1',
      caption='Points: sampling seeds; each averages existing inner rounds. Descriptive variation, not independent replicates.')),
    finally=dev.off())
  message('Complete: ',dir,'. No final training policy was selected automatically.')
}
