# Sampling invariants only: no learner fitting.
library(data.table)
library(mlr3)
source('scripts/lib/Mlr3_Training_Engine.R')
source('scripts/lib/Sampling_Allocation_Comparison.R')
d <- rbindlist(list(
  data.table(Classname='Maize',sample_id=rep(paste0('m',1:12),each=20)),
  data.table(Classname='Cowpea',sample_id=rep(c('c1','c2'),each=2)),
  data.table(Classname='Rice',sample_id=c(rep('large',50),paste0('small',1:10)))))
d[,`:=`(observation_id=paste0('p',seq_len(.N)),x=seq_len(.N))]
task <- make_development_task(d,'x',sort(unique(d$Classname)))
set.seed(8); old <- .Random.seed
z <- allocation_rows(task,20L,123L,.5)
stopifnot(identical(old,.Random.seed),identical(z$rows,allocation_rows(task,20L,123L,.5)$rows),
  !identical(z$rows,allocation_rows(task,20L,456L,.5)$rows),!anyDuplicated(z$rows),
  all(z$counts$pixels==c(4,20,20)))
a <- allocation_audit(task,z$rows)
stopifnot(a[Classname=='Cowpea',selected_fields]==2,
  a[Classname=='Maize',selected_fields]==6,
  a[Classname=='Maize',maximum_pixels_per_field]<=4,
  a[Classname=='Rice',selected_pixels]==20)
stopifnot(identical(allocation_rows(task,20L,123L,1)$rows,field_budget_rows(task,20L,123L)$rows))
# Existing sampler rejects over-budget field counts; alternatives remain feasible.
stopifnot(inherits(tryCatch(allocation_rows(task,10L,123L,1),error=identity),'error'),
  all(allocation_rows(task,10L,123L,.25)$counts$pixels==c(4,10,10)))
# Non-contiguous training rows must retain global task IDs; never validation IDs.
filtered <- task$clone(deep=TRUE);filtered$filter(task$row_ids[seq(2,nrow(d),by=2)])
stopifnot(all(allocation_rows(filtered,10L,123L,.5)$rows %in% filtered$row_ids))
cat('PASS: budgets, baseline equivalence, scarce classes, field spread, seeds, RNG restoration and split isolation. No fits.\n')
