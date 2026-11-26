# Tiny cache-interface check only; no real predictor loading or model fitting.
library(data.table)
source(file.path(getwd(),"scripts/lib/Predictor_Cache.R"))
test_dir<-file.path(tempdir(),paste0("iita_cache_check_",Sys.getpid()))
dir.create(test_dir,recursive=TRUE,showWarnings=FALSE)
source_path<-file.path(test_dir,"source.txt");writeLines("source v1",source_path)
canonical<-data.table(observation_id=c("p1","p2"),sample_id=c("f1","f2"),Year=c(2023L,2024L),Classname=c("A","B"))
schema<-list(sentinel1="S1",sentinel2="S2",embeddings="A00")
raw<-cbind(canonical,data.table(A00=c(1,2),S1=c(3,NA_real_),S2=c(4,5)))
signature<-common_predictor_signature(source_path,canonical,schema)
first<-get_common_predictors(test_dir,signature,canonical,schema,function()raw)
second<-get_common_predictors(test_dir,signature,canonical,schema,function()stop("Cache unexpectedly rebuilt"))
stopifnot(identical(first$path,second$path),identical(lapply(first$raw,identity),lapply(second$raw,identity)))
model_path<-file.path(test_dir,"model.rds")
saveRDS(list(raw_predictor_cache_path=first$path,raw_predictor_cache_md5=first$md5),model_path)
stopifnot(identical(lapply(read_prepared_model(model_path)$raw_predictors,identity),lapply(raw,identity)))
# Input and cohort changes must invalidate the key.
writeLines("source v2",source_path)
stopifnot(!identical(signature,common_predictor_signature(source_path,canonical,schema)))
changed<-copy(canonical);changed[1,Classname:="B"]
stopifnot(!identical(signature$canonical_md5,common_predictor_signature(source_path,changed,schema)$canonical_md5))
bad<-copy(raw);bad[1,sample_id:="wrong"]
stopifnot(inherits(tryCatch(validate_common_predictors(bad,canonical,schema),error=identity),"error"))
cat("PASS: cache reuse, source/cohort invalidation, model references and ID validation. No learners fitted.\n")
