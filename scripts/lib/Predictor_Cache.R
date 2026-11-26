# Raw predictor caching only. These functions never fit preprocessing or models.
common_predictor_signature <- function(paths,canonical,schema) {
  stopifnot(all(file.exists(paths)))
  list(version="common_raw_predictors_v1",source_md5=tools::md5sum(paths),
    canonical_md5=digest::digest(lapply(canonical,identity),algo="md5"),
    schema=schema)
}
validate_common_predictors <- function(raw,canonical,schema) {
  ids<-names(canonical);features<-unique(unlist(schema,use.names=FALSE))
  stopifnot(nrow(raw)==nrow(canonical),!anyDuplicated(raw$observation_id),
    setequal(names(raw),c(ids,features)))
  for(n in ids) stopifnot(identical(raw[[n]],canonical[[n]]))
  stopifnot(all(vapply(raw[,features,with=FALSE],is.numeric,logical(1))),
    all(vapply(raw[,schema$embeddings,with=FALSE],function(x) all(is.finite(x)),logical(1))))
  invisible(TRUE)
}
get_common_predictors <- function(directory,signature,canonical,schema,builder,seed_model_path=NULL) {
  dir.create(directory,recursive=TRUE,showWarnings=FALSE)
  path<-file.path(directory,paste0("Common_Raw_Predictors_",digest::digest(signature,algo="md5"),".rds"))
  if(file.exists(path)) {
    cache<-readRDS(path)
    stopifnot(identical(cache$signature,signature))
    validate_common_predictors(cache$raw_predictors,canonical,schema)
    message("Reused cached raw predictors; no source tables joined.")
    return(list(raw=cache$raw_predictors,path=path,md5=tools::md5sum(path)))
  }
  raw<-NULL
  # Seed the first cache from a completed earlier 05 output, if it proves the
  # SAME source hashes, eligible IDs/labels and predictor columns.
  if(!is.null(seed_model_path) && file.exists(seed_model_path)) {
    previous<-tryCatch(readRDS(seed_model_path),error=function(e) NULL)
    if(!is.null(previous$raw_predictors)) {
      old<-previous$provenance$input_md5
      wanted<-signature$source_md5
      hashes_match<-!is.null(old) && all(names(wanted) %in% names(old)) &&
        identical(unname(old[names(wanted)]),unname(wanted))
      valid<-hashes_match && isTRUE(tryCatch({
        validate_common_predictors(previous$raw_predictors,canonical,schema);TRUE
      },error=function(e) FALSE))
      if(valid) {
        raw<-previous$raw_predictors
        message("Seeded predictor cache from completed model inputs; no source tables joined.")
      }
    }
    rm(previous)
  }
  if(is.null(raw)) raw<-builder()
  validate_common_predictors(raw,canonical,schema)
  temporary<-paste0(path,".partial")
  saveRDS(list(signature=signature,raw_predictors=raw),temporary)
  if(!file.rename(temporary,path)) stop("Could not commit predictor cache: ",path)
  list(raw=raw,path=path,md5=tools::md5sum(path))
}
read_prepared_model <- function(path) {
  model<-readRDS(path)
  if(is.null(model$raw_predictors)) {
    p<-model$raw_predictor_cache_path
    if(is.null(p)||!file.exists(p)) stop("Shared predictor cache missing. Rerun 05 to rebuild it.")
    stopifnot(identical(unname(tools::md5sum(p)),unname(model$raw_predictor_cache_md5)))
    cache<-readRDS(p)
    model$raw_predictors<-cache$raw_predictors
  }
  model
}
