# Apply the approved saved model to native-grid predictor tiles. No fitting.
library(data.table)
source('scripts/lib/Mlr3_Training_Engine.R')
source('scripts/lib/Postdevelopment_Workflow.R')
run_mode <- 'check' # After reviewed model and predictor downloads: 'predict'.
main <- function() {
  cfg<-read_workflow_settings();paths<-postdevelopment_paths(cfg)
  stopifnot(run_mode %in% c('check','predict'))
  files<-list.files(cfg$map_predictor_dir,pattern='[.]tif$',full.names=TRUE)
  manifest_files<-list.files(cfg$map_predictor_dir,
    pattern='^Map_Source_Manifest(_t[0-9]+)?[.]csv$',full.names=TRUE)
  if(run_mode=='check') {
    print(data.table(map_year=cfg$map_year,experiment=cfg$experiment,model_exists=file.exists(paths$model),
      predictor_tiles=length(files),manifest_exists=length(manifest_files)>0L))
    message('CHECK ONLY: no raster predictions. Never substitute another source year if the requested imagery is unavailable.')
    return(invisible(NULL))
  }
  check_review_decisions(cfg)
  if(!requireNamespace('terra',quietly=TRUE))stop('Install terra before mapping.')
  stopifnot(file.exists(paths$model),length(files)>0,length(manifest_files)>0L)
  final<-readRDS(paths$model);manifest<-unique(rbindlist(lapply(manifest_files,fread),fill=TRUE))
  stopifnot(identical(final$selection$experiment,cfg$experiment),identical(final$selection$learner,cfg$learner),
    all(manifest$source_year==cfg$map_year),all(manifest$requested_year==cfg$map_year),
    all(manifest$experiment %in% c(cfg$experiment,'sentinel1_sentinel2_embeddings')))
  exported_bands<-unique(manifest$predictor_bands)
  stopifnot(length(exported_bands)==1L,!is.na(exported_bands))
  exported_bands<-strsplit(exported_bands,'|',fixed=TRUE)[[1]]
  dir.create(paths$mapping,recursive=TRUE,showWarnings=FALSE)
  labels<-data.table(class_id=seq_along(final$fitted$classes),Classname=final$fitted$classes)
  fwrite(labels,file.path(paths$mapping,'Class_Legend.csv'))
  predict_tile<-function(model,data,...) {
    d<-as.data.table(data)
    good<-which(!is.na(d$valid_domain)&d$valid_domain==1)
    out<-data.frame(class_id=rep(NA_real_,nrow(d)),maximum_probability=rep(NA_real_,nrow(d)))
    if(length(good)) {
      newdata<-as.data.frame(d[good,model$requested_features,with=FALSE])
      for(n in names(newdata))newdata[[n]][!is.finite(newdata[[n]])|newdata[[n]]==-9999]<-NA_real_
      prob<-model$fitted$learner$predict_newdata(newdata)$prob[,model$fitted$classes,drop=FALSE]
      stopifnot(all(is.finite(prob)),all(abs(rowSums(prob)-1)<1e-5))
      out$class_id[good]<-max.col(prob,ties.method='first')
      out$maximum_probability[good]<-apply(prob,1,max)
    }
    out
  }
  for(file in files) {
    raster<-terra::rast(file)
    required<-c(final$requested_features,'valid_domain')
    # If GeoTIFF descriptions were lost, the explicit export manifest preserves
    # the original band order. Never assign model order to an unknown stack.
    if(!all(required %in% names(raster))) {
      stopifnot(terra::nlyr(raster)==length(exported_bands),
        !anyDuplicated(exported_bands),all(required %in% exported_bands))
      names(raster)<-exported_bands
    }
    stopifnot(all(required %in% names(raster)),!terra::is.lonlat(raster),all(abs(terra::res(raster)-10)<1e-5))
    raster<-raster[[required]]
    target<-file.path(paths$mapping,paste0(tools::file_path_sans_ext(basename(file)),'_predicted.tif'))
    if(file.exists(target))stop('Map tile exists; inspect it or use a new final_label: ',target)
    terra::predict(raster,final,fun=predict_tile,filename=target,overwrite=FALSE,
      na.rm=FALSE,cores=1,wopt=list(datatype='FLT4S',gdal=c('COMPRESS=LZW','TILED=YES')))
  }
  saveRDS(list(model_md5=tools::md5sum(paths$model),predictor_md5=tools::md5sum(files),
    source_manifest=manifest,year=cfg$map_year,selection=final$selection,
    note='Per-native-tile products; no averaging/resampling of embedding vectors. Maximum probability is not calibrated uncertainty.'),
    file.path(paths$mapping,'Map_Provenance.rds'))
  message('Map tiles and legend saved: ',paths$mapping)
}
main()
