# External reference preparation only. No model training or accuracy evaluation.
library(sf)
library(data.table)
source('scripts/lib/Postdevelopment_Workflow.R')
source('scripts/lib/Predictor_Cache.R')
source('scripts/lib/GEE_Upload_Files.R')
run_mode <- 'check' # 'prepare' writes local geometry CSVs for manual GEE upload.
main <- function(run_mode = 'check') {
  stopifnot(run_mode %in% c('check','prepare'))
  cfg<-read_workflow_settings();paths<-postdevelopment_paths(cfg)
  a<-st_make_valid(st_transform(st_zm(st_read(cfg$study_area,quiet=TRUE)),32630))
  sources<-list(`2020`=cfg$reference_2020,`2021`=cfg$reference_2021)
  mapping<-c(maiz='Maize',maize='Maize',grou='Groundnut',groundnut='Groundnut',
    cowp='Cowpea',cowpea='Cowpea',sorg='Sorghum',sorgum='Sorghum',sorghum='Sorghum',
    rice='Rice',soyb='Soybean',soya='Soybean',soyabean='Soybean',soybean='Soybean')
  summary<-list();layers<-list()
  for(year in names(sources)) {
    p<-st_read(sources[[year]],quiet=TRUE)
    label<-if(year=='2020')p$CropType else p$Crop
    p$Classname<-unname(mapping[tolower(trimws(label))])
    p$Year<-as.integer(year);p$reference_id<-sprintf('Gomez_%s_%04d',year,seq_len(nrow(p)))
    p$sample_id<-p$reference_id
    p$reference_kind<-if(year=='2020')'point' else 'polygon'
    q<-st_make_valid(st_transform(st_zm(p),32630))
    inside<-lengths(st_intersects(q,a))>0
    summary[[year]]<-data.table(Year=as.integer(year),original_class=label,
      Classname=p$Classname,intersects_area=inside)[,
        .(records=.N,inside_study_area=sum(intersects_area)),by=.(Year,original_class,Classname)]
    q<-q[inside & !is.na(p$Classname),]
    layers[[year]]<-q[,c('reference_id','sample_id','Year','Classname','reference_kind')]
  }
  print(rbindlist(summary))
  if(run_mode=='check') {
    message('CHECK ONLY: candidate class mappings. Confirm survey years/class definitions in Workflow_Settings.R before prepare; no export or scoring.')
    return(invisible(NULL))
  }
  # Geometry preparation is not model assessment. Preserve pending review flags
  # rather than blocking reversible extraction or silently confirming decisions.
  geography_pending <- is.na(cfg$independent_geography_policy)
  geography_policy <- if(geography_pending) 'report_only' else cfg$independent_geography_policy
  stopifnot(geography_policy %in% c('exclude_overlap','report_only'))
  if(geography_pending) message('Extraction preparation retains and flags shared training locations; assessment geography policy remains pending.')
  prepared<-read_current_prepared();metadata<-prepared$model$field_metadata
  train_ids<-metadata[Year %in% cfg$training_years,sample_id]
  if(file.exists(paths$model))train_ids<-readRDS(paths$model)$training_sample_ids
  source<-st_read('data/raw/CropLabels_QC/CropLabels_QC_Extraction_Source.geojson',quiet=TRUE)
  train_geom<-st_make_valid(st_transform(source[match(train_ids,source$sample_id),],32630))
  out<-'data/interim/independent_prepared';dir.create(out,recursive=TRUE,showWarnings=FALSE)
  targets <- file.path(out,c(paste0('GomezDans_',c(2020,2021),'_Reviewed.geojson'),
    paste0('GomezDans_',c(2020,2021),'_GEE.csv'),'Study_Area_Reviewed.geojson',
    'Study_Area_GEE.csv','Reference_Preparation.rds'))
  if(any(file.exists(targets)))stop('Prepared files already exist; inspect them before creating another version.')
  write_upload_csv <- function(layer,path) {
    d <- as.data.table(st_drop_geometry(layer))
    d[, .geo := st_as_text(st_geometry(layer),digits=16)]
    fwrite(d,path,na='')
    back <- fread(path)
    stopifnot(nrow(back)==nrow(layer),all(st_equals_exact(st_as_sfc(back$.geo,crs=4326),
      st_geometry(layer),par=1e-10,sparse=FALSE)[cbind(seq_len(nrow(layer)),seq_len(nrow(layer)))]))
  }
  ledgers<-list();exported<-list()
  for(year in names(layers)) {
    q<-layers[[year]]
    equal<-st_equals(q)
    duplicate<-vapply(seq_along(equal),function(i)
      any(equal[[i]]<i & q$Classname[equal[[i]]]==q$Classname[i]),logical(1))
    conflicts<-vapply(seq_along(equal),function(i)any(q$Classname[equal[[i]]]!=q$Classname[i]),logical(1))
    # Interior-interior intersection: positive shared area for polygons;
    # points inside training fields. Boundary touching alone is not overlap.
    overlap<-lengths(st_relate(q,train_geom,pattern='T********'))>0
    eligible<-!duplicate & !conflicts & !st_is_empty(q) &
      if(geography_policy=='exclude_overlap')!overlap else TRUE
    ledgers[[year]]<-data.table(reference_id=q$reference_id,Year=q$Year,Classname=q$Classname,
      exact_same_class_duplicate=duplicate,exact_geometry_label_conflict=conflicts,
      shares_training_ground=overlap,eligible=eligible)
    export<-st_transform(q[eligible,],4326)
    target<-file.path(out,paste0('GomezDans_',year,'_Reviewed.geojson'))
    if(file.exists(target))stop('Prepared export exists; use a new output version after reviewing differences: ',target)
    st_write(export,target,quiet=TRUE)
    write_upload_csv(export,file.path(out,paste0('GomezDans_',year,'_GEE.csv')))
    exported[[year]]<-export
  }
  study_target<-file.path(out,'Study_Area_Reviewed.geojson')
  if(!file.exists(study_target))st_write(st_transform(a,4326),study_target,quiet=TRUE)
  write_upload_csv(st_transform(a,4326),file.path(out,'Study_Area_GEE.csv'))
  ledger<-rbindlist(ledgers)
  fwrite(ledger,file.path(out,'Reference_Eligibility.csv'))
  counts <- ledger[,.(candidate_records=.N,duplicate_records=sum(exact_same_class_duplicate),
    conflicting_label_records=sum(exact_geometry_label_conflict),
    shares_training_ground=sum(shares_training_ground),exported_records=sum(eligible)),by=.(Year,Classname)]
  fwrite(counts,file.path(out,'Preparation_Counts.csv'));print(counts)
  source_paths <- c(unlist(sources),cfg$study_area)
  source_files <- unlist(lapply(source_paths,function(p) {
    stem <- tools::file_path_sans_ext(p)
    candidates <- paste0(stem,c('.shp','.shx','.dbf','.prj','.cpg'))
    candidates[file.exists(candidates)]
  }),use.names=FALSE)
  commit_new_rds(list(ledger=ledger,training_sample_ids=train_ids,
    geometry_policy=geography_policy,geography_policy_pending=geography_pending,
    reference_years_confirmed=cfg$independent_reference_years_confirmed,
    class_mapping_confirmed=cfg$independent_class_mapping_confirmed,
    class_mapping=mapping,source_year_basis=c(`2020`='2020 survey dates and dataset identity',`2021`='2021 dataset identity; final metadata confirmation pending'),
    reference_ids=unlist(lapply(exported,`[[`,'reference_id')),
    source_md5=tools::md5sum(source_files),
    no_predictions_or_accuracy=TRUE),file.path(out,'Reference_Preparation.rds'))
  write_gee_shapefile_uploads(out)
  message('Local ZIP uploads prepared. Upload them manually to GEE and replace asset placeholders; no exports were submitted.')
}
main(run_mode)
