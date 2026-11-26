# Package existing reviewed geometries; never redo reference selection or score models.
write_gee_shapefile_uploads <- function(out) {
  root <- file.path(out,'gee_upload')
  dir.create(root,recursive=TRUE,showWarnings=FALSE)
  definitions <- c(GomezDans_2020='GomezDans_2020_Reviewed.geojson',
    GomezDans_2021='GomezDans_2021_Reviewed.geojson',Study_Area='Study_Area_Reviewed.geojson')
  for(name in names(definitions)) {
    original <- sf::st_read(file.path(out,definitions[[name]]),quiet=TRUE)
    layer <- original
    if(name=='Study_Area') {
      layer <- sf::st_sf(area_id=seq_len(nrow(original)),geometry=sf::st_geometry(original))
    } else {
      layer <- layer[,c('reference_id','sample_id','Year','Classname','reference_kind')]
      names(layer)[names(layer)=='reference_id'] <- 'ref_id'
      names(layer)[names(layer)=='reference_kind'] <- 'ref_kind'
    }
    folder <- file.path(root,name)
    dir.create(folder,recursive=TRUE,showWarnings=FALSE)
    shp <- file.path(folder,paste0(name,'.shp'))
    if(!file.exists(shp))sf::st_write(layer,shp,quiet=TRUE,layer_options='ENCODING=UTF-8')
    back <- sf::st_read(shp,quiet=TRUE)
    stopifnot(nrow(back)==nrow(original),all(sf::st_is_valid(back)),sf::st_crs(back)$epsg==4326)
    equal <- sf::st_equals(sf::st_transform(original,32630),sf::st_transform(back,32630),sparse=FALSE)
    stopifnot(all(diag(equal)))
    if(name!='Study_Area') stopifnot(identical(back$ref_id,original$reference_id),
      identical(back$Classname,original$Classname),all(back$Year==original$Year),
      identical(back$ref_kind,original$reference_kind))
    # Windows-native ZIP creation, one shapefile per archive. Literal paths only.
    quote_ps <- function(p)paste0("'",gsub("'","''",p,fixed=TRUE),"'")
    archive <- file.path(normalizePath(root,winslash='/'),paste0(name,'.zip'))
    if(!file.exists(archive)) {
      command <- paste('Compress-Archive -Path',quote_ps(paste0(normalizePath(folder,winslash='/'),'/*')),
        '-DestinationPath',quote_ps(archive),'-ErrorAction Stop')
      status <- system2('powershell.exe',c('-NoProfile','-NonInteractive','-Command',shQuote(command)))
      stopifnot(status==0L)
    }
    stopifnot(file.exists(archive),file.info(archive)$size>0)
    message('Verified upload ZIP: ',archive,' (',nrow(back),' records)')
  }
  guide <- c('# GEE uploads','',
    'Use the three ZIP files in gee_upload. The earlier CSV uploads failed; do not retry them.',
    'GEE Assets > NEW > Shape files > select one ZIP > Upload. Repeat for each ZIP.',
    'Do not set a geometry column: geometry is carried by the shapefile.',
    'Suggested asset names: GomezDans_2020_Reviewed, GomezDans_2021_Reviewed, Study_Area_Reviewed.',
    'After upload succeeds, copy the three full asset IDs into the extraction JS.',
    'Shapefile field names ref_id and ref_kind are expanded by the JS to reference_id and reference_kind.',
    'Record IDs, crop labels, years and geometries match the reviewed local data.',
    '341 points and 364 polygons. Shared training locations remain flagged in Reference_Eligibility.csv.',
    'Original input layers and assessment choices are unchanged.',
    'https://developers.google.com/earth-engine/guides/table_upload')
  writeLines(guide,file.path(out,'Upload_Guide.md'))
  invisible(root)
}
