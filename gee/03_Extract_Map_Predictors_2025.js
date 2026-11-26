// 2025 map predictor rasters. This does not train models or produce crop predictions.
// Check first: no imagery reductions, raster downloads or tasks in check mode.
var MODE = 'check';
var YEAR = 2025;
var EXPERIMENT = 'sentinel1_sentinel2_embeddings'; // Also supports embeddings alone.
var STUDY_ASSET = 'projects/iita-crop-mapping/assets/Study_Area';
var COLLECTION = 'GOOGLE/SATELLITE_EMBEDDING/V1/ANNUAL';
var DRIVE_FOLDER = 'IITA_Map_Predictors_2025';
var TILE_INDEX = 0; // Use the tile index printed by check mode; one source tile per run.
var FILE_DIMENSIONS = 2048; // Spatial pieces within that tile, not a pixel-resolution change.
var BUFFER_M = 5;
var ERROR_M = 0.01;
var POINTS_PER_REDUCTION = 128; // Processing batches only; does not change pixel selection.
var CHECK_PIXELS = 3;           // Check a tiny pilot, not the complete annual table.
var CLEAR_THRESHOLD = 0.60;
var embeddingBands = []; for (var b=0; b<64; b++) embeddingBands.push('A'+('0'+b).slice(-2));
var referenceColumns = ['observation_id','reference_id','sample_id','Year','Classname','reference_kind',
  'source_year','source_tile','source_version','grid_crs','x_m','y_m','grid_col','grid_row',
  'coverage_pct','buffered_coverage_pct','embedding_status','experiment','sentinel_recipe'];
var reflectanceBands = ['B2','B3','B4','B5','B6','B7','B8','B8A','B11','B12'];
var opticalBands = reflectanceBands.concat(['NDVI','NDRE','NDMI']);
var radarBands = ['VV','VH','VVminusVH_dB','angle'];
var annual = ee.ImageCollection(COLLECTION);
var region = ee.Geometry.Rectangle([-4,7,2,12]); // Availability envelope only; replaced by study asset for extraction.
var s2 = ee.ImageCollection('COPERNICUS/S2_SR_HARMONIZED');
var cloudScore = ee.ImageCollection('GOOGLE/CLOUD_SCORE_PLUS/V1/S2_HARMONIZED');
var s1 = ee.ImageCollection('COPERNICUS/S1_GRD')
  .filter(ee.Filter.eq('instrumentMode','IW')).filter(ee.Filter.eq('resolution_meters',10))
  .filter(ee.Filter.listContains('transmitterReceiverPolarisation','VV'))
  .filter(ee.Filter.listContains('transmitterReceiverPolarisation','VH'));
function emptyImage(names) {
  return ee.Image.constant(names.map(function() { return 0; })).rename(names)
    .toFloat().updateMask(ee.Image.constant(0));
}
function withEmpty(collection, names) {
  // Guarantees a schema even if no images are available. The placeholder is
  // fully masked; it contributes no measurement and no observation count.
  return collection.select(names).map(function(image) { return image.toFloat(); })
    .merge(ee.ImageCollection.fromImages([emptyImage(names)]));
}
function differenceIndex(image, first, second, name) {
  var a = image.select(first), b = image.select(second);
  var denominator = a.add(b);
  return a.subtract(b).divide(denominator).updateMask(denominator.abs().gt(1e-6)).rename(name);
}
function opticalImage(image) {
  var scl = image.select('SCL');
  var clear = image.select('cs_cdf').gte(CLEAR_THRESHOLD)
    .and(scl.neq(1)).and(scl.neq(3)).and(scl.neq(8))
    .and(scl.neq(9)).and(scl.neq(10)).and(scl.neq(11));
  var values = image.select(reflectanceBands).multiply(0.0001);
  var common = values.mask().reduce(ee.Reducer.min())
    .and(image.select('B8A').mask()).and(image.select('B9').mask());
  values = values.updateMask(clear.and(common));
  return values
    .addBands(differenceIndex(values, 'B8', 'B4', 'NDVI'))
    .addBands(differenceIndex(values, 'B8A', 'B5', 'NDRE'))
    .addBands(differenceIndex(values, 'B8', 'B11', 'NDMI'))
    .toFloat().copyProperties(image, ['system:time_start']);
}
function radarImage(image) {
  // Common valid VV/VH mask. No broad spatial smoothing across small fields.
  var common = image.select(['VV', 'VH']).mask().reduce(ee.Reducer.min());
  var values = image.select(['VV', 'VH', 'angle']).updateMask(common);
  var logRatio = values.select('VV').subtract(values.select('VH')).rename('VVminusVH_dB');
  var track = values.select('VV').multiply(0)
    .add(ee.Number(image.get('relativeOrbitNumber_start'))).rename('track');
  return values.addBands(logRatio).addBands(track).toFloat();
}
function renameMonthly(image, names, stem) {
  return image.select(names).rename(names.map(function(name) { return stem + name; }));
}

function predictorNames(experiment) {
  var radar = [], optical = [];
  for (var m=1; m<=12; m++) {
    var suffix = 'm'+('0'+m).slice(-2)+'_';
    radar = radar.concat(radarBands.map(function(b) { return 'S1_ASC_'+suffix+b; }));
    optical = optical.concat(opticalBands.map(function(b) { return 'S2_'+suffix+b; }));
  }
  var lookup = {embeddings: embeddingBands, sentinel1: radar, sentinel2: optical,
    sentinel1_sentinel2: radar.concat(optical), sentinel1_sentinel2_embeddings: radar.concat(optical,embeddingBands)};
  if (!lookup[experiment]) throw new Error('Unknown experiment');
  return lookup[experiment];
}
function monthlyStack(year, processingRegion) {
  var yearStart = ee.Date.fromYMD(year, 1, 1);
  var yearEnd = yearStart.advance(1, 'year');
  // Filter all source collections BEFORE linking, masking and compositing.
  // The region encloses the requested pixel centres with a 1 km margin.
  var opticalRaw = s2.filterDate(yearStart,yearEnd).filterBounds(processingRegion);
  var localScores = cloudScore.filterDate(yearStart,yearEnd).filterBounds(processingRegion);
  var optical = opticalRaw.linkCollection(localScores, ['cs_cdf']).map(opticalImage)
    .map(function(image) { return image.clip(processingRegion); });
  var radar = s1.filterDate(yearStart,yearEnd).filterBounds(processingRegion)
    .filter(ee.Filter.eq('orbitProperties_pass','ASCENDING'));
  var needOptical = EXPERIMENT !== 'sentinel1';
  var needRadar = EXPERIMENT !== 'sentinel2';
  var monthly = [];
  for (var month = 1; month <= 12; month++) {
    var start = ee.Date.fromYMD(year, month, 1), end = start.advance(1, 'month');
    var suffix = 'm' + ('0' + month).slice(-2) + '_';
    if(needOptical) {
      var opt = withEmpty(optical.filterDate(start, end), opticalBands);
      monthly.push(renameMonthly(opt.median(),opticalBands,'S2_'+suffix));
    }
    if(needRadar) {
      var observations = radar.filterDate(start,end).map(radarImage)
        .map(function(image) { return image.select(radarBands).clip(processingRegion); });
      var rad = withEmpty(observations,radarBands);
      monthly.push(renameMonthly(rad.median(),radarBands,'S1_ASC_'+suffix));
    }
  }
  var stack = ee.Image.cat(monthly);
  return stack;
}
function sourceInfo(tile, year) {
  return ee.Feature(null, {source_tile:tile.get('system:index'), source_version:tile.get('DATASET_VERSION'),
    source_year:ee.Date(tile.get('system:time_start')).get('year'), requested_year:year,
    source_start:ee.Date(tile.get('system:time_start')).format('YYYY-MM-dd'),
    source_end:ee.Date(tile.get('system:time_end')).format('YYYY-MM-dd'),
    crs:tile.select('A00').projection().crs(), collection:COLLECTION,
    experiment:EXPERIMENT, predictor_bands:predictorNames(EXPERIMENT).concat(['valid_domain']).join('|'), sentinel_recipe:'monthly_v1_cs060_SCL_pass_separate'});
}
function featureStack(tile, year, processingRegion) {
  var wanted = predictorNames(EXPERIMENT);
  return (EXPERIMENT === 'embeddings' ? tile.select(wanted) :
    monthlyStack(year,processingRegion).addBands(tile.select(embeddingBands)).select(wanted)).toFloat();
}

if (['check','export'].indexOf(MODE)<0) throw new Error('Invalid MODE');
region = ee.FeatureCollection(STUDY_ASSET).geometry();
var start = ee.Date.fromYMD(YEAR,1,1);
var tiles = annual.filterDate(start,start.advance(1,'year')).filterBounds(region).sort('system:index');
var wanted = predictorNames(EXPERIMENT);
var exportedBands = wanted.concat(['valid_domain']);
print('Map year / predictor set',YEAR,EXPERIMENT);
print('Model predictor count (plus one validity band)',wanted.length);
var area = region.area(10);
var cells = area.divide(100);
print('Study area (km2)',area.divide(1e6));
print('Approximate 10 m pixels',cells);
print('Approximate uncompressed GiB; excludes overlaps, masks and file margins',ee.Dictionary({
  embeddings_64:cells.multiply(64*4).divide(Math.pow(1024,3)),
  sentinel_204:cells.multiply(204*4).divide(Math.pow(1024,3)),
  combined_268:cells.multiply(268*4).divide(Math.pow(1024,3))}));
print('Native source tiles',tiles.size());
tiles.aggregate_array('system:index').evaluate(function(ids,error) {
  if(error) throw new Error(error);
  if(!ids || !ids.length) throw new Error('No source imagery for requested year. Do not substitute another year.');
  var metadata = ee.FeatureCollection(ids.map(function(id,index) {
    var tile = ee.Image(tiles.filter(ee.Filter.eq('system:index',id)).first());
    return sourceInfo(tile,YEAR).set({tile_index:index,
      study_overlap_km2:region.intersection(tile.geometry(),10).area(10).divide(1e6)});
  }));
  print('Tile indices, source dates, CRS and study-area overlap',metadata);
  if(MODE==='check') {
    print('CHECK ONLY: no export tasks. Review storage and choose predictors before export.');
    return;
  }
  if(TILE_INDEX<0 || TILE_INDEX>=ids.length) throw new Error('Select a valid TILE_INDEX from the check.');
  var tile = ee.Image(tiles.filter(ee.Filter.eq('system:index',ids[TILE_INDEX])).first());
  var tileRegion = region.intersection(tile.geometry(),10);
  // Asynchronous metadata lookup avoids blocking the browser with getInfo().
  tile.select('A00').projection().evaluate(function(projection,projectionError) {
    if(projectionError) throw new Error(projectionError);
    var domain = tile.select(embeddingBands).mask().reduce(ee.Reducer.min()).rename('valid_domain');
    var stack = featureStack(tile,YEAR,tileRegion.buffer(1000,10)).unmask(-9999)
      .addBands(domain).toFloat().clip(region).select(exportedBands);
    var stem = 'Map_'+YEAR+'_'+EXPERIMENT+'_'+ids[TILE_INDEX];
    Export.image.toDrive({image:stack,description:stem.replace(/[^a-zA-Z0-9_]/g,'_'),
      folder:DRIVE_FOLDER,fileNamePrefix:stem,region:tileRegion,
      crs:projection.crs,crsTransform:projection.transform,maxPixels:1e13,
      fileDimensions:FILE_DIMENSIONS,skipEmptyTiles:true,fileFormat:'GeoTIFF',
      formatOptions:{cloudOptimized:true,noData:-9999}});
    // Each tile has its own manifest; retain all downloaded manifest parts.
    Export.table.toDrive({collection:metadata.filter(ee.Filter.eq('tile_index',TILE_INDEX)),
      folder:DRIVE_FOLDER,description:'Map_Source_Manifest_t'+TILE_INDEX,
      fileNamePrefix:'Map_Source_Manifest_t'+TILE_INDEX,fileFormat:'CSV'});
    print('Prepared one source-tile raster task and its manifest. Start manually.');
  });
});