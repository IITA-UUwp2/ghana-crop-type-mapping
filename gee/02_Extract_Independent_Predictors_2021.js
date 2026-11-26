// Independent 2021 polygons. Copy this complete file into GEE.
// First save native pixel centres to assets, then extract from those saved points.
// No training, predictions, new pixel sampling or changes to the masking recipe.
var MODE = 'check';       // 'check' or 'export'
var STAGE = 'centres';    // 'centres' first; 'predictors' after the centre tasks finish.
var YEAR = 2021;
var EXPERIMENT = 'sentinel1_sentinel2_embeddings';
var STUDY_ASSET = 'projects/iita-crop-mapping/assets/Study_Area';
var REFERENCE_ASSET = 'projects/iita-crop-mapping/assets/GomezDans_2021';
var CENTRE_ASSET_PREFIX = 'projects/iita-crop-mapping/assets/Independent_Pixel_Centres_2021_t';
var COLLECTION = 'GOOGLE/SATELLITE_EMBEDDING/V1/ANNUAL';
var DRIVE_FOLDER = 'IITA_Reviewed_Predictors';
var PIXELS_PER_EXPORT = 2048; // File size only; every eligible pixel is retained.
var FIRST_BATCH = 0;         // Continue here if the console reports remaining batches.
var MAX_EXPORT_TASKS = 3;    // Avoid creating hundreds of task graphs in the browser.
var TILE_INDEX = -1;         // -1: all tiles. Select the reported tile when resuming batches.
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
function attachCentreMetadata(point, tile, year) {
  var projection = tile.select('A00').projection();
  // A native Projection includes its affine transform. Its coordinates are
  // pixel-grid coordinates, not metre eastings/northings. Keep both explicitly.
  var xy = point.geometry().transform(ee.Projection(projection.crs()),ERROR_M).coordinates();
  var gridXY = point.geometry().transform(projection,ERROR_M).coordinates();
  return point.set({grid_crs:projection.crs(),x_m:xy.get(0),y_m:xy.get(1),
    grid_col:gridXY.get(0),grid_row:gridXY.get(1),
    source_tile:tile.get('system:index'),source_version:tile.get('DATASET_VERSION'),
    source_year:ee.Date(tile.get('system:time_start')).get('year'),
    observation_id:ee.String(point.get('reference_id')).cat('__').cat(ee.String(tile.get('system:index')))
      .cat('_x').cat(ee.Number(xy.get(0)).format('%.3f')).cat('_y').cat(ee.Number(xy.get(1)).format('%.3f'))});
}
function referenceCentres(feature, tile, year) {
  feature = ee.Feature(feature); tile = ee.Image(tile);
  var projection = tile.select('A00').projection();
  var metric = ee.Projection(projection.crs());
  var props = ['reference_id','sample_id','Year','Classname','reference_kind'];
  var centres;
  if (year === 2020) {
    // Sampling a masked-free locator snaps each input point to the native centre.
    // True embedding/sensor masks are retained in the subsequent reduceRegions.
    centres = tile.select('A00').unmask(0).rename('locator').sampleRegions({
      collection:ee.FeatureCollection([feature]),properties:props,projection:projection,geometries:true,tileScale:4
    }).map(function(p) { return p.set({coverage_pct:null,buffered_coverage_pct:null}); });
  } else {
    var geometry = feature.geometry().transform(metric,ERROR_M);
    // With an explicit UTM projection, buffer distance and tolerance must both
    // use projected units (metres in this CRS), not the default spherical margin.
    var core = geometry.buffer({distance:-BUFFER_M,
      maxError:ee.ErrorMargin(ERROR_M,'projected'),proj:metric});
    centres = geometry.coveringGrid(projection).map(function(cell) {
      var square = cell.geometry();var area = square.area(ERROR_M,metric);
      var original = square.intersection(geometry,ERROR_M,metric).area(ERROR_M,metric).divide(area).multiply(100);
      var interior = square.intersection(core,ERROR_M,metric).area(ERROR_M,metric).divide(area).multiply(100);
      return ee.Feature(square.centroid(ERROR_M,metric),feature.toDictionary(props))
        .set({coverage_pct:original,buffered_coverage_pct:interior});
    }).filter(ee.Filter.gte('coverage_pct',50));
  }
  return centres.filterBounds(tile.geometry()).map(function(p) { return attachCentreMetadata(p,tile,year); });
}
function sampleCentres(centres, tile, year) {
  tile = ee.Image(tile);
  var projection = tile.select('A00').projection();
  // Always retain all embeddings for common-cohort checks, even for Sentinel-only experiments.
  var selected = predictorNames(EXPERIMENT);
  var processingRegion = centres.geometry(10).bounds(10).buffer(1000,10);
  var stack = featureStack(tile,year,processingRegion);
  if (EXPERIMENT !== 'embeddings' && EXPERIMENT !== 'sentinel1_sentinel2_embeddings') stack = stack.addBands(tile.select(embeddingBands));
  return stack.reduceRegions({collection:centres,reducer:ee.Reducer.first(),crs:projection,tileScale:8})
    .map(function(p) {
      var complete = ee.Number(ee.List(embeddingBands).map(function(b) {
        return ee.Algorithms.If(ee.Algorithms.IsEqual(p.get(ee.String(b)),null),0,1);
      }).reduce(ee.Reducer.sum()));
      return ee.Feature(null,p.toDictionary()).set({embedding_status:ee.Algorithms.If(complete.eq(64),'complete','missing'),
        experiment:EXPERIMENT,sentinel_recipe:'monthly_v1_cs060_SCL_pass_separate'});
    });
}

if (['check','export'].indexOf(MODE)<0) throw new Error('Invalid MODE');
if (['centres','predictors'].indexOf(STAGE)<0) throw new Error('Invalid STAGE');
if (FIRST_BATCH<0 || MAX_EXPORT_TASKS<1) throw new Error('Invalid batch settings');
if (FIRST_BATCH>0 && TILE_INDEX<0) throw new Error('Set TILE_INDEX to the reported tile when resuming FIRST_BATCH > 0.');
var refs = ee.FeatureCollection(REFERENCE_ASSET).map(function(f) {
  return f.set({reference_id:f.get('ref_id'),sample_id:f.get('ref_id'),reference_kind:f.get('ref_kind')});
}).filter(ee.Filter.eq('Year',YEAR));
region = ee.FeatureCollection(STUDY_ASSET).geometry();
var start = ee.Date.fromYMD(YEAR,1,1);
var tiles = annual.filterDate(start,start.advance(1,'year')).filterBounds(region).sort('system:index');
var selectors = referenceColumns.concat(predictorNames(EXPERIMENT),embeddingBands)
  .filter(function(name,index,array) { return array.indexOf(name)===index; });
print('Stage / mode',STAGE,MODE);
print('Input reference polygons',refs.size());
print('Requested model predictors',predictorNames(EXPERIMENT).length);
var tasksPrepared = 0;
// The queue handles tiles sequentially. Do not build every polygon grid or
// predictor-task graph at once in the browser.
tiles.aggregate_array('system:index').evaluate(function(ids,error) {
  if(error) throw new Error(error);
  if(!ids || !ids.length) throw new Error('No matching-year embedding tiles');
  function nextTile(index) {
    if(index>=ids.length) {
      print('Finished preparing this run. Tasks created',tasksPrepared);
      return;
    }
    if(TILE_INDEX>=0 && index!==TILE_INDEX) { nextTile(index+1); return; }
    if(tasksPrepared>=MAX_EXPORT_TASKS) {
      print('Task limit reached. Complete these tasks before preparing more.');
      return;
    }
    var tile = ee.Image(tiles.filter(ee.Filter.eq('system:index',ids[index])).first());
    var subset = refs.filterBounds(tile.geometry());
    subset.size().evaluate(function(referenceCount,referenceError) {
      if(referenceError) throw new Error(referenceError);
      if(!referenceCount) { nextTile(index+1); return; }
      var asset = CENTRE_ASSET_PREFIX+index;
      if(STAGE==='centres') {
        print('Tile '+index+': reference polygons / output asset',referenceCount,asset);
        if(MODE==='check') { nextTile(index+1); return; }
        // Build one geometry-only batch task per occupied tile. No .size() or
        // print() forces the generated pixel grids to run in the console.
        ee.data.getAsset(asset,function(existing,assetError) {
          if(existing && !assetError) {
            print('Saved centre asset already exists; keeping it',asset);
            nextTile(index+1); return;
          }
          var centres = ee.FeatureCollection(subset.toList(referenceCount).map(function(f) {
            return referenceCentres(f,tile,YEAR);
          })).flatten();
          Export.table.toAsset({collection:centres,assetId:asset,
            description:'Independent_Centres_2021_t'+index});
          tasksPrepared++;
          nextTile(index+1);
        });
      } else {
        ee.data.getAsset(asset,function(existing,assetError) {
          if(assetError || !existing) {
            print('Centre asset not available. Finish its centres-stage task first',asset);
            nextTile(index+1); return;
          }
          var centres = ee.FeatureCollection(asset).sort('observation_id');
          centres.size().evaluate(function(pixelCount,pixelError) {
            if(pixelError) throw new Error(pixelError);
            var batches = Math.ceil(pixelCount/PIXELS_PER_EXPORT);
            print('Tile '+index+': saved pixels / export files',pixelCount,batches);
            if(!pixelCount) { nextTile(index+1); return; }
            if(MODE==='check') {
              print('First saved pixel (geometry only)',centres.first());
              print('Predictor pilot',sampleCentres(centres.limit(1),tile,YEAR));
              // One pilot is sufficient; do not evaluate sensor images for all tiles.
              return;
            }
            for(var batch=FIRST_BATCH;batch<batches && tasksPrepared<MAX_EXPORT_TASKS;batch++) {
              var first = batch*PIXELS_PER_EXPORT;
              var count = Math.min(PIXELS_PER_EXPORT,pixelCount-first);
              var reductions = [];
              for(var local=0;local<count;local+=POINTS_PER_REDUCTION) {
                var chunk = ee.FeatureCollection(centres.toList(Math.min(POINTS_PER_REDUCTION,count-local),first+local));
                reductions.push(sampleCentres(chunk,tile,YEAR));
              }
              var output = ee.FeatureCollection(reductions).flatten();
              var name = 'Independent_2021_'+EXPERIMENT+'_t'+index+'_b'+('0000'+batch).slice(-4);
              Export.table.toDrive({collection:output,folder:DRIVE_FOLDER,
                description:name,fileNamePrefix:name,fileFormat:'CSV',selectors:selectors});
              tasksPrepared++;
            }
            if(batch<batches) {
              print('More files remain for tile '+index+'. Next FIRST_BATCH',batch);
              print('After these tasks finish, set TILE_INDEX = '+index+' and FIRST_BATCH = '+batch+'; then rerun.');
              return;
            }
            nextTile(index+1);
          });
        });
      }
    });
  }
  nextTile(0);
});
