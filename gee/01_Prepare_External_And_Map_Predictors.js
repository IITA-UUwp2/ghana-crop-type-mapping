// Copy this complete file to GEE. Defaults only PRINT availability; no export tasks.
// JOB='independent': extract 2020 points or 2021 polygon pixels.
// JOB='map': export native-grid predictors for the full 2025 study area.
// MODE='export' creates Tasks; the user starts them manually in GEE.
// Replace asset IDs after reviewed local GeoJSON preparation (07B).
var MODE = 'check';              // 'check' or 'export'; user starts tasks manually.
var JOB = 'independent';         // 'availability', 'independent', or 'map'.
var EXPERIMENT = 'sentinel1_sentinel2_embeddings'; // One table supplies all five experiments; select columns later in R.
var YEAR = 2021;                 // independent: 2020 then 2021; map: reviewed map year.
var STUDY_ASSET = 'projects/iita-crop-mapping/assets/Study_Area';
var REFERENCE_ASSET = 'projects/iita-crop-mapping/assets/GomezDans_2021';
var DRIVE_FOLDER = 'IITA_Reviewed_Predictors';
var COLLECTION = 'GOOGLE/SATELLITE_EMBEDDING/V1/ANNUAL';
var LOCAL_TRAINING_SOURCES = [{"expected_year":2023,"source_tile":"x77qn6rnmfkdqmts4","expected_version":"1"},{"expected_year":2023,"source_tile":"xiyxvwrdydwnkqtmh","expected_version":"1"},{"expected_year":2024,"source_tile":"xoicodb9gn076mv5v","expected_version":"1"},{"expected_year":2024,"source_tile":"xrhl3bclasuvk4qr9","expected_version":"1"},{"expected_year":2025,"source_tile":"x0zrinrh2q6mxj7mz","expected_version":"1.1"},{"expected_year":2025,"source_tile":"x2ot5o2nc4g9aolon","expected_version":"1.1"},{"expected_year":2025,"source_tile":"x5yz8tuqok9467g43","expected_version":"1.1"},{"expected_year":2025,"source_tile":"xmkp9kbwp6q62s0uz","expected_version":"1.1"},{"expected_year":2025,"source_tile":"xn13lakwdhviwe4oa","expected_version":"1.1"},{"expected_year":2025,"source_tile":"xx2rz35ireequenqt","expected_version":"1.1"},{"expected_year":2025,"source_tile":"xzusebc41s2vzg61d","expected_version":"1.1"}];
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
if (['availability','independent','map'].indexOf(JOB)<0) throw new Error('Invalid JOB');
if (JOB === 'availability') {
  var trainingAudit = ee.FeatureCollection(ee.List(LOCAL_TRAINING_SOURCES).map(function(record) {
    record = ee.Dictionary(record);
    var matching = annual.filter(ee.Filter.eq('system:index',record.get('source_tile')));
    var actualYears = matching.aggregate_array('system:time_start').map(function(t) { return ee.Date(t).get('year'); });
    var versions = matching.aggregate_array('DATASET_VERSION').map(function(v) { return ee.String(v); });
    return ee.Feature(null,record).set({matching_images:matching.size(),actual_years:actualYears,
      actual_versions:versions,expected_year_present:actualYears.contains(record.get('expected_year'))});
  }));
  print('AUDIT LOCAL TRAINING SOURCE TILES: verify actual calendar years and versions',trainingAudit);
  if (MODE === 'export') Export.table.toDrive({collection:trainingAudit,folder:DRIVE_FOLDER,
    description:'Training_Embedding_Source_Audit',fileNamePrefix:'Training_Embedding_Source_Audit',fileFormat:'CSV'});
  [2020,2021,2023,2024,2025].forEach(function(year) {
    var start = ee.Date.fromYMD(year,1,1);
    var tiles = annual.filterDate(start,start.advance(1,'year')).filterBounds(region);
    print(year+' actual annual tile count over Ghana envelope',tiles.size());
    print(year+' source metadata (first 3 tiles)',ee.FeatureCollection(tiles.limit(3).toList(3).map(function(t) {
      return sourceInfo(ee.Image(t),year);
    })));
  });
  print(MODE === 'check' ? 'CHECK ONLY: no export tasks created.' : 'Training-source audit CSV task prepared. Start it manually if required.');
} else {
  if (STUDY_ASSET.indexOf('REPLACE_')>=0) throw new Error('Replace STUDY_ASSET.');
  region = ee.FeatureCollection(STUDY_ASSET).geometry();
  // Sentinel collections are filtered inside monthlyStack to each requested
  // pixel group. Avoid carrying the full complex study boundary into every scene.
  var start = ee.Date.fromYMD(YEAR,1,1);
  var tiles = annual.filterDate(start,start.advance(1,'year')).filterBounds(region).sort('system:index');
  print('Matching-year native tiles',tiles.size());
  print('Requested predictor names',predictorNames(EXPERIMENT));
  tiles.aggregate_array('system:index').evaluate(function(ids,error) {
    if (error) throw new Error(error);
    if (!ids.length) throw new Error('No imagery for requested year/region. Do not substitute another year.');
    if (JOB === 'map') {
      ids.forEach(function(id) {
        var tile = ee.Image(tiles.filter(ee.Filter.eq('system:index',id)).first());
        var info = tile.select('A00').projection().getInfo();
        var domain = tile.select(embeddingBands).mask().reduce(ee.Reducer.min()).rename('valid_domain');
        var tileRegion = region.intersection(tile.geometry(),10);
        var stack = featureStack(tile,YEAR,tileRegion.buffer(1000,10)).unmask(-9999).addBands(domain).toFloat().clip(region);
        if (MODE === 'export') Export.image.toDrive({image:stack,
          description:'Map_'+YEAR+'_'+EXPERIMENT+'_'+id.replace(/[^a-zA-Z0-9_]/g,'_'),
          folder:DRIVE_FOLDER,fileNamePrefix:'Map_'+YEAR+'_'+EXPERIMENT+'_'+id,
          region:region.intersection(tile.geometry(),10),crs:info.crs,crsTransform:info.transform,
          maxPixels:1e13,fileDimensions:8192,skipEmptyTiles:true,fileFormat:'GeoTIFF',
          formatOptions:{cloudOptimized:true,noData:-9999}});
      });
      var manifest = ee.FeatureCollection(tiles.toList(tiles.size()).map(function(t) { return sourceInfo(ee.Image(t),YEAR); }));
      print('Map source manifest',manifest);
      if (MODE === 'export') Export.table.toDrive({collection:manifest,folder:DRIVE_FOLDER,
        description:'Map_Source_Manifest',fileNamePrefix:'Map_Source_Manifest',fileFormat:'CSV'});
    } else if (JOB === 'independent') {
      if ([2020,2021].indexOf(YEAR)<0 || REFERENCE_ASSET.indexOf('REPLACE_')>=0) throw new Error('Set reviewed YEAR and REFERENCE_ASSET.');
      var refs = ee.FeatureCollection(REFERENCE_ASSET).map(function(f) {
        // Shapefile names are <=10 characters; restore the canonical export names.
        var props = f.propertyNames();
        var id = ee.Algorithms.If(props.contains('reference_id'),f.get('reference_id'),f.get('ref_id'));
        var kind = ee.Algorithms.If(props.contains('reference_kind'),f.get('reference_kind'),f.get('ref_kind'));
        return f.set({reference_id:id,sample_id:id,reference_kind:kind});
      }).filter(ee.Filter.eq('Year',YEAR));
      print('Reference classes',refs.aggregate_histogram('Classname'));
      print('Reference geometry types',refs.aggregate_histogram('reference_kind'));
      print('Input reference records',refs.size());
      var selectors = referenceColumns.concat(predictorNames(EXPERIMENT),embeddingBands)
        .filter(function(name,index,array) { return array.indexOf(name) === index; });
      if (MODE === 'check') {
        var pilotReference = ee.Feature(refs.sort('reference_id').first());
        var pilotTile = ee.Image(tiles.filterBounds(pilotReference.geometry()).first());
        var pilotCentres = referenceCentres(pilotReference,pilotTile,YEAR).limit(CHECK_PIXELS);
        print('Small extraction pilot only (no full-table computation)',sampleCentres(pilotCentres,pilotTile,YEAR));
        print('CHECK ONLY: no tasks. Full export uses <= '+POINTS_PER_REDUCTION+' pixels per reduction.');
      } else {
        // Choose one canonical tile per point; polygons may span several tiles.
        if (YEAR === 2020) refs = refs.map(function(f) {
          var tile = ee.Image(tiles.filterBounds(f.geometry()).sort('system:index').first());
          return f.set('canonical_tile',tile.get('system:index'));
        });
        ids.forEach(function(id,tileIndex) {
          var tile = ee.Image(tiles.filter(ee.Filter.eq('system:index',id)).first());
          var subset = YEAR === 2020 ? refs.filter(ee.Filter.eq('canonical_tile',id)) : refs.filterBounds(tile.geometry());
          // toList(0) is invalid in GEE. Request at least one slot; an empty
          // collection still returns an empty list and is skipped below.
          var centres = ee.FeatureCollection(subset.toList(subset.size().max(1)).map(function(f) {
            return referenceCentres(f,tile,YEAR);
          })).flatten().sort('observation_id');
          // Count geometry-only candidates. Do not compute all sensor values in
          // the interactive console. Each batch is an independent export task.
          centres.size().evaluate(function(count,countError) {
            if (countError) throw new Error(countError);
            if (!count) return;
            print('Tile '+tileIndex+' candidate pixels / export parts',count,Math.ceil(count/POINTS_PER_REDUCTION));
            for(var offset=0;offset<count;offset+=POINTS_PER_REDUCTION) {
              var batch = Math.floor(offset/POINTS_PER_REDUCTION);
              var chunk = ee.FeatureCollection(centres.toList(POINTS_PER_REDUCTION,offset));
              var suffix = '_t'+tileIndex+'_b'+('0000'+batch).slice(-4);
              var name = 'Independent_'+YEAR+'_'+EXPERIMENT+suffix;
              Export.table.toDrive({collection:sampleCentres(chunk,tile,YEAR),folder:DRIVE_FOLDER,
                description:name,fileNamePrefix:name,fileFormat:'CSV',selectors:selectors});
            }
          });
        });
        print('Preparing export parts. Start the tasks manually after all tile counts finish.');
      }
    } else throw new Error('Invalid JOB');
  });
}
