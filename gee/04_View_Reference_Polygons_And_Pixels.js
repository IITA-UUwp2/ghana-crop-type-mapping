// Read-only GEE viewer. No exports, sampling changes, training or predictions.
var ROOT = 'projects/iita-crop-mapping/assets/';
var MAX_DISPLAY_PIXELS = 500; // Display limit only; never changes the saved data.
var ERROR_M = 0.01;
var embeddings = ee.ImageCollection('GOOGLE/SATELLITE_EMBEDDING/V1/ANNUAL');
var requestNumber = 0;
var currentCells = ee.FeatureCollection([]);
Map.setOptions('SATELLITE');
Map.style().set('cursor','crosshair');

var panel = ui.Panel({style:{width:'350px',padding:'10px'}});
panel.add(ui.Label('Reference fields and 10 m pixels',{fontWeight:'bold',fontSize:'18px'}));
panel.add(ui.Label('One field at a time. Click a displayed pixel to inspect its metadata.'));
var dataset = ui.Select({items:['Independent 2021','Original reference 2023',
  'Original reference 2024','Original reference 2025'],value:'Independent 2021'});
panel.add(ui.Label('Dataset'));panel.add(dataset);
var tile = ui.Select({items:['t3','t10'],value:'t3'});
panel.add(ui.Label('2021 source grid (view one at a time)'));panel.add(tile);
var field = ui.Select({placeholder:'Loading field IDs...'});
panel.add(ui.Label('Reference ID'));panel.add(field);
var note = ui.Label('');panel.add(note);
var countLabel = ui.Label('');panel.add(countLabel);
panel.add(ui.Label('Cyan: reference boundary | Orange: 5 m interior'));
panel.add(ui.Label('Purple: extracted pixel below 50% interior coverage'));
panel.add(ui.Label('Green: pixel with at least 50% interior coverage'));
panel.add(ui.Label('Yellow dots: saved pixel centres'));
var inspect = ui.Label('');panel.add(inspect);
panel.add(ui.Label('Satellite basemap is for orientation; it is not necessarily from the survey year.',
  {fontSize:'11px',color:'#666666'}));
ui.root.insert(0,panel);
var config;

function getConfig(name) {
  if(name==='Independent 2021') return {
    fields:ee.FeatureCollection(ROOT+'GomezDans_2021').map(function(f) {
      return f.set('sample_id',f.get('ref_id'));
    }),
    points:ee.FeatureCollection(ROOT+'Independent_Pixel_Centres_2021_'+tile.getValue()),
    year:2021,interior:true,
    note:'Saved independent pixels. Switch t3/t10 to compare the two native grids.'
  };
  var year = Number(name.slice(-4));
  var points = ee.FeatureCollection(ROOT+'Matched_Pixel_Centres_'+year+'_v1');
  if(year===2025) points = points.merge(ee.FeatureCollection(
    ROOT+'Matched_Pixel_Centres_2025_Cowpea_Sorghum_v1'));
  return {fields:ee.FeatureCollection(ROOT+'CropLabels_QC').filter(ee.Filter.eq('Year',year)),
    points:points,year:year,interior:false,
    note:'Original extracted candidates, before local duplicate/conflict exclusions and buffering. Not the final training sample.'};
}

function showField(id) {
  if(!id || !config)return;
  var ticket = ++requestNumber;
  Map.layers().reset();inspect.setValue('');countLabel.setValue('Loading selected field...');
  currentCells = ee.FeatureCollection([]);
  var polygon = config.fields.filter(ee.Filter.eq('sample_id',id));
  var points = config.points.filter(ee.Filter.eq('sample_id',id));
  Map.addLayer(polygon.style({color:'00FFFF',fillColor:'00000000',width:2}),{},'Reference boundary');
  Map.centerObject(polygon,17);
  var interiorEnabled = config.interior;
  points.aggregate_array('source_tile').distinct().evaluate(function(sourceIds,error) {
    if(ticket!==requestNumber)return;
    if(error) { countLabel.setValue('Cannot load pixels: '+error);return; }
    if(!sourceIds || !sourceIds.length) { countLabel.setValue('No saved extracted pixels for this reference.');return; }
    // One source tile per display avoids overlaying different grids accidentally.
    var sourceId = sourceIds.sort()[0];
    var image = ee.Image(embeddings.filter(ee.Filter.eq('system:index',sourceId)).first());
    var projection = image.select('A00').projection();
    var metric = ee.Projection(projection.crs());
    var selected = points.filter(ee.Filter.eq('source_tile',sourceId));
    var displayed = selected.sort('observation_id').limit(MAX_DISPLAY_PIXELS);
    var cells = displayed.map(function(point) {
      // Recover the actual source-grid cell, rather than drawing approximate
      // longitude/latitude squares around the point.
      var square = ee.Feature(point.geometry().coveringGrid(projection).first()).geometry();
      return ee.Feature(square,point.toDictionary()).set('viewer_style',{
        color:interiorEnabled ? ee.Algorithms.If(ee.Number(point.get('buffered_coverage_pct')).gte(50),
          '53D769','B678E6') : '53D769',fillColor:'00000000',width:1});
    });
    currentCells = cells;
    if(interiorEnabled) {
      var core = polygon.map(function(f) {
        return ee.Feature(f.geometry().transform(metric,ERROR_M).buffer({distance:-5,
          maxError:ee.ErrorMargin(ERROR_M,'projected'),proj:metric}));
      });
      Map.addLayer(core.style({color:'FFA500',fillColor:'00000000',width:2}),{},'5 m interior');
    }
    Map.addLayer(cells.style({styleProperty:'viewer_style'}),{},'Native 10 m footprints');
    Map.addLayer(displayed.style({color:'FFFF00',pointSize:2}),{},'Saved pixel centres',false);
    selected.size().evaluate(function(n,sizeError) {
      if(ticket!==requestNumber)return;
      countLabel.setValue(sizeError ? String(sizeError) :
        n+' pixel records on this grid; showing '+Math.min(n,MAX_DISPLAY_PIXELS)+
        (sourceIds.length>1 ? '. This original field has '+sourceIds.length+' source grids; displaying the first.' : '.'));
    });
    print('Selected field / source tile',id,sourceId);
  });
}

function loadDataset() {
  ++requestNumber;
  var ticket = requestNumber;
  config = getConfig(dataset.getValue());
  tile.setDisabled(!config.interior);
  note.setValue(config.note);
  field.setDisabled(true);field.items().reset([]);
  config.fields.aggregate_array('sample_id').distinct().sort().evaluate(function(ids,error) {
    if(ticket!==requestNumber)return;
    if(error) { countLabel.setValue('Asset error: '+error);return; }
    if(!ids || !ids.length) { countLabel.setValue('No reference records.');return; }
    field.items().reset(ids);field.setDisabled(false);field.setValue(ids[0],false);
    showField(ids[0]);
  });
}
dataset.onChange(loadDataset);tile.onChange(loadDataset);field.onChange(showField);
Map.onClick(function(coords) {
  var ticket = requestNumber;
  var hit = currentCells.filterBounds(ee.Geometry.Point([coords.lon,coords.lat])).limit(1);
  hit.size().evaluate(function(n,error) {
    if(ticket!==requestNumber)return;
    if(error || !n) { inspect.setValue('Click inside a displayed pixel.');return; }
    var f = ee.Feature(hit.first());
    var keys = ['sample_id','Classname','Year','coverage_pct','source_tile','grid_crs','observation_id'];
    if(config.interior)keys.push('buffered_coverage_pct');
    f.toDictionary(keys).evaluate(function(properties,propertyError) {
      if(ticket!==requestNumber)return;
      inspect.setValue(propertyError ? String(propertyError) : Object.keys(properties).map(function(k) {
        return k+': '+properties[k];
      }).join('\n'));
    });
  });
});
loadDataset();
