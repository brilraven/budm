// Leading this is an import script for the ROI polygons bounding the time frame.
// These ROIs are based on manual traces of the hightide line to focus on upland
// areas at the moment. 

// Satellite sources: See (https://developers.google.com/earth-engine/datasets/catalog)

///////////////////////////////////
// --- Define ROI
///////////////////////////////////

// The polygons are saved as an asset that can be imported in GEE's GUI by clicking
//  on the file in the 'Assets' pane and selecting the '->' icon.
// Files:
//	table = Rice_ROI_HighTide_04_2024
//	table2 = Rice_ROI_HighTide_08_2003

var ROI_stop = table.geometry();

var ROI_start = table2.geometry();

var ROI_delta = ROI_stop.difference({'right':ROI_start, 'maxError': 1});


// :::::::::::::::::::::::
//	Visual Check
// :::::::::::::::::::::::

// var ROI_overlap = ROI_stop.intersection(ROI_start);


// --- ROI_delta visual check

// Map.centerObject(ROI_overlap);

// Map.addLayer(ROI_start,
//              {'color': '#bdbdbd'},
//              'Geometry [#bdbdbd]: polygon'); // grey
// Map.addLayer(ROI_stop,
//             {'color': '#756bb1'},
//             'Parameter [#756bb1]: inputGeom'); // purple
// Map.addLayer(ROI_delta,
//              {'color': '#e6550d'},
//              'Result [#e6550d]: polygon.difference'); // red



///////////////////////////////////////////////
// --- Define Imagery filters & NDVI function
///////////////////////////////////////////////

var landsat_7_bands = ['SR_B1','SR_B2','SR_B3','SR_B4'];


// Max. acceptable cloud cover (%)
var allowed_cloud_cover = 10;


// // Add NDVI band Function
// // needed bands vary across LANDSATs: 
// // https://www.usgs.gov/landsat-missions/landsat-normalized-difference-vegetation-index#:~:text=Landsat%20Normalized%20Difference%20Vegetation%20Index%20(NDVI)%20is%20used%20to%20quantify,assessing%20changes%20in%20plant%20health.

var addNDVI_L4_7 = function(image) {
  var ndvi = image.normalizedDifference(['SR_B4', 'SR_B3']).rename('NDVI');
  return image.addBands(ndvi);
};

///////////////////////////////////
// --- Load/Preprocess images
///////////////////////////////////

// modify by mapping a function across years. Can we do one that also then does this across sites?
//	i.e, loop across sites, across years within sites, & stack images within a year's growing season

// // Load Landsat 8 data, filter by date, month, and roi.
	var dataset = ee.ImageCollection('LANDSAT/LE07/C02/T1_L2') //USGS Landsat 7, Level 2, Collection 2, Tier 1
  
  .filterDate('2003-04-01', '2003-10-01')  // 6 months of data
	.filter(ee.Filter.calendarRange(4, 9, 'month'))  // Only Apr-Sep observations
	.filter(ee.Filter.lt('CLOUD_COVER', allowed_cloud_cover))
	.sort('CLOUDY_PIXEL_PERCENTAGE')
	.filterBounds(ROI_delta) // filter out all but the roi - seems to crop a region vastly larger
  .map(addNDVI_L4_7);

// ::::::::::::::::::::::::::::
// Checks: 
//	extracting collection info 
// ::::::::::::::::::::::::::::

print('dataset: ', dataset);

// check CRS
var crs_code = dataset.first().geometry().projection().getInfo();

print('CRS: ', crs_code);

////////////////////////////////////
// --- Collapse images to max values
///////////////////////////////////

var max_ndvi = dataset.max()
				.select('NDVI')
				.clip(ROI_delta);

////////////////////////////////////
// --- Visualize ROIs
///////////////////////////////////

// Define the visualization parameters for .
var Landsat7vizParams = {
  bands: ['SR_B3', 'SR_B2', 'SR_B1'],
  min: 0,
  max: 0.5,
  gamma: [0.95, 1.1, 1]
};

// Center the map and display the image.
Map.centerObject(max_ndvi);
Map.addLayer(max_ndvi, Landsat7vizParams, 'false color composite');

Map.addLayer(max_ndvi, {palette: '#662506,white,green', min: [-1], max: [1]}, 'ndvi');

// Show the relative roi polygons (start, stop, delta) 
var LineStart =ee.FeatureCollection(ROI_start); print(LineStart);
var PimageStart = ee.Image().paint(LineStart,0,2);
Map.addLayer(PimageStart, {palette: ['#bdbdbd']}); // grey

var LineSop =ee.FeatureCollection(ROI_stop); print(LineSop);
var PimageStop = ee.Image().paint(LineSop,0,2);
Map.addLayer(PimageStop, {palette: ['#756bb1']});  // purple

var LineDelta =ee.FeatureCollection(ROI_delta); print(LineDelta);
var PimageDelta = ee.Image().paint(LineDelta,0,2);
Map.addLayer(PimageDelta, {palette: ['#e6550d']}); // red

Map.centerObject(ROI_delta);



////////////////////////////////////
// --- Export
///////////////////////////////////

// check CRS again
var crs_code2 = max_ndvi.geometry().projection().getInfo()

print('CRS: ', crs_code2)

// Export NDVI image 
// To Do: set NDVI attribute name to year rather than NDVI
Export.image.toDrive({
  image: max_ndvi.clip(ROI_delta),
  folder:'imagery',                           // just the subdirectory name is needed, not the path (https://gis.stackexchange.com/questions/324121/concatenating-export-path-in-google-earth-engine)
  description: 'Rice_Max_NDVI_DeltaROI_2003', 
  scale: 10, 
  region: ROI_delta,
  maxPixels: (1e8) }); 
