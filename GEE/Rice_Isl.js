// Image souce: USGS Landsat 7 Level 2, Collection 2, Tier 1
// https://developers.google.com/earth-engine/datasets/catalog/LANDSAT_LE07_C02_T1_L2

// "Landsat imagery is coarse in spatial resolution compared to using other remote sensing methods,
//	such as imagery from airplanes. Compared to other satellites, Landsat's spatial resolution is 
//	relatively high, yet revisit time is relatively less frequent."

// Time range: 2000 ->

// Landsat7 has 8 bands but I only need 1-4 (RGB + NIR)
// https://www.usgs.gov/faqs/what-are-band-designations-landsat-satellites
// https://www.usgs.gov/faqs/what-are-best-landsat-spectral-bands-use-my-research
var landsat_7_bands = ['SR_B1','SR_B2','SR_B3','SR_B4'];


// Max. acceptable cloud cover is 15%
var allowed_cloud_cover = 20;

var rice_manual_ROI = ee.Geometry.Polygon(
  [-123.730023, 46.259962,  // upper left
	-123.685202, 46.258088, // upper right
	-123.685290, 46.245695, // lower right
	-123.729913, 46.244975] // lower left
);

// false color visualization
var visualization = {
  bands: ['SR_B4', 'SR_B3', 'SR_B2'],
  min: 0.0,
  max: 0.5,
  gamma: [0.95, 1.1, 1]
};

var vizParams = {bands: ['NDVI'], min: 0.02, max: 0.4, gamma: 1.3};

// see range of ndvi values
// var stats = img.reduceRegion({
//   reducer: ee.Reducer.minMax(),
//   geometry: geom,
//   scale: 30,  // meters
//   crs: 'EPSG:3310',  // California Albers projection
//  });


// false color visualization based on NDVI values
// (nice palette: https://developers.google.com/earth-engine/datasets/catalog/LANDSAT_COMPOSITES_C02_T1_L2_32DAY_NDVI)


var ndviVis = {
  min: -1,
  max: 1,
  palette: [
    'ffffff', 'ce7e45', 'df923d', 'f1b555', 'fcd163', '99b718', '74a901',
    '66a000', '529400', '3e8601', '207401', '056201', '004c00', '023b01',
    '012e01', '011d01', '011301'
  ],
  palette: ['blue', 'white', 'green']
};


// Add NDVI band Function
// needed bands vary across LANDSATs: 
// https://www.usgs.gov/landsat-missions/landsat-normalized-difference-vegetation-index#:~:text=Landsat%20Normalized%20Difference%20Vegetation%20Index%20(NDVI)%20is%20used%20to%20quantify,assessing%20changes%20in%20plant%20health.

var addNDVI_L4_7 = function(image) {
  var ndvi = image.normalizedDifference(['SR_B4', 'SR_B3']).rename('NDVI');
  return image.addBands(ndvi);
};

// TO DO - contrast filter() vs. clip()
// Load Landsat 8 data, filter by date, month, and roi.
	var dataset = ee.ImageCollection('LANDSAT/LE07/C02/T1_L2')
  .filterDate('1997-04-01', '1997-10-01')  // 6 months of data
	//.filterDate('2023-04-01', '2023-10-01')  // 6 months of data
	.filter(ee.Filter.calendarRange(4, 9, 'month'))  // Only Apr-Sep observations
	//.filterBounds(ee.Geometry.Point(-123.717742,46.251556))  // point ROI
	//.select(landsat_7_bands) // unsure how best to filter. run into issues when plotting
	.filter(ee.Filter.lt('CLOUD_COVER', allowed_cloud_cover))
	.sort('CLOUDY_PIXEL_PERCENTAGE')
	.filterBounds(rice_manual_ROI) // filter out all but the roi - seems to crop a region vastly larger
	.map(addNDVI_L4_7)

// Extracting info on collection: https://developers.google.com/earth-engine/guides/ic_info
print('dataset: ', dataset)

// number of images (the above gives the # of images in the collection)
// print('Number of images in dataset: ', dataset.size())

// DO I REALLY NEED THIS?
// // Applies scaling factors.
// // See: https://developers.google.com/earth-engine/datasets/catalog/LANDSAT_LE07_C02_T1_L2#terms-of-use
// function applyScaleFactors(image) {
//   var opticalBands = image.select('SR_B.').multiply(0.0000275).add(-0.2);
//   var thermalBand = image.select('ST_B6').multiply(0.00341802).add(149.0);
//   return image.addBands(opticalBands, null, true)
//               .addBands(thermalBand, null, true);
// }

// dataset = dataset.map(applyScaleFactors);

var max_ndvi = dataset.max()
				.select('NDVI')
				.clip(rice_manual_ROI)

print(max_ndvi)

// Reduce the region. The region parameter is the Feature geometry.
// var meanDictionary = image.reduceRegion({
//   reducer: ee.Reducer.mean(),
//   geometry: region.geometry(),
//   scale: 30,
//   maxPixels: 1e9
// });

//Sample function to clip imagecollections
//dataset.clipd = dataset.map(function(img){return img.clip(riceROI)});  // throws error: User memory limit exceeded

// swap 'dataset' w/ 'dataset.clipd if using the above'
Map.centerObject(max_ndvi);
// [fails] Map.addLayer(dataset, visualization, 'false color composite');
// Map.addLayer(max_ndvi, vizParams, 'ndvi')
Map.addLayer(max_ndvi, {palette: 'blue,tan,green', min: [-1], max: [1]}, 'ndvi')
//Map.addLayer(max_ndvi, ndviVis, 'ndvi')

// Show the roi polygon with a yellow outline

var Line =ee.FeatureCollection(rice_manual_ROI); print(Line)
var Pimage = ee.Image().paint(Line,0,5)
Map.addLayer(Pimage, {palette: ['black']});
Map.centerObject(rice_manual_ROI)


// Export NDVI image 

Export.image.toDrive({
  image: max_ndvi.clip(geometry),
 description: 'Rice_Max_NDVI_1996', 
  scale: 10, 
  region: geometry,
  maxPixels: (1e8) }); 
