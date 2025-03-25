library(raster)
library(httr)
# Define the URL of the REST service
rest_url <- "https://geospatial.sec.usace.army.mil/server/rest/services/Lower_Columbia_River_NDVI_Dataset/MapServer/0"

# Define the parameters for the REST request
# Adjust these parameters based on the specific service
params <- list(
  bbox = "-124.1365,45.84,-122.66.37,46.3571",  # Bounding box of the area of interest
  size = "500,500",                             # Size of the output image in pixels
  format = "tiff",                              # Format of the output image
  f = "json"                                    # Response format (JSON)
)
# Send the GET request to the REST service
response <- GET(rest_url, query = params)
# Check if the request was successful
if (http_type(response)!= "application/json") {
  stop("Error: Request failed.", call. = FALSE)
}
# Parse the JSON response
response_content <- content(response)
# Extract the URL of the downloaded image
image_url <- response_content$href
# Download the image to a temporary file
temp_file <- tempfile(fileext = ".tif")

download.file(image_url, temp_file, mode = "wb")
# Read the downloaded image as a raster object
raster_data <- raster(temp_file)

# Clean up the temporary file
file.remove(temp_file)
# Map it
plot(raster_data)
