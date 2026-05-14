################################################################################
# SIMPLE MANUAL WORKFLOW:
# EXPLORE MODIS PRODUCTS, DOWNLOAD NDVI MANUALLY, READ IT IN R,
# EXTRACT VALUES AT POINT LOCATIONS, AND ADD THEM TO THE DATA TABLE
################################################################################

# This script adds satellite vegetation information to the occurrence table.
# The vegetation index used here is NDVI, extracted from a manually downloaded
# MODIS raster file obtained through AppEEARS.

# Main workflow:
# 1. Load packages.
# 2. Define input and output paths.
# 3. Load the occurrence table.
# 4. Explore MODIS products and layers.
# 5. Export Switzerland as a GeoJSON file for AppEEARS.
# 6. Read the downloaded NDVI raster.
# 7. Clip the NDVI raster to Switzerland.
# 8. Convert occurrence coordinates into spatial points.
# 9. Extract NDVI values at the point locations.
# 10. Add NDVI to the occurrence table.
# 11. Create control plots.
# 12. Save the final enriched table.

# ==============================================================================
# 1) LOAD REQUIRED PACKAGES 
# ==============================================================================

install.packages('luna')

install.packages(
  "MODIStsp",
  repos = c(
    "https://ropensci.r-universe.dev",
    "https://cloud.r-project.org",
    'https://rspatial.r-universe.dev'
  )
)
install.packages(c("appeears", "terra", "sf", "rnaturalearth", "ggplot2", "dplyr"))

library(luna)           # Provides tools to explore remote sensing products.
library(MODIStsp)       # Provides tools to explore and process MODIS products.
library(appeears)       # Provides access to AppEEARS-related product information.
library(terra)          # Used to read, crop, mask, project, and extract raster data.
library(sf)             # Used for modern vector spatial data.
library(rnaturalearth)  # Used to download country boundaries.
library(ggplot2)        # Used to create plots and maps.
library(dplyr)          # Used for table manipulation.

# ==============================================================================
# 2) DEFINE FILE PATHS
# ==============================================================================

# # Input table already enriched with ecosystem, elevation and climate data.
input_file <- "./data/matrix_full_eco_elev_clim.csv"

# Folder where the manually downloaded AppEEARS NDVI GeoTIFF files are stored.
ndvi_folder <- "./data/appeears_manual_download/"

# Output file that will contain the same table plus the NDVI column.
output_file <- "./data/matrix_full_eco_elev_clim_sat.csv"

# ==============================================================================
# 3) LOAD OCCURRENCE DATA 
# ==============================================================================

# Read the occurrence table enriched with ecosystem data
matrix_full_eco_elev_clim <- read.csv(input_file)

# Inspect the table
head(matrix_full_eco_elev_clim)
str(matrix_full_eco_elev_clim)

# ==============================================================================
# 4) EXPLORE AVAILABLE MODIS PRODUCTS 
# ==============================================================================
# This section is mainly exploratory.
# It helps identify which MODIS product and layer should be selected manually
# in AppEEARS before downloading the NDVI raster.

# List all products available through AppEEARS
products <- rs_products()

# Display the first rows
head(products)

getProducts("^MOD|^MYD|^MCD")

#MOD = Terra satellite products

#MYD = Aqua satellite products

#MCD = Combined products (Terra + Aqua)

MODIStsp_get_prodlayers("M*D13Q1")

product <- "MOD09A1" #surface spectral reflectance of Terra
#product <- "MOD13Q1" # NDVI

productInfo(product)

# IMPORTANT:
# Look for the NDVI layer name in the printed list.
# This is the layer you will select manually in AppEEARS.

# ==============================================================================
# 5) EXPORT THE SWITZERLAND POLYGON FOR MANUAL UPLOAD IN APPEEEARS 
# ==============================================================================
# AppEEARS can use a polygon file to define the area of interest.
# Here, we export the Switzerland boundary as a GeoJSON file.

# Selecting the Switzerland boundary 
switzerland_sf <- ne_countries(
  scale = "medium",
  country = "Switzerland",
  returnclass = "sf"
)

# Save the Switzerland polygon as a GeoJSON file in data file
st_write(
  switzerland_sf,
  "./data/switzerland.geojson",
  delete_dsn = TRUE
)

# Quick visual check
plot(st_geometry(switzerland_sf), col = "lightgray", main = "Switzerland")

# ==============================================================================
# 6) READ THE MANUALLY DOWNLOADED NDVI RASTER
# ==============================================================================

# Uses the NDVI folder defined at the beginning of the script.
manual_path <- ndvi_folder

# List all tif files in the folder
manual_tif <- list.files(
  manual_path,
  pattern = "\\.tif$",
  full.names = TRUE,
  recursive = TRUE
)

# Displays the list of detected GeoTIFF files.
print(manual_tif)

# Read the first raster
ndvi_raster <- rast(manual_tif[1])

# Check raster information
print(ndvi_raster)

# Plot the raster to check that it was imported correctly 
plot(ndvi_raster, main = "Manually downloaded NDVI raster")

# ==============================================================================
# 7) CLIP THE RASTER TO THE EXACT SWITZERLAND BORDER
# ==============================================================================

# Converts the Switzerland sf polygon into a terra vector object
switzerland_vect <- vect(switzerland_sf)

# Reproject the Switzerland polygon to the raster CRS
# Required before cropping, masking or overlayion spatial objects
switzerland_vect <- project(switzerland_vect, crs(ndvi_raster))

# Crop and mask around Switzerland 
ndvi_switzerland <- crop(ndvi_raster, switzerland_vect)
ndvi_switzerland <- mask(ndvi_switzerland, switzerland_vect)

# Displays the clipped raster and overlays the Switzerland boundary.
plot(ndvi_switzerland, main = "NDVI raster clipped to Switzerland")
plot(switzerland_vect, add = TRUE, border = "black", lwd = 1)

# ==============================================================================
# 8) CONVERT THE SAMPLING TABLE TO SPATIAL POINTS
# ==============================================================================

# Converts the occurrence table into spatial points
points_vect <- vect(
  matrix_full_eco_elev_clim,
  geom = c("longitude", "latitude"),
  crs = "EPSG:4326"
)

# Reproject the points to the raster CRS
points_vect <- project(points_vect, crs(ndvi_switzerland))

# Plot the points on top of the raster
# Checks visually that occurrence points are correctly located on the NDVI raster.
windows()
plot(ndvi_switzerland, main = "Sampling points over NDVI raster")
plot(points_vect, add = TRUE, col = "red", pch = 16)

# ==============================================================================
# 9) EXTRACT NDVI VALUES AT POINT LOCATIONS
# ==============================================================================

# Extracts the NDVI raster value at each occurrence point location.
ndvi_values <- terra::extract(ndvi_switzerland, points_vect)

# Check extracted values
head(ndvi_values)

# ==============================================================================
# 10) ADD NDVI VALUES TO THE ORIGINAL DATA FRAME 
# ==============================================================================
# The first column returned by terra::extract() is usually the point ID
# and the second column contains the extracted raster value.

# Adds the extracted NDVI values as a new column in the occurrence table.
matrix_full_eco_elev_clim$NDVI <- ndvi_values[, 2]

# Check the updated table
head(matrix_full_eco_elev_clim)


# ==============================================================================
# 11) CONTROL PLOT
# ==============================================================================

# These plots help check whether NDVI values make ecological sense and whether
# the two species differ in the vegetation conditions where they occur.

# ==============================================================================
# 11A)  NDVI distribution by climate category
# ==============================================================================

windows()

g1 <-ggplot(matrix_full_eco_elev_clim, aes(x = NDVI, fill = Climate_Re)) +
  geom_density(alpha = 0.5, adjust = 3) +  # smoothed density curves
  labs(
    title = "NDVI Distribution by Climate",
    x = "NDVI",
    y = "Density"
  ) +
  theme_minimal()

print(g1)

# This plot shows whether NDVI values differ among climate categories.

# ==============================================================================
# 11B) NDVI distribution by species
# ==============================================================================


windows()

g2 <- ggplot(matrix_full_eco_elev_clim, aes(x = NDVI, fill = species)) +
  geom_density(alpha = 0.5, adjust = 2) +
  theme_classic() +
  labs(
    title = "NDVI distribution by species",
    x = "NDVI",
    y = "Density",
    fill = "Species"
  )

print(g2)

# This plot compares the NDVI distribution of the two species.

# ==============================================================================
# 11C) Map of occurrence points colored by NDVI
# ==============================================================================

windows()

g3 <- ggplot(data = switzerland_sf) +
  geom_sf(fill = "grey95", color = "black") +
  geom_point(
    data = matrix_full_eco_elev_clim,
    aes(x = longitude, y = latitude, color = NDVI),
    size = 3,
    alpha = 0.8
  ) +
  theme_classic() +
  labs(
    title = "NDVI values at occurrence locations",
    x = "Longitude",
    y = "Latitude",
    color = "NDVI"
  )

print(g3)

# This map shows the spatial distribution of NDVI values at the occurrence points.

# ==============================================================================
# 11D) NDVI by land cover and species
# ==============================================================================

windows()

g4 <- ggplot(matrix_full_eco_elev_clim, aes(x = Landcover, y = NDVI, fill = species)) +
  geom_boxplot(alpha = 0.7) +
  theme_classic() +
  labs(
    title = "NDVI by land cover and species",
    x = "Land cover",
    y = "NDVI",
    fill = "Species"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(g4)

# This plot compares NDVI values across land cover types and between species.

# ==============================================================================
# 12) SAVE FINAL ECOSYSTEM TABLE
# ==============================================================================

# Saves the final table with the added NDVI column.
write.csv(
  matrix_full_eco_elev_clim,
  file = output_file,
  row.names = FALSE
)

# The output file contains occurrence, ecosystem, elevation, climate, and NDVI data.
