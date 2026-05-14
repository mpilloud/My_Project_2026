###############################################################################
# ADD ELEVATION AND TOPOGRAPHIC DATA TO AN EXISTING OCCURRENCE TABLE
###############################################################################

# This script adds topographic information to the occurrence table.
# It downloads elevation data for Switzerland, derives slope and aspect rasters,
# extracts these values at each occurrence point, classifies aspect into compass
# directions, creates exploratory plots, and saves the enriched table.

# Main workflow:
# 1. Load packages.
# 2. Define input and output files.
# 3. Load the Switzerland boundary.
# 4. Download elevation data.
# 5. Derive slope and aspect from elevation.
# 6. Load occurrence data.
# 7. Convert occurrence coordinates into spatial points.
# 8. Extract topographic values at point locations.
# 9. Add elevation, slope, and aspect to the occurrence table.
# 10. Create species-specific datasets.
# 11. Plot elevation, slope, and aspect distributions.
# 12. Save the final table.

#------------------------------------------------------------------------------
# 1) LOAD REQUIRED PACKAGES
#------------------------------------------------------------------------------

library(sf)             # modern spatial data handling
library(sp)             # spatial points
library(elevatr)        # download elevation data
library(raster)         # raster data manipulation
library(ggplot2)        # data visualization
library(rnaturalearth)  # country boundaries
library(dplyr)          # table manipulation

# Disable spherical geometry for simpler spatial operations
sf_use_s2(FALSE)

#------------------------------------------------------------------------------
# 2) DEFINE FILE PATHS
#------------------------------------------------------------------------------

# Input table from the ecosystem script.
# It already contains occurrence data and ecosystem information.
input_file <- "./data/matrix_full_eco.csv"

# Output table that will contain ecosystem plus topographic information.
output_file <- "./data/matrix_full_eco_elev.csv"

#------------------------------------------------------------------------------
# 3) LOAD THE BOUNDARY OF SWITZERLAND
#------------------------------------------------------------------------------

# Retrieve country borders from Natural Earth
Switzerland <- ne_countries(
  scale = "medium",
  returnclass = "sf",
  country = "Switzerland"
)

# Plot the country boundary
plot(st_geometry(Switzerland), main = "Boundary of Switzerland")

#------------------------------------------------------------------------------
# 4) DOWNLOAD ELEVATION DATA
#------------------------------------------------------------------------------

# z controls resolution (higher = more detail but slower)
elevation_switzerland <- get_elev_raster(Switzerland, z = 8)

# Quick visualization of the elevation raster with Switzerland boundary
plot(elevation_switzerland, main = "Elevation in Switzerland")
plot(st_geometry(Switzerland), add = TRUE, border = "black")

#------------------------------------------------------------------------------
# 5) CREATE TOPOGRAPHIC RASTER
#------------------------------------------------------------------------------

# Slope raster
# Slope is expressed in degrees:
# Low values indicate flat terrain; high values indicate steep terrain.
slope_switzerland <- raster::terrain(
  elevation_switzerland,
  opt = "slope",
  unit = "degrees"
)

# Aspect raster
# Aspect is expressed in degrees:
# 0 / 360 = north
# 90 = east
# 180 = south
# 270 = west
aspect_switzerland <- raster::terrain(
  elevation_switzerland,
  opt = "aspect",
  unit = "degrees"
)

# Quick visualization of slope with Switzerland boundary
plot(slope_switzerland, main = "Slope in Switzerland")
plot(st_geometry(Switzerland), add = TRUE, border = "black")

# Quick visualization of aspect with Switzerland boundary
plot(aspect_switzerland, main = "Aspect in Switzerland")
plot(st_geometry(Switzerland), add = TRUE, border = "black")

#------------------------------------------------------------------------------
# 6) LOAD OCCURRENCE DATA 
#------------------------------------------------------------------------------

# Read the occurrence table enriched with ecosystem data
matrix_full_eco <- read.csv(input_file)

# Inspect the table
head(matrix_full_eco)
str(matrix_full_eco)

# Remove rows with missing or invalid coordinates
matrix_full_eco <- matrix_full_eco |>
  filter(
    !is.na(longitude),
    !is.na(latitude),
    !(longitude == 0 & latitude == 0)
  )

#------------------------------------------------------------------------------
# 7) CONVERT SPECIES COORDINATES INTO SPATIAL POINTS
#------------------------------------------------------------------------------

# Convert coordinates into SpatialPoints.
# The occurrence coordinates are assumed to be in WGS84.
spatial_points <- SpatialPoints(
  coords = matrix_full_eco[, c("longitude", "latitude")],
  proj4string = CRS("+proj=longlat +datum=WGS84")
)

# Plot occurrence points on the elevation map with Switzerland boundary
windows()
plot(elevation_switzerland, main = "Species Occurrences on Elevation Map")
plot(st_geometry(Switzerland), add = TRUE, border = "black", lwd = 2)
plot(spatial_points, add = TRUE, pch = 16, cex = 0.8)
plot(st_geometry(Switzerland), add = TRUE, border = "black")


#------------------------------------------------------------------------------
# 8) EXTRACT TOPOGRAPHIC VALUES AT OCCURRENCE POINTS 
#------------------------------------------------------------------------------

# Extract elevation values
elevation <- raster::extract(elevation_switzerland, spatial_points)

# Extract slope values
slope <- raster::extract(slope_switzerland, spatial_points)

# Extract aspect values
aspect <- raster::extract(aspect_switzerland, spatial_points)


#------------------------------------------------------------------------------
# 9) ADD TOPOGRAPHIC VALUES TO THE DATASET
#------------------------------------------------------------------------------

# I add the extracted elevation, slope, and aspect values to the occurrence table.
matrix_full_eco_elev <- data.frame(
  matrix_full_eco,
  elevation = elevation,
  slope = slope,
  aspect = aspect
)

# Converts aspect degrees into categorical compass directions.
# This makes aspect easier to interpret and plot.
# Aspect is circular:
# 0 / 360 = north
# 90      = east
# 180     = south
# 270     = west

matrix_full_eco_elev <- matrix_full_eco_elev |>
  mutate(
    aspect_class = case_when(
      is.na(aspect) ~ NA_character_,
      
      aspect >= 337.5 | aspect < 22.5 ~ "north",
      aspect >= 22.5 & aspect < 67.5 ~ "north_east",
      aspect >= 67.5 & aspect < 112.5 ~ "east",
      aspect >= 112.5 & aspect < 157.5 ~ "south_east",
      aspect >= 157.5 & aspect < 202.5 ~ "south",
      aspect >= 202.5 & aspect < 247.5 ~ "south_west",
      aspect >= 247.5 & aspect < 292.5 ~ "west",
      aspect >= 292.5 & aspect < 337.5 ~ "north_west",
      
      TRUE ~ NA_character_
    )
  )

# Set the order of aspect classes for plots
matrix_full_eco_elev$aspect_class <- factor(
  matrix_full_eco_elev$aspect_class,
  levels = c(
    "north",
    "north_east",
    "east",
    "south_east",
    "south",
    "south_west",
    "west",
    "north_west"
  )
)

# Check the result
table(matrix_full_eco_elev$aspect_class, useNA = "ifany")

#------------------------------------------------------------------------------
# 10) PREPARE SPECIES-SPECIFIC DATASETS
#------------------------------------------------------------------------------

# Separate Iolana iolas observations
iolana_data <- matrix_full_eco_elev |>
  filter(grepl("Iolana|iolas", species, ignore.case = TRUE))

# Separate Colutea arborescens observations
colutea_data <- matrix_full_eco_elev |>
  filter(grepl("Colutea|arborescens", species, ignore.case = TRUE))

#------------------------------------------------------------------------------
# 11) ELEVATION DISTRIBUTION BY CLIMATE 
#------------------------------------------------------------------------------

# Iolana iolas 
windows()
p1 <- ggplot(iolana_data, aes(x = elevation, fill = Climate_Re)) +
  geom_density(alpha = 0.5, adjust = 3) +
  labs(
    title = expression(italic("Iolana iolas") ~ "- Elevation Distribution by Climate"),
    x = "Elevation (m)",
    y = "Density",
    fill = "Climate"
  ) +
  theme_minimal()

print(p1)

# It shows how elevation values are distributed across climate categories for Iolana iolas.

# Colutea arborescens
windows()
p2 <- ggplot(colutea_data, aes(x = elevation, fill = Climate_Re)) +
  geom_density(alpha = 0.5, adjust = 3) +
  labs(
    title = expression(italic("Colutea arborescens") ~ "- Elevation Distribution by Climate"),
    x = "Elevation (m)",
    y = "Density",
    fill = "Climate"
  ) +
  theme_minimal()

print(p2)

# It shows how elevation values are distributed across climate categories for Colutea arborescens.

#------------------------------------------------------------------------------
# 12) ELEVATION DISTRIBUTION BY LAND COVER
#------------------------------------------------------------------------------

# Iolana iolas 
windows()
# Shows how elevation values are distributed across climate categories for Colutea arborescens.
p3 <- ggplot(iolana_data, aes(x = elevation, fill = Landcover)) +
  geom_density(alpha = 0.5, adjust = 3) +
  labs(
    title = expression(italic("Iolana iolas") ~ "- Elevation Distribution by Land Cover"),
    x = "Elevation (m)",
    y = "Density",
    fill = "Land cover"
  ) +
  theme_minimal()

print(p3)

# It shows how elevation values are distributed across land cover types for Iolana iolas.

# Colutea arborescens
windows()
p4 <- ggplot(colutea_data, aes(x = elevation, fill = Landcover)) +
  geom_density(alpha = 0.5, adjust = 3) +
  labs(
    title = expression(italic("Colutea arborescens") ~ "- Elevation Distribution by Land Cover"),
    x = "Elevation (m)",
    y = "Density",
    fill = "Land cover"
  ) +
  theme_minimal()

print(p4)

# It shows how elevation values are distributed across land cover types for Colutea arborescens.


#------------------------------------------------------------------------------
# 13) SLOPE DISTRIBUTION BY CLIMATE
#------------------------------------------------------------------------------

# Iolana iolas 
windows()
p5 <- ggplot(iolana_data, aes(x = slope, fill = Climate_Re)) +
  geom_density(alpha = 0.5, adjust = 3) +
  labs(
    title = expression(italic("Iolana iolas") ~ "- Slope Distribution by Climate"),
    x = "Slope (degrees)",
    y = "Density",
    fill = "Climate"
  ) +
  theme_minimal()

print(p5)

# It shows how slope values are distributed across climate categories for Iolana iolas.

# Colutea arborescens
windows()
p6 <- ggplot(colutea_data, aes(x = slope, fill = Climate_Re)) +
  geom_density(alpha = 0.5, adjust = 3) +
  labs(
    title = expression(italic("Colutea arborescens") ~ "- Slope Distribution by Climate"),
    x = "Slope (degrees)",
    y = "Density",
    fill = "Climate"
  ) +
  theme_minimal()

print(p6)

# It shows how slope values are distributed across climate categories for Colutea arborescens.

#------------------------------------------------------------------------------
# 14) SLOPE DISTRIBUTION BY LAND COVER
#------------------------------------------------------------------------------

# Ioloana iolas
windows()
p7 <- ggplot(iolana_data, aes(x = slope, fill = Landcover)) +
  geom_density(alpha = 0.5, adjust = 3) +
  labs(
    title = expression(italic("Iolana iolas") ~ "- Slope Distribution by Land Cover"),
    x = "Slope (degrees)",
    y = "Density",
    fill = "Land cover"
  ) +
  theme_minimal()

print(p7)

# It shows how slope values are distributed across land cover types for Iolana iolas.


# Colutea arborescens
windows()
p8 <- ggplot(colutea_data, aes(x = slope, fill = Landcover)) +
  geom_density(alpha = 0.5, adjust = 3) +
  labs(
    title = expression(italic("Colutea arborescens") ~ "- Slope Distribution by Land Cover"),
    x = "Slope (degrees)",
    y = "Density",
    fill = "Land cover"
  ) +
  theme_minimal()

print(p8)

# It shows how slope values are distributed across land cover types for Colutea arborescens.


#------------------------------------------------------------------------------
# 15) ASPECT CLASS DISTRIBUTION BY CLIMATE
#------------------------------------------------------------------------------

# Iolana iolas
windows()
p9 <- ggplot(iolana_data, aes(x = aspect_class, fill = Climate_Re)) +
  geom_bar(position = "dodge") +
  labs(
    title = expression(italic("Iolana iolas") ~ "- Aspect Class by Climate"),
    x = "Aspect class",
    y = "Number of observations",
    fill = "Climate"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p9)

# Counts Iolana iolas observations in each aspect class and climate category.


# Colutea arborescens 
windows()
p10 <- ggplot(colutea_data, aes(x = aspect_class, fill = Climate_Re)) +
  geom_bar(position = "dodge") +
  labs(
    title = expression(italic("Colutea arborescens") ~ "- Aspect Class by Climate"),
    x = "Aspect class",
    y = "Number of observations",
    fill = "Climate"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p10)

# Counts Colutea arborescens observations in each aspect class and climate category.


#------------------------------------------------------------------------------
# 16) ASPECT CLASS DISTRIBUTION BY LANDCOVER
#------------------------------------------------------------------------------

# Iolana iolas 
windows()
p11 <- ggplot(iolana_data, aes(x = aspect_class, fill = Landcover)) +
  geom_bar(position = "dodge") +
  labs(
    title = expression(italic("Iolana iolas") ~ "- Aspect Class by Land Cover"),
    x = "Aspect class",
    y = "Number of observations",
    fill = "Land cover"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p11)

# Counts Iolana iolas observations in each aspect class and land cover type.

# Colutea arborescens
windows()

p12 <- ggplot(colutea_data, aes(x = aspect_class, fill = Landcover)) +
  geom_bar(position = "dodge") +
  labs(
    title = expression(italic("Colutea arborescens") ~ "- Aspect Class by Land Cover"),
    x = "Aspect class",
    y = "Number of observations",
    fill = "Land cover"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p12)

# Counts Colutea arborescens observations in each aspect class and land cover type.

#------------------------------------------------------------------------------
# 17) SAVE FINAL ELEVATION TABLE
#------------------------------------------------------------------------------

# Saves the final table containing occurrence, ecosystem, elevation, slope,
# aspect, and aspect class information.
write.csv(
  matrix_full_eco_elev,
  file = output_file,
  row.names = FALSE
)

# The output file will be used as input for the climate script.