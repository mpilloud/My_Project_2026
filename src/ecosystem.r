###############################################################################
# ADD ECOSYSTEM INFORMATION TO SPECIES OCCURRENCE DATA
###############################################################################

# This script adds ecosystem information to occurrence records.
# It extracts the ecosystem raster value at each species coordinate, links this
# value to the ecosystem metadata table, creates a few summary plots, and saves
# the enriched table.

# Main workflow:
# 1. Load packages.
# 2. Define input and output file paths.
# 3. Load the ecosystem raster.
# 4. Load the Switzerland boundary.
# 5. Crop and mask the raster to Switzerland.
# 6. Load the species occurrence data.
# 7. Convert occurrence coordinates into spatial points.
# 8. Extract ecosystem values at point locations.
# 9. Add ecosystem values to the occurrence table.
# 10. Load ecosystem metadata.
# 11. Join ecosystem codes with descriptive metadata.
# 12. Create summary plots by species.
# 13. Create maps by land cover.
# 14. Save the final ecosystem-enriched table.

#------------------------------------------------------------------------------
# 1) LOAD REQUIRED PACKAGES
#------------------------------------------------------------------------------

library(raster)          # read, crop, mask and extract raster data
library(sf)              # handle modern spatial objects
library(sp)              # create SpatialPoints objects for raster::extract()
library(rnaturalearth)   # download country boundaries
library(ggplot2)         # create plots
library(dplyr)           # table manipulation and joins

#------------------------------------------------------------------------------
# 2) DEFINE FILE PATHS
#------------------------------------------------------------------------------

# Occurrence table containing the two species
occurrence_file <- "./data/matrix_full.csv"

# Ecosystem raster
ecosystem_file <- "./data/WorldEcosystem.tif"

# Ecosystem metadata table
metadata_file <- "./data/WorldEcosystem.metadata.tsv"

# Output table
output_file <- "./data/matrix_full_eco.csv"

#------------------------------------------------------------------------------
# 3) LOAD THE ECOSYSTEM RASTER
#------------------------------------------------------------------------------

# Read the ecosystem raster
ecosystem_raster <- raster(ecosystem_file)

# Display basic information about the raster
print(ecosystem_raster)

#------------------------------------------------------------------------------
# 4) LOAD THE BOUNDARY OF SWITZERLAND
#------------------------------------------------------------------------------

# Download the country boundary as an sf object
Switzerland <- ne_countries(
  scale = "medium",
  returnclass = "sf",
  country = "Switzerland"
)

# Plot the country boundary
plot(st_geometry(Switzerland), main = "Boundary of Switzerland")

#------------------------------------------------------------------------------
# 5) CROP AND MASK THE RASTER TO SWITZERLAND
#------------------------------------------------------------------------------

# crop() keeps only the rectangular extent around Switzerland
r2 <- crop(ecosystem_raster, extent(Switzerland))

# mask() keeps only the pixels that fall inside the country boundary
ecosystem_switzerland <- mask(r2, Switzerland)

# Plot the cropped and masked raster
plot(ecosystem_switzerland, main = "Ecosystem Raster Restricted to Switzerland")

#------------------------------------------------------------------------------
# 6) LOAD SPECIES OCCURRENCE DATA
#------------------------------------------------------------------------------

# Read the occurrence table containing both species
matrix_full <- read.csv(occurrence_file)

# Inspect the table
head(matrix_full)
str(matrix_full)

# Remove rows with missing or invalid coordinates
matrix_full <- matrix_full |>
  filter(
    !is.na(longitude),
    !is.na(latitude),
    !(longitude == 0 & latitude == 0)
)

#------------------------------------------------------------------------------
# 7) CONVERT SPECIES COORDINATES INTO SPATIAL POINTS
#------------------------------------------------------------------------------

# Convert the coordinate columns into spatial points
# The CRS used here is WGS84, which is the standard geographic coordinate system
spatial_points <- SpatialPoints(
  coords = matrix_full[, c("longitude", "latitude")],
  proj4string = CRS("+proj=longlat +datum=WGS84")
)

# Add the occurrence points on top of the ecosystem map
windows()

plot(ecosystem_switzerland, main = "Species Occurrences on Ecosystem Map")

p1 <- plot(spatial_points, add = TRUE, pch = 16, cex = 0.8)
print(p1)

#------------------------------------------------------------------------------
# 8) EXTRACT ECOSYSTEM VALUES AT EACH OCCURRENCE POINT
#------------------------------------------------------------------------------

# extract() retrieves the raster value at the location of each point
# Each point receives the ecosystem code of the raster cell where it falls
eco_values <- raster::extract(ecosystem_switzerland, spatial_points)

# Check the extracted values
head(eco_values)

# Check how many points did not receive an ecosystem value
sum(is.na(eco_values))

#------------------------------------------------------------------------------
# 9) ADD THE EXTRACTED ECOSYSTEM VALUES TO THE ORIGINAL DATA FRAME
#------------------------------------------------------------------------------

# Create a new data frame by adding the extracted ecosystem values
matrix_full_eco <- data.frame(matrix_full, eco_values)

# Remove points with no ecosystem value from the final ecosystem table
matrix_full_eco <- matrix_full_eco |>
  filter(!is.na(eco_values))

# Final check
sum(is.na(matrix_full_eco$eco_values))

# Inspect the result
head(matrix_full_eco)

#------------------------------------------------------------------------------
# 10) LOAD THE ECOSYSTEM METADATA TABLE
#------------------------------------------------------------------------------

# This metadata table links the numeric raster code to descriptive ecosystem names
metadata_eco <- read.delim(metadata_file)

# Inspect the metadata table
head(metadata_eco)
names(metadata_eco)

#------------------------------------------------------------------------------
# 11) MERGE THE EXTRACTED VALUES WITH THE METADATA
#------------------------------------------------------------------------------

# Merge the occurrence table with the metadata table
# by.x = "eco_values" means the ecosystem code in our occurrence table
# by.y = "Value" means the corresponding code column in the metadata table
matrix_full_eco <- merge(
  matrix_full_eco,
  metadata_eco,
  by.x = "eco_values",
  by.y = "Value"
)

# Inspect the enriched table
head(matrix_full_eco)

#------------------------------------------------------------------------------
# 12) VISUALIZE THE NUMBER OF OBSERVATIONS PER CLIMATE CATEGORY AND SPECIES
#------------------------------------------------------------------------------

# Create a bar plot showing how many observations of each species
# are found in each climate category
windows()
p2 <- ggplot(matrix_full_eco, aes(x = Climate_Re, fill = species)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Count of Observations of Each Species by Climate",
    x = "Climate category",
    y = "Number of observations"
  ) +
  theme_minimal()

# Display the plot
print(p2)

# Creates a bar plot showing how many observations of each species occur in each climate category.

#------------------------------------------------------------------------------
# 13) VISUALIZE THE NUMBER OF OBSERVATIONS PER LAND COVER TYPE AND SPECIES
#------------------------------------------------------------------------------

windows()
p3 <- ggplot(matrix_full_eco, aes(x = Landcover, fill = species)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Count of Observations of Each Species by Land Cover",
    x = "Land cover",
    y = "Number of observations"
  ) +
  theme_minimal() 

# Display the plot
print(p3)

# Creates a bar plot showing how many observations of each species occur in each land cover type.
# The x-axis labels are rotated to make long land cover names easier to read.

#------------------------------------------------------------------------------
# 14) VISUALIZE THE NUMBER OF OBSERVATIONS PER LANDFORM AND SPECIES
#------------------------------------------------------------------------------

windows()
p4 <- ggplot(matrix_full_eco, aes(x = Landforms, fill = species)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Count of Observations of Each Species by Landform",
    x = "Landform",
    y = "Number of observations"
  ) +
  theme_minimal() 

# Display the plot
print(p4)

# Creates a bar plot showing how many observations of each species occur in each landform category.

#------------------------------------------------------------------------------
# 15) MAP OF IOLANA IOLAS OCCURRENCES BY LAND COVER
#------------------------------------------------------------------------------

# Keep only Iolana iolas observations
iolana_eco <- matrix_full_eco |>
  filter(grepl("Iolana|iolas", species, ignore.case = TRUE))

# Map génération 
windows()
p_iolana_eco <- ggplot(data = Switzerland) +
  geom_sf(fill = "grey95", color = "black") +
  geom_point(
    data = iolana_eco,
    aes(x = longitude, y = latitude, fill = Landcover),
    size = 3,
    shape = 21,
    color = "black",
    alpha = 0.8
  ) +
  labs(
    title = expression(italic("Iolana iolas") ~ "occurrences by land cover"),
    x = "Longitude",
    y = "Latitude",
    fill = "Land cover"
  ) +
  theme_minimal()

print(p_iolana_eco)

# Maps Iolana iolas occurrences and colors the points by land cover type.

#------------------------------------------------------------------------------
# 16) MAP OF COLUTEA ARBORESCENS OCCURRENCES BY LAND COVER
#------------------------------------------------------------------------------

# Keep only Colutea arborescens observations
colutea_eco <- matrix_full_eco |>
  filter(grepl("Colutea|arborescens", species, ignore.case = TRUE))

# Map generation
windows()
p_colutea_eco <- ggplot(data = Switzerland) +
  geom_sf(fill = "grey95", color = "black") +
  geom_point(
    data = colutea_eco,
    aes(x = longitude, y = latitude, fill = Landcover),
    size = 3,
    shape = 21,
    color = "black",
    alpha = 0.8
  ) +
  labs(
    title = expression(italic("Colutea arborescens") ~ "occurrences by land cover"),
    x = "Longitude",
    y = "Latitude",
    fill = "Land cover"
  ) +
  theme_minimal()

print(p_colutea_eco)

# Maps Colutea arborescens occurrences and colors the points by land cover type.

#------------------------------------------------------------------------------
# 17) SAVE FINAL ECOSYSTEM TABLE
#------------------------------------------------------------------------------

write.csv(
  matrix_full_eco,
  file = output_file,
  row.names = FALSE
)
