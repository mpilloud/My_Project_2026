###############################################################################
# COMBINING GBIF + iNaturalist OCCURRENCES
###############################################################################

# This script downloads occurrence records for Iolana iolas from GBIF and
# iNaturalist, standardizes both datasets, combines them, filters the records,
# removes duplicates, saves a cleaned Iolana dataset, then combines it with the
# cleaned Colutea arborescens dataset to create a final two-species table.

# Main workflow:
# 1. Load packages.
# 2. Define user parameters.
# 3. Load the Switzerland boundary.
# 4. Download and format GBIF data.
# 5. Download and format iNaturalist data.
# 6. Combine GBIF and iNaturalist records.
# 7. Filter records by date and geographic extent.
# 8. Remove duplicates and check species consistency.
# 9. Save the cleaned Iolana table.
# 10. Combine Iolana and Colutea tables.
# 11. Map both species together.

# =========================
# 1) PACKAGES
# =========================
install.packages(c("rinat","sf","rgbif","raster","ggplot2","rnaturalearth","dplyr"))

library(rgbif)         # access to GBIF data
library(rnaturalearth) # country maps
library(ggplot2)       # graphics
library(rinat)         # access to iNaturalist data
library(raster)        # spatial extent management
library(dplyr)         # table manipulation
library(sf)            # modern spatial objects

# Disable spherical geometry for simpler spatial operations
sf_use_s2(FALSE)

###############################################################################
# 2) USER PARAMETERS
###############################################################################

# Species of interest
myspecies <- "Iolana iolas"

# Maximum number of GBIF records to download
gbif_limit <- 5000

# Time filtering period
date_start <- as.Date("1950-01-01")
date_end   <- as.Date("2025-12-31")

# Simplified geographic extent for Switzerland. These values define an approximate geographic area around Switzerland
xmin <- 6
xmax <- 11
ymin <- 46
ymax <- 48

###############################################################################
# 3) BASE MAP: SWITZERLAND
# This section downloade the geographic outline of Switzerland
###############################################################################

# Download the outline of Switzerland. Download the polygon "Switzerland"
switzerland <- ne_countries(
  scale = "medium",
  returnclass = "sf",
  country = "Switzerland"
)

# Simple visualization of the map. Checking that boundary has been correctly imported 

g0 <- ggplot(data = switzerland) +
  geom_sf(fill = "grey95", color = "black") +
  theme_classic()

###############################################################################
# 4) DOWNLOAD GBIF DATA
# In this section, we download GBIF observation for our species.

###############################################################################

# Download occurrences with coordinates. This code ask for 5000 records of C. arborescens in Switzerland
gbif_raw <- occ_data(
  scientificName = myspecies,
  hasCoordinate = TRUE,
  country = "CH",
  limit = gbif_limit
)

# Extract the main data table
gbif_switzerland <- gbif_raw$data

# Remove invalid coordinates and keep points within Switzerland
gbif_switzerland <- gbif_switzerland |>
  filter(
    !is.na(decimalLongitude),
    !is.na(decimalLatitude),
    !(decimalLongitude == 0 & decimalLatitude == 0)
  )

# Quick inspection
head(gbif_switzerland)
names(gbif_switzerland)

# Check number of records
nrow(gbif_switzerland)

# Quick base plot for checking the position of GBIF points
p0 <- plot(
  gbif_switzerland$decimalLongitude,
  gbif_switzerland$decimalLatitude,
  pch = 16,
  col = "darkgreen",
  xlab = "Longitude",
  ylab = "Latitude"
)

# Map showing GBIF occurrences only. Visually check the location of GBIF occurences
windows()
g1 <- ggplot(data = switzerland) +
  geom_sf(fill = "grey95", color = "black") +
  geom_point(
    data = gbif_switzerland,
    aes(x = decimalLongitude, y = decimalLatitude),
    size = 3,
    shape = 21,
    fill = "darkgreen",
    color = "black"
  ) +
  labs(
  title = expression(italic("Iolana iolas") ~ "GBIF occurrences in Switzerland")
  ) +
  theme_classic()

print(g1)

###############################################################################
# 5) FORMAT GBIF DATA
# In this section we convert the GBIF data into simple standardized format
###############################################################################

# Keep only the useful columns (species, latitude, longitude, observation date, data source)
# eventDate may contain date + time; as.Date() keeps only the date
data_gbif <- data.frame(
  species   = gbif_switzerland$species,
  latitude  = gbif_switzerland$decimalLatitude,
  longitude = gbif_switzerland$decimalLongitude,
  date_obs  = as.Date(gbif_switzerland$eventDate),
  source    = "gbif"
)

# Check structure of the formated table
head(data_gbif)
str(data_gbif)

###############################################################################
# 6) DOWNLOAD iNaturalist DATA
# In this section, we download INaturalist observation for our species.
###############################################################################

# Query iNaturalist for the same species in Switzerland
# place_id = "switzerland" usually works with rinat
inat_raw <- get_inat_obs(
  query = myspecies,
  place_id = "switzerland"
)

# Inspect the structure
head(inat_raw)
names(inat_raw)

# Map showing iNaturalist occurrences only
windows()
g2 <- ggplot(data = switzerland) +
  geom_sf(fill = "grey95", color = "black") +
  geom_point(
    data = inat_raw,
    aes(x = longitude, y = latitude),
    size = 3,
    shape = 21,
    fill = "darkred",
    color = "black"
  ) +
  labs(
  title = expression(italic("Iolana iolas") ~ "INaturalist occurrences in Switzerland")
  ) +
  theme_classic()

print(g2)

###############################################################################
# 7) FORMAT iNaturalist DATA
# Same idea as "5)". We put INaturalist date into the same format as GBIF data
###############################################################################

# In most rinat versions the observation date is stored in observed_on
# Convert it to Date format
data_inat <- data.frame(
  species   = inat_raw$scientific_name,
  latitude  = inat_raw$latitude,
  longitude = inat_raw$longitude,
  date_obs  = as.Date(inat_raw$observed_on),
  source    = "inat"
)

# Check structure
head(data_inat)
str(data_inat)

###############################################################################
# 8) MERGE THE TWO DATABASES
# Here, we combine GBIF and INaturalist records
###############################################################################

# IMPORTANT:
# Here we want to STACK GBIF and iNaturalist observations.
# Therefore we use bind_rows() instead of merge().
matrix_full <- bind_rows(data_gbif, data_inat)

# Check results
head(matrix_full)
table(matrix_full$source, useNA = "ifany")
summary(matrix_full$date_obs)

###############################################################################
# 9) TIME FILTERING BETWEEN TWO DATES
# Now, we start cleaning the table. This section keeps only observations within the selection time period
###############################################################################

# Keep only observations within the selected time interval
matrix_full_date <- matrix_full |>
  filter(!is.na(date_obs)) |>
  filter(date_obs >= date_start & date_obs <= date_end)

# Check results
head(matrix_full_date)
summary(matrix_full_date$date_obs)
table(matrix_full_date$source)

###############################################################################
# 10) MAP OF COMBINED DATA
# We create a map with GBIF and INat records together
###############################################################################

g4 <- ggplot(data = switzerland) +
  geom_sf(fill = "grey95", color = "black") +
  geom_point(
    data = matrix_full_date,
    aes(x = longitude, y = latitude, fill = source),
    size = 3,
    shape = 21,
    color = "black",
    alpha = 0.8
  ) +
  theme_classic()

###############################################################################
# 11) DEFINE A SIMPLE SPATIAL EXTENT
###############################################################################
# This section defines a rectangular geographic area around switzerland 
################################################################################
##### Crop the background using coordinates

library(sf)

sf_use_s2(FALSE)

# Define the spatial extent
extent(switzerland)
ext_switzerland_cut <- as(raster::extent(6, 11, 45.5, 48), "SpatialPolygons")

# Crop Switzerland map to the defined extent
switzerland_crop <- st_crop(switzerland, ext_switzerland_cut)

# Plot cropped map with occurrence points
g5 <- ggplot(data = switzerland_crop) +
  geom_sf() +
  geom_point(
    data = matrix_full_date,
    aes(x = longitude, y = latitude, fill = source),
    size = 4,
    shape = 23
  ) +
  theme_classic()

################################################################################
# 12) EXCLUDE POINTS OUTSIDE THE SPECIFIED SPATIAL EXTENT
# We convert occurrence records into spatial object. We only keep the point located inside the area
##############################################################################

# Convert occurrences to sf object
data_gbif_sf <- st_as_sf(
  matrix_full_date,
  coords = c("longitude", "latitude"),
  crs = 4326
)

# Convert cropped Switzerland polygon to sf
switzerland_crop_sf <- st_as_sf(switzerland_crop)

# Identify points located inside the spatial extent
cur_data <- matrix_full_date[
  as.matrix(
    st_intersects(data_gbif_sf, switzerland_crop_sf)
  ),
]
# Plot cropped Switzerland map with filtered points
g6 <- ggplot(data = switzerland_crop) +
  geom_sf() +
  geom_point(
    data = cur_data,
    aes(x = longitude, y = latitude, fill = source),
    size = 4,
    shape = 23
  ) +
  theme_classic()

###############################################################################
# 13) FINAL CHECKS: DUPLICATES AND SPECIES CONSISTENCY
# This section cleans the final dataset
###############################################################################

# Check duplicates within each source
duplicate_within_source <- cur_data |>
  count(source, species, latitude, longitude, date_obs, sort = TRUE) |>
  filter(n > 1)
duplicate_within_source

# Remove duplicates within each source
cur_data_noduplicate_source <- cur_data |>
  distinct(source, species, latitude, longitude, date_obs, .keep_all = TRUE)

# Check duplicates between sources
duplicate_between_sources <- cur_data_noduplicate_source |>
  count(species, latitude, longitude, date_obs, sort = TRUE) |>
  filter(n > 1)
duplicate_between_sources

# Remove duplicates between sources
cur_data_clean <- cur_data_noduplicate_source |>
  distinct(species, latitude, longitude, date_obs, .keep_all = TRUE)

# 3) Check if all rows belong to the target species
wrong_species <- cur_data_clean |>
  filter(
    is.na(species) |
      trimws(tolower(species)) != trimws(tolower(myspecies))
  )
wrong_species

# Keep only the target species
cur_data_clean <- cur_data_clean |>
  filter(
    !is.na(species),
    trimws(tolower(species)) == trimws(tolower(myspecies))
  )

# Remove rows with NA
cur_data_clean <- cur_data_clean |>
  filter(
    !is.na(species),
    !is.na(latitude),
    !is.na(longitude),
    !is.na(date_obs),
    !is.na(source)
  )

# Final summary of the cleaned data
summary(cur_data_clean)

###############################################################################
# 14) FINAL MAP OF COMBINED DATA
# This section created a final map after all filtering and cleaning steps
###############################################################################

windows()
final_plot <- ggplot(data = switzerland) +
  geom_sf(fill = "grey95", color = "black") +
  geom_point(
    data = cur_data_clean,
    aes(x = longitude, y = latitude, fill = source),
    size = 3,
    shape = 21,
    color = "black",
    alpha = 0.8
  ) +
  labs(
  title = expression(italic("Iolana iolas") ~ "occurrences in Switzerland")
  ) +
theme_classic()

print(final_plot)
###############################################################################
# 15)  FINAL TABLE
# We save the cleanded dataset into a new file
###############################################################################

# Save filtered occurrence table
write.csv(
  cur_data_clean,
  file = "./data/Iolana.csv",
  row.names = FALSE
)

###############################################################################
# 16)  FINAL TABLE WITH THE TWO SPECIES
# Combining C. arborescens and Iolona dataset into a single table 
###############################################################################

# Read the cleanded occurrence tables
colutea_final <- read.csv("./data/Colutea.csv")
iolana_final  <- read.csv("./data/Iolana.csv")

# Combine the two cleaned datasets into a single table
combined_matrix <- bind_rows(colutea_final, iolana_final)

#save the combined table as a new file
write.csv(
  combined_matrix,
  file = "./data/matrix_full.csv",
  row.names = FALSE
)

###############################################################################
# 17) FINAL MAP OF THE TWO SPECIES TOGETHER
# This map shows the distribution of both species on the same map.
# Each species is represented by a different color.
###############################################################################

windows()

species_map <- ggplot(data = switzerland) +
  geom_sf(fill = "grey95", color = "black") +
  geom_point(
    data = combined_matrix,
    aes(x = longitude, y = latitude, color = species),
    size = 3,
    alpha = 0.8
  ) +
  labs(
    title = "Distribution of the two species in Switzerland",
    x = "Longitude",
    y = "Latitude",
    color = "Species"
  ) +
  theme_classic()

print(species_map)
