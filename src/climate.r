###############################################################################
# ADD CLIMATE DATA TO AN EXISTING SPECIES COORDINATE TABLE
###############################################################################

# This script adds climate information to an existing occurrence table.
# It extracts current monthly climate data from CHELSA, adds annual mean
# temperature and precipitation for 2020, then compares current and future
# temperatures from May to August.

# Main workflow:
# 1. Load packages.
# 2. Define input and output files.
# 3. Load occurrence data and create a unique point ID.
# 4. Prepare coordinates for CHELSA extraction.
# 5. Extract 2020 annual mean temperature.
# 6. Extract 2020 annual mean precipitation.
# 7. Join annual climate variables to the occurrence table.
# 8. Plot annual temperature and precipitation distributions.
# 9. Extract current and future monthly temperatures from May to August.
# 10. Calculate temperature differences between current and future climate.
# 11. Plot current vs future temperatures for each month.
# 12. Save the final table.

#------------------------------------------------------------------------------
# 1) LOAD REQUIRED PACKAGES
#------------------------------------------------------------------------------

library(sf)             # modern spatial data handling
library(sp)             # spatial points
library(raster)         # raster data manipulation
library(ggplot2)        # data visualization
library(dplyr)          # table manipulation
library(Rchelsa)        # access CHELSA climate data
library(terra)          # modern spatial vector/raster tools

# Disable spherical geometry for simpler spatial operations
sf_use_s2(FALSE)

#------------------------------------------------------------------------------
# 2) DEFINE FILE PATHS
#------------------------------------------------------------------------------

# Input table already enriched with ecosystem and elevation data.
input_file <- "./data/matrix_full_eco_elev.csv"

# Output table that will contain the original data plus climate variables.
output_file <- "./data/matrix_full_eco_elev_clim.csv"

#------------------------------------------------------------------------------
# 3) LOAD OCCURRENCE DATA
#------------------------------------------------------------------------------

# Read the occurrence table enriched with ecosystem and topographic data
matrix_full_eco_elev <- read.csv(input_file)

# Adds a unique ID to each row.
# This is important because the same species can occur many times.
# Therefore, species name should not be used as a join key.
matrix_full_eco_elev <- matrix_full_eco_elev %>%
  mutate(point_id = row_number())

# Inspect the table
head(matrix_full_eco_elev)

#------------------------------------------------------------------------------
# 4) CREATE A SPATIAL OBJECT
#------------------------------------------------------------------------------
# CHELSA requires coordinates. We therefore create a spatial vector
# from the longitude and latitude columns.

# We converts the occurrence table into a terra spatial vector using longitude and latitude
pts_v <- terra::vect(
  matrix_full_eco_elev,
  geom = c("longitude", "latitude"),
  crs = "EPSG:4326"
)

# Extract simple coordinates as a standard data frame
coords_df <- as.data.frame(terra::geom(pts_v)[, c("x", "y")]) %>%
  rename(
    longitude = x,
    latitude = y
  ) %>%
  mutate(point_id = matrix_full_eco_elev$point_id)

# Check the coordinate table 
coords_df

#------------------------------------------------------------------------------
# 5) EXTRACT MONTHLY TEMPERATURE NEAR-SURFACE FOR 2020
#------------------------------------------------------------------------------

# CHELSA variable naming:
# - tas    = near-surface air temperature
# - pr     = precipitation
# Temperature values are often returned in Kelvin.
# Conversion to Celsius: °C = K - 273.15

# We extract monthly near-surface air temperature for all points from January to December 2020.
tas <- getChelsa(
  var       = "tas",
  coords    = coords_df %>% select(longitude, latitude),
  startdate = as.Date("2020-01-01"),
  enddate   = as.Date("2020-12-01"),
  dataset   = "chelsa-monthly"
)

# Here I had to define unique value cause some points had the same localisation 
names (tas) <- make.names(names(tas), unique = TRUE)

# Remove the time column, then convert to matrix
tas_mat <- tas %>%
  select(-time) %>%
  as.matrix()

# Calculate the mean across the 12 months for each point
# colMeans() works by column, and here each column corresponds to one point
tas_mean_k <- colMeans(tas_mat, na.rm = TRUE)

# Convert Kelvin to Celsius
tas_mean_c <- tas_mean_k - 273.15

# Create a table containing the new climate variable
tas_df <- data.frame(
  point_id = matrix_full_eco_elev$point_id,
  tas_mean_c = as.numeric(tas_mean_c)
)

# Check temperature table 
tas_df

#------------------------------------------------------------------------------
# 6) EXTRACT MONTHLY PRECIPITATION FOR 2020
#------------------------------------------------------------------------------
# Same idea than section 5A.

# We extract monthly precipitation for all points from January to December 2020.
prec_r <- getChelsa(
  var       = "pr",
  coords    = coords_df %>% select(longitude, latitude),
  startdate = as.Date("2020-01-01"),
  enddate   = as.Date("2020-12-01"),
  dataset   = "chelsa-monthly"
)

# Here I had to define unique value cause some points had the same localisation 
names (prec_r) <- make.names(names(prec_r), unique = TRUE)

# Remove the time column with dplyr, then convert to matrix
prec_mat <- prec_r %>%
  select(-time) %>%
  as.matrix()

# Calculate the mean across the 12 months for each point
prec_mean <- colMeans(prec_mat, na.rm = TRUE)

# Create a table containing the precipitation variable
prec_df <- data.frame(
  point_id = matrix_full_eco_elev$point_id,
  prec_mean_annual = as.numeric(prec_mean)
)

# Check precipitation table 
prec_df

#------------------------------------------------------------------------------
# 7) JOIN THE NEW CLIMATE VARIABLES TO THE ORIGINAL DATASET
#------------------------------------------------------------------------------
# This is the key teaching point:
# we start from an existing dataset and add new columns
# extracted from an external source.

# Adds annual temperature and precipitation variables to the original occurrence table.
# point_id is used as the join key because it is unique for each row.
species_climate_df <- matrix_full_eco_elev %>%
  left_join(tas_df, by = "point_id") %>%
  left_join(prec_df, by = "point_id")

species_climate_df

#------------------------------------------------------------------------------
# 8) CHECK THE RESULT
#------------------------------------------------------------------------------

dim(matrix_full_eco_elev) # original dimensions
dim(species_climate_df)   # enriched dimensions
names(species_climate_df) # column names after enrichment

#------------------------------------------------------------------------------
# 9) PLOT THE DISTRIBUTION OF ANNUAL MEAN Tas
#------------------------------------------------------------------------------

windows()

g1 <- ggplot(species_climate_df, aes(x = tas_mean_c, color = species, fill = species)) +
  geom_density(alpha = 0.4, adjust = 1.5) +
  theme_classic() +
  labs(
    title = "Annual mean Temperature (2020)",
    x = "Annual mean Temperature (°C)",
    y = "Density",
    color = "Species",
    fill = "Species"
  )

print(g1)

# Creates density curves showing the distribution of annual mean temperature
# for each species.

#------------------------------------------------------------------------------
# 10) PLOT THE DISTRIBUTION OF ANNUAL MEAN PRECIPITATION
#------------------------------------------------------------------------------

windows()

g2 <- ggplot(species_climate_df, aes(x = prec_mean_annual, color = species, fill = species)) +
  geom_density(alpha = 0.4, adjust = 1.5) +
  theme_classic() +
  labs(
    title = "Annual mean Precipitation (2020)",
    x = "Annual mean precipitation",
    y = "Density",
    color = "Species",
    fill = "Species"
  )

print(g2)

# Creates density curves showing the distribution of annual mean precipitation
# for each species.

#------------------------------------------------------------------------------
# 11)  CURRENT CLIMATE VS FUTURE CLIMATE
#------------------------------------------------------------------------------

# Here, we select climate data from May to August.
# According to lepido.ch, these are the months during which adults are observed.

# ------------------------------------------------------------
# 11A) CURRENT CLIMATE: May to August temperature
#      climatology over 1981-2010
# ------------------------------------------------------------

# May temperature
tas_cur_may <- getChelsa(
  var     = "tas",
  coords  = coords_df %>% select(longitude, latitude),
  date    = c(5, 1981, 2010),   # May climatology
  dataset = "chelsa-climatologies"
)

# June temperature  
tas_cur_june <- getChelsa(
  var     = "tas",
  coords  = coords_df %>% select(longitude, latitude),
  date    = c(6, 1981, 2010),   # June climatology
  dataset = "chelsa-climatologies"
)

# July temperature  
tas_cur_july <- getChelsa(
  var     = "tas",
  coords  = coords_df %>% select(longitude, latitude),
  date    = c(7, 1981, 2010),   # July climatology
  dataset = "chelsa-climatologies"
)

# August temperature  
tas_cur_aug <- getChelsa(
  var     = "tas",
  coords  = coords_df %>% select(longitude, latitude),
  date    = c(8, 1981, 2010),   # August climatology
  dataset = "chelsa-climatologies"
)

# Here I had to define unique value cause some points had the same localisation.
names (tas_cur_may) <- make.names(names(tas_cur_may), unique = TRUE)
names (tas_cur_june) <- make.names(names(tas_cur_june), unique = TRUE)
names (tas_cur_july) <- make.names(names(tas_cur_july), unique = TRUE)
names (tas_cur_aug) <- make.names(names(tas_cur_aug), unique = TRUE)


# Defines a small helper function to extract one temperature value per point
# and convert it from Kelvin to Celsius.
# This avoids repeating the same code for every month.
extract_chelsa_temp_c <- function(x) {
  x %>%
    select(-any_of("time")) %>%
    as.matrix() %>%
    colMeans(na.rm = TRUE) - 273.15
}

# I create a table with one current temperature column per month.
tas_cur_may_aug_df <- data.frame(
  point_id = matrix_full_eco_elev$point_id,
  tas_current_may_c    = extract_chelsa_temp_c(tas_cur_may),
  tas_current_june_c   = extract_chelsa_temp_c(tas_cur_june),
  tas_current_july_c   = extract_chelsa_temp_c(tas_cur_july),
  tas_current_august_c = extract_chelsa_temp_c(tas_cur_aug)
)

# Check table 
tas_cur_may_aug_df

# ------------------------------------------------------------
# 11B) FUTURE CLIMATE: May to August temperature in 2050 under SSP126
# ------------------------------------------------------------

# May temperature  
tas_fut_may <- getChelsa(
  var     = "tas",
  coords  = coords_df %>% select(longitude, latitude),
  date    = as.Date("2050-05-01"),
  dataset = "chelsa-climatologies",
  ssp     = "ssp126",
  forcing = "MPI-ESM1-2-HR"
)

# June temperature  
tas_fut_june <- getChelsa(
  var     = "tas",
  coords  = coords_df %>% select(longitude, latitude),
  date    = as.Date("2050-06-01"),
  dataset = "chelsa-climatologies",
  ssp     = "ssp126",
  forcing = "MPI-ESM1-2-HR"
)

# July temperature  
tas_fut_july <- getChelsa(
  var     = "tas",
  coords  = coords_df %>% select(longitude, latitude),
  date    = as.Date("2050-07-01"),
  dataset = "chelsa-climatologies",
  ssp     = "ssp126",
  forcing = "MPI-ESM1-2-HR"
)

# August temperature  
tas_fut_aug <- getChelsa(
  var     = "tas",
  coords  = coords_df %>% select(longitude, latitude),
  date    = as.Date("2050-08-01"),
  dataset = "chelsa-climatologies",
  ssp     = "ssp126",
  forcing = "MPI-ESM1-2-HR"
)

# Here I had to define unique value cause some points had the same localisation 
names (tas_fut_may) <- make.names(names(tas_fut_may), unique = TRUE)
names (tas_fut_june) <- make.names(names(tas_fut_june), unique = TRUE)
names (tas_fut_july) <- make.names(names(tas_fut_july), unique = TRUE)
names (tas_fut_aug) <- make.names(names(tas_fut_aug), unique = TRUE)

# I create a table with one future temperature column per month.
tas_fut_may_aug_df <- data.frame(
  point_id = matrix_full_eco_elev$point_id,
  tas_future_may_2050_c    = extract_chelsa_temp_c(tas_fut_may),
  tas_future_june_2050_c   = extract_chelsa_temp_c(tas_fut_june),
  tas_future_july_2050_c   = extract_chelsa_temp_c(tas_fut_july),
  tas_future_august_2050_c = extract_chelsa_temp_c(tas_fut_aug)
)

# Check table
tas_fut_may_aug_df

# ------------------------------------------------------------
# 11C) ADD CURRENT AND FUTURE MAY TO AUGUST TEMPERATURE TO THE ORIGINAL TABLE
# ------------------------------------------------------------

# I add current and future monthly temperatures to the main table.
# Then I calculate one delta column per month.
# Delta = future temperature - current temperature.
matrix_full_eco_elev_clim <- species_climate_df %>%
  left_join(tas_cur_may_aug_df, by = "point_id") %>%
  left_join(tas_fut_may_aug_df, by = "point_id") %>%
  mutate(
    delta_tas_may_c    = tas_future_may_2050_c    - tas_current_may_c,
    delta_tas_june_c   = tas_future_june_2050_c   - tas_current_june_c,
    delta_tas_july_c   = tas_future_july_2050_c   - tas_current_july_c,
    delta_tas_august_c = tas_future_august_2050_c - tas_current_august_c
  )

matrix_full_eco_elev_clim

head(matrix_full_eco_elev_clim)
names(matrix_full_eco_elev_clim)

# ------------------------------------------------------------
# 12) PLOT CURRENT VS FUTURE TEMPERATURE
# ------------------------------------------------------------

# May plot
windows()

g3 <-ggplot(matrix_full_eco_elev_clim, aes(x = tas_current_may_c, y = tas_future_may_2050_c, color = species)) +
  geom_point(size = 3) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  theme_classic() +
  labs(
    title = "Current vs future May temperature",
    x = "Current May temperature (°C)",
    y = "Future May temperature in 2050 (°C)",
    color = "Species"
  )
print(g3)

# Display the May current vs future temperature plot.

# June plot
windows()

g4 <-g3 <-ggplot(matrix_full_eco_elev_clim, aes(x = tas_current_june_c, y = tas_future_june_2050_c, color = species)) +
  geom_point(size = 3) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  theme_classic() +
  labs(
    title = "Current vs future June temperature",
    x = "Current June temperature (°C)",
    y = "Future June temperature in 2050 (°C)",
    color = "Species"
  )
print(g4)

# Display the June current vs future temperature plot.

# July plot
windows()

g5 <-g3 <-ggplot(matrix_full_eco_elev_clim, aes(x = tas_current_july_c, y = tas_future_july_2050_c, color = species)) +
  geom_point(size = 3) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  theme_classic() +
  labs(
    title = "Current vs future July temperature",
    x = "Current July temperature (°C)",
    y = "Future July temperature in 2050 (°C)",
    color = "Species"
  )

print(g5)

# Display the July current vs future temperature plot.

# August plot
windows()

g6 <-ggplot(matrix_full_eco_elev_clim, aes(x = tas_current_august_c, y = tas_future_august_2050_c, color = species))+
  geom_point(size = 3) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  theme_classic() +
  labs(
    title = "Current vs future August temperature",
    x = "Current August temperature (°C)",
    y = "Future August temperature in 2050 (°C)",
    color = "Species"
  )
print(g6)

# Display the August current vs future temperature plot.

#------------------------------------------------------------------------------
# 13) SAVE FINAL TABLE
#------------------------------------------------------------------------------

# I save the final occurrence table enriched with ecosystem, elevation,
# annual climate data, current monthly temperatures, future monthly temperatures,
# and temperature deltas.
write.csv(
  matrix_full_eco_elev_clim,
  file = output_file,
  row.names = FALSE
)

# The output file contains the final climate-enriched occurrence table.
