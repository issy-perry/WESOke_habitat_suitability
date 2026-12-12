# load packages
library(terra)
library(dplyr)
library(tidyr)
library(spOccupancy)
library(lubridate)
library(sf)
# load data
grid1 <- read.csv("./DATA/Raw_data/grid1_verified_detections_combined.csv")
grid2 <- read.csv("./DATA/Raw_data/grid2_verified_detections_combined.csv")
gridvargas <- read.csv("./DATA/Raw_data/aru_detections_vargas.csv")

# load rasters
dist_road <- rast("./DATA/Rasters/NEW/DistanceToRoad.tif")
dist_water <- rast("./DATA/Rasters/NEW/DistanceToWaterFeature.tif")
forest_age <- rast("./DATA/Rasters/NEW/ForestAge.tif")
cut_block <- rast("./DATA/Rasters/NEW/RecentCutblock.tif")
rugosity <- rast("./DATA/Rasters/NEW/TerrainRugosity.tif")
canopy_height <- rast("./DATA/Rasters/NEW/MeanCanopyHeight.tif")

# remove NAs from vargas
gridvargas <- gridvargas[!is.na(gridvargas$MANUAL.ID),]

# rename columns and remove unnecessary ones so that they're consistent across dataframes
gridvargas <- gridvargas %>%
  rename(latitude = Latitude,
         longitude = Longitude,
         detection_time = DETECT_DATETIME,
         detected = MANUAL.ID,
         aru_site_id = SITE_ID) %>%
  select(latitude, longitude, detection_time, detected, aru_site_id)

# remove unnecessary columns from the rest of the grids
grid1[c("IN_FILE","OFFSET")] <- NULL
grid2[c("IN_FILE","OFFSET")] <- NULL

# add detection information
grid1$detected <- ifelse(grid1$detected == "barred_owl", 0, 1)
grid2$detected <- ifelse(grid2$detected == "barred_owl", 0, 1)
gridvargas$detected <- ifelse(gridvargas$detected %in% c("WESO-F","WESO-M","WESO-MF", "WESO-U"), 1, 0)

# add habitat information to ARU locations
#grid1
grid1$dist_road <- terra::extract(dist_road, grid1[,c("longitude", "latitude")], ID = FALSE)[,1]
grid1$dist_water <- terra::extract(dist_water, grid1[,c("longitude", "latitude")], ID = FALSE)[,1]
grid1$forest_age <- terra::extract(forest_age, grid1[,c("longitude", "latitude")], ID = FALSE)[,1]
grid1$cut_block<- terra::extract(cut_block, grid1[,c("longitude", "latitude")], ID = FALSE)[,1]
grid1$rugosity <- terra::extract(rugosity, grid1[,c("longitude", "latitude")], ID = FALSE)[,1]
grid1$canopy_height <- terra::extract(canopy_height, grid1[,c("longitude", "latitude")], ID = FALSE)[,1]
# grid 2
grid2$dist_road <- terra::extract(dist_road, grid2[,c("longitude", "latitude")], ID = FALSE)[,1]
grid2$dist_water <- terra::extract(dist_water, grid2[,c("longitude", "latitude")], ID = FALSE)[,1]
grid2$forest_age <- terra::extract(forest_age, grid2[,c("longitude", "latitude")], ID = FALSE)[,1]
grid2$cut_block<- terra::extract(cut_block, grid2[,c("longitude", "latitude")], ID = FALSE)[,1]
grid2$rugosity <- terra::extract(rugosity, grid2[,c("longitude", "latitude")], ID = FALSE)[,1]
grid2$canopy_height <- terra::extract(canopy_height, grid2[,c("longitude", "latitude")], ID = FALSE)[,1]
#gridvargas
gridvargas$dist_road <- terra::extract(dist_road, gridvargas[,c("longitude", "latitude")], ID = FALSE)[,1]
gridvargas$dist_water <- terra::extract(dist_water, gridvargas[,c("longitude", "latitude")], ID = FALSE)[,1]
gridvargas$forest_age <- terra::extract(forest_age, gridvargas[,c("longitude", "latitude")], ID = FALSE)[,1]
gridvargas$cut_block<- terra::extract(cut_block, gridvargas[,c("longitude", "latitude")], ID = FALSE)[,1]
gridvargas$rugosity <- terra::extract(rugosity, gridvargas[,c("longitude", "latitude")], ID = FALSE)[,1]
gridvargas$canopy_height <- terra::extract(canopy_height, gridvargas[,c("longitude", "latitude")], ID = FALSE)[,1]

# reformat detection times to be time of day and day of year
# grid 1
grid1$detection_time <- ymd_hms(grid1$detection_time)
grid1$day <- yday(grid1$detection_time) # vingette says use ymd but that doesn't work
class(grid1$day) # numeric in vingette as well
grid1$tod <- hour(grid1$detection_time) * 60 + minute(grid1$detection_time) + second(grid1$detection_time) / 60
class(grid1$tod) # numeric in vingette as well
# grid 2
grid2$detection_time <- ymd_hms(grid2$detection_time)
grid2$day <- yday(grid2$detection_time) # vingette says use ymd but that doesn't work
class(grid2$day) # numeric in vingette as well
grid2$tod <- hour(grid2$detection_time) * 60 + minute(grid2$detection_time) + second(grid2$detection_time) / 60
class(grid2$tod) # numeric in vingette as well
# vargas
gridvargas$detection_time <- ymd_hm(gridvargas$detection_time)
gridvargas$day <- yday(gridvargas$detection_time)
gridvargas$tod <- hour(gridvargas$detection_time) * 60 + minute(gridvargas$detection_time) + second(gridvargas$detection_time) / 60


# reproject latlong to just coordinates (spOccupancy doesn't like lat long) (rown needs to be obs)
# grid 1
grid1_coords <- st_as_sf(grid1[c("longitude","latitude")], coords = c("longitude", "latitude"), crs = 4326)
grid1_coords <- st_transform(grid1_coords, crs = 32611) # makes it easting, northing for vancouver island
grid1_coords <- cbind(grid1_coords, st_coordinates(grid1_coords))
grid1$easting <- grid1_coords$X
grid1$northing <- grid1_coords$Y
# grid 2
grid2_coords <- st_as_sf(grid2[c("longitude","latitude")], coords = c("longitude", "latitude"), crs = 4326)
grid2_coords <- st_transform(grid2_coords, crs = 32611) # makes it easting, northing for vancouver island
grid2_coords <- cbind(grid2_coords, st_coordinates(grid2_coords))
grid2$easting <- grid2_coords$X
grid2$northing <- grid2_coords$Y
# vargas
gridvargas_coords <- st_as_sf(gridvargas[c("longitude","latitude")], coords = c("longitude", "latitude"), crs = 4326)
gridvargas_coords <- st_transform(gridvargas_coords, crs = 32611) # makes it easting, northing for Vancouver island
gridvargas_coords <- cbind(gridvargas_coords, st_coordinates(gridvargas_coords))
gridvargas$easting <- gridvargas_coords$X
gridvargas$northing <- gridvargas_coords$Y

# add site information
grid1$grid <- "grid_1"
grid2$grid <- "grid_2"
gridvargas$grid <- "Vargas"

# bind dataframes together
TOTAL <- bind_rows(grid1, grid2, gridvargas)

# add zeros to na rows for forest age (model will not accept NAs)
TOTAL[is.na(TOTAL$forest_age), "forest_age"] <- 0

# remove NA timestamp row (just a few)
TOTAL <- TOTAL[!is.na(TOTAL$tod),]

# do an angular transformation on time of day so that data are treated the same rather than far apart
theta <- (2*pi*TOTAL$tod) / 1440

# doing both sin and cos just to see (only one will be included in model)
TOTAL$tod_sin <- sin(theta)
TOTAL$tod_cos <- cos(theta)

# get # of visits per aru
TOTAL <- TOTAL[order(TOTAL$aru_site_id, TOTAL$detection_time),] # reorder timestamps
TOTAL$visit <- ave(seq_len(nrow(TOTAL)), TOTAL$aru_site_id, FUN = seq_along) # add column for visit

# pivot df to be in correct layout
y <- TOTAL %>%
  select(aru_site_id, visit, detected) %>%
  pivot_wider(
    names_from = visit,
    values_from = detected, # pull binary observations
    names_prefix = "visit_" # add a prefix so it doesn't freak out
  ) %>%
  arrange(aru_site_id) %>%
  select(-aru_site_id)
# make sure it's a daraframe class
y <- as.data.frame(y) 

# pull coordinates for each aru
coords <- TOTAL %>%
  distinct(aru_site_id, easting, northing) %>%
  arrange(aru_site_id) %>%
  select(easting, northing) 
# make sure it's a daraframe class
coords <- as.data.frame(coords)
# convert m to km
coords <- coords/1000

# pull covariate information
occ.covs <- TOTAL %>%
  distinct(aru_site_id, dist_road, dist_water, forest_age, rugosity, canopy_height, cut_block) %>%
  arrange(aru_site_id) %>%
  select(dist_road, dist_water, forest_age, rugosity, canopy_height, cut_block) 
# make sure it's a daraframe class
occ.covs <- as.data.frame(occ.covs)

# pull detection observations
# time of day
tod_sin <- TOTAL %>%
  select(aru_site_id, visit, tod_sin) %>%
  pivot_wider(
    names_from = visit,
    values_from = tod_sin, # pull binary observations
    names_prefix = "visit_" # add a prefix so it doesn't freak out
  ) %>%
  arrange(aru_site_id) %>%
  select(-aru_site_id)
tod <- as.data.frame(tod_sin)
# julian day
day <- TOTAL %>%
  select(aru_site_id, visit, day) %>%
  pivot_wider(
    names_from = visit,
    values_from = day, # pull binary observations
    names_prefix = "visit_" # add a prefix so it doesn't freak out
  ) %>%
  arrange(aru_site_id) %>%
  select(-aru_site_id)
day <- as.data.frame(day)
# distance to water
dist_water <- TOTAL %>%
  select(aru_site_id, visit, dist_water) %>%
  pivot_wider(
    names_from = visit,
    values_from = dist_water, # pull binary observations
    names_prefix = "visit_" # add a prefix so it doesn't freak out
  ) %>%
  arrange(aru_site_id) %>%
  select(-aru_site_id)
dist_water <- as.data.frame(dist_water)

OCCU_list <- list(y = y,
                  occ.covs = occ.covs,
                  det.covs = list(day = day,
                                  tod = tod,
                                  dist_water = dist_water),
                  coords = coords
)



# add NA to observations because it's being weird
OCCU_list$y[is.na(OCCU_list$det.covs$day) | is.na(OCCU_list$det.covs$tod)] <- NA

# remove rasters from environemnt
rm(canopy_height, cut_block, dist_road, dist_water, forest_age, rugosity)


# 
beta <- c(0.5, 0.25, 0.65, -0.15,-0.65, -0.75, -0.85) # intercept, canopy_height + forest_age + rugosity + dist_water + dist_road + cut_block
alpha <- c(0.5, 0.1, 0.1, 0.1) # intercept, day, tod # WAS 0.1
phi_min <- 3 / min(dist(OCCU_list$coords)) # minimum distance between two mics
phi_max <- 3 / max(dist(OCCU_list$coords)) # maximumdistance between two mics
sigma.sq.ig <- c(3,1) #2,1 in previous
sigma.sq <- 2

# set priors
oven.priors <- list(alpha.normal = list(mean = 0, var = 2.72), 
                    beta.normal = list(mean = 0, var = 2.72), #,0.5,0.5
                    phi.unif = c(phi_max, phi_min),
                    sigma.sq.ig = sigma.sq.ig
)
# set inits
oven.inits <- list(alpha = alpha, 
                   beta = beta, 
                   phi = 3, # normally phi_min but that is preventing the model from converging
                   sigma.sq = sigma.sq,
                   w = rep(0, nrow(OCCU_list$coords)),
                   z = apply(OCCU_list$y, 1, max, na.rm = TRUE))


# run habitat occupancy model
out <- spPGOcc(occ.formula = ~ canopy_height + forest_age + rugosity + dist_water + dist_road + cut_block,
               det.formula = ~ day + tod + dist_water,
               data = OCCU_list,
               inits = oven.inits,
               priors = oven.priors,
               n.batch = 500, # 150
               batch.length = 100, 
               n.burn = 15000, # < batch length * batch
               n.chains = 6,
               n.thin = 10,
               n.neighbors = 25,
               tuning = list(phi = 0.15),
               cov.model = 'exponential', 
               NNGP = TRUE,
               verbose = TRUE
) # increasing threads using n.omp.threads for spatial models can greatly reduce run times

# print results
summary(out)


save(out, file = "./RESULTS/Occupancy/Occupancy_model.rda")

