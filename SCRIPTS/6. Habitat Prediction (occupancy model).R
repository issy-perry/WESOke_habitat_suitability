# load packages
library(terra)
library(dplyr)
library(tidyr)
library(spOccupancy)
library(lubridate)
library(sf)

# load rasters
dist_road <- rast("./DATA/Rasters/NEW/DistanceToRoad.tif")
dist_water <- rast("./DATA/Rasters/NEW/DistanceToWaterFeature.tif")
forest_age <- rast("./DATA/Rasters/NEW/ForestAge.tif")
cut_block <- rast("./DATA/Rasters/NEW/RecentCutblock.tif")
rugosity <- rast("./DATA/Rasters/NEW/TerrainRugosity.tif")
canopy_height <- rast("./DATA/Rasters/NEW/MeanCanopyHeight.tif")

# load occupancy model results
load("./RESULTS/Occupancy/Occupancy_model.rda")

# create boundary of island
TWI <- rast("./DATA/Rasters/TWI.tif")
water <- rast("./DATA/Rasters/NEW/DistanceToWaterFeature.tif")
TWI <- project(TWI, "EPSG:4326")
water <- project(water, "EPSG:4326")
TWI <- ifel(TWI >= 2.7 & TWI <= 31, 1, TWI) # 1 = island
water <- ifel(water == 0,2,NA) # change distance to discrete
ISLAND <- merge(TWI, water)
ISLAND[ISLAND == 2] <- NA # change all water to be NA

# create stack of covariates
COVS <- c(canopy_height, forest_age, rugosity, dist_water, dist_road, cut_block)

# mask covariates to the island
TEST <- mask(COVS,ISLAND)

# aggregate the covariates so that predictions can actually happen
TEST <- aggregate(TEST, fact = 12, fun = "mean", na.rm = TRUE)

# pull coords of island
predict_df <- as.data.frame(TEST, xy = TRUE, na.rm = TRUE)

# rename columns
colnames(predict_df) <- c("x", "y","canopy_height", "forest_age", "rugosity", "dist_water", "dist_road", "cut_block")

# add easting, northing like spOccupancy needs
predict_coords <- st_as_sf(predict_df, coords = c("x", "y"), crs = 4326)
predict_coords <- st_transform(predict_coords, crs = 32611)
predict_coords <- cbind(predict_coords, st_coordinates(predict_coords))
predict_df$easting <- predict_coords$X
predict_df$northing <- predict_coords$Y

# remove X, Y for fun
predict_df$x <- NULL
predict_df$y <- NULL

# convert to km
predict_df$easting <- predict_df$easting / 1000
predict_df$northing <- predict_df$northing / 1000

coords <- as.matrix(predict_df[, c("easting", "northing")])

# setting intercept column to 0 rather than 1 so that it doesn't include an intercept value
X.0 <- cbind(intercept = 0, # normally 1 but I don't want to include the intercept
             canopy_height = predict_df$canopy_height,
             forest_age = predict_df$forest_age,
             rugosity = predict_df$rugosity,
             dist_water = predict_df$dist_water,
             dist_road = predict_df$dist_road,
             cut_block = predict_df$cut_block)
#load("./RESULTS/Occupancy/Occupancy_model.rda")

# convert to a matrix
X.0 <- as.matrix(X.0)

# generate predictions
out_predict <- predict(object = out, 
                       X.0 = X.0,
                       coords.0 = coords,
                       n.omp.threads = 5,
                       type = "occupancy",
                       verbose = TRUE)

# create dataframe from results
out_predict_df <- data.frame(x = predict_df$easting,
                             y = predict_df$northing,
                             mean.psi = apply(out_predict$psi.0.samples, 2, mean),
                             sd.psi = apply(out_predict$psi.0.samples, 2, sd))
# convert to a spatraster (a bit backwards but it's what works)
spatial_pnts <- vect(out_predict_df, geom = c("x", "y"), crs = "EPSG:32611")
ext(spatial_pnts)
spatial_pnts <- project(spatial_pnts, crs(ISLAND))
ext(spatial_pnts)
predict_rast <- rasterize(spatial_pnts, ISLAND, field = "mean.psi")
minmax(predict_rast)

# reproject to be the same as ctmm
predict_rast <- project(predict_rast, "EPSG:4326")
w <- matrix(1, nrow = 12, ncol = 12) # idk check
PRED <- focal(predict_rast, w = w, fun = "max", na.rm = TRUE)

# save outputs
writeRaster(PRED, "./RESULTS/Occupancy/predict_raster.tif", overwrite = TRUE)




