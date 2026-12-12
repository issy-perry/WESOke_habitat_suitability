
# load packages
library(terra)

# load rasters
dist_road <- rast("./DATA/Rasters/DistanceToRoad.tif")
dist_water <- rast("./DATA/Rasters/DistanceToWaterFeature.tif")
forest_age <- rast("./DATA/Rasters/ForestAge.tif")
cut_block <- rast("./DATA/Rasters/BinaryRecentCutblock.tif")
rugosity <- rast("./DATA/Rasters/TerrainRugosity.tif")
canopy_height <- rast("./DATA/Rasters/MeanCanopyHeight.tif")

# transform distance to rasters to include water outside of the island with no NAs
dist_road <- ifel(dist_road == 0,1,NA) # make everything with 0 distance a 1 and everything else NA
dist_road <- distance(dist_road) # bring it back to a "distance to" raster

# add zeros to NAs for other rasters; need 0s for occupancy model to fit
dist_water[is.na(dist_water)] <- 0 # all NA outside the island is water
forest_age[is.na(forest_age)] <- 0 # no forest; would keep NA but the occupancy model does not like it
rugosity[is.na(rugosity)] <- 0 # 0 rugosity (for owls) in the ocean
canopy_height[is.na(canopy_height)] <- 0 # no canopy where there is ocean
cut_block[is.na(cut_block)] <- 0 # no cutblocks in the ocean

# log scale distance to road and water
dist_road <- log1p(dist_road) # adds 1
dist_water <- log1p(dist_water) # adds 1

# linear scale the rest for better interpretability
canopy_height <- terra::scale(canopy_height, center = TRUE, scale = TRUE)
rugosity <- terra::scale(rugosity, center = TRUE, scale = TRUE)
forest_age <- terra::scale(forest_age, center = TRUE, scale = TRUE)

# reproject rasters
dist_road <- project(dist_road, "EPSG:4326")
dist_water <- project(dist_water, "EPSG:4326")
cut_block <- project(cut_block, "EPSG:4326", method = "near")
# ^^^ need to add "near" or it makes it continuous
forest_age <- project(forest_age, "EPSG:4326")
rugosity <- project(rugosity, "EPSG:4326")
canopy_height <- project(canopy_height, "EPSG:4326")

# save outputs
writeRaster(dist_road, "./DATA/Rasters/NEW/DistanceToRoad.tif", overwrite = TRUE)
writeRaster(dist_water, "./DATA/Rasters/NEW/DistanceToWaterFeature.tif", overwrite = TRUE)
writeRaster(forest_age, "./DATA/Rasters/NEW/ForestAge.tif", overwrite = TRUE)
writeRaster(cut_block, "./DATA/Rasters/NEW/RecentCutblock.tif", overwrite = TRUE)
writeRaster(rugosity, "./DATA/Rasters/NEW/TerrainRugosity.tif", overwrite = TRUE)
writeRaster(canopy_height, "./DATA/Rasters/NEW/MeanCanopyHeight.tif", overwrite = TRUE)
