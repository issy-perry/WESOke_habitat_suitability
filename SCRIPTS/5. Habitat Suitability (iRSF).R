# load packages
library(raster)
library(ctmm)
library(stringr)
library(sf)
library(terra)
library(tictoc)

# load RSF
load("./RESULTS/RSFs/ctmm_mean_RSF_new.rda")

# load rasters
dist_road <- rast("./DATA/Rasters/NEW/DistanceToRoad.tif")
dist_water <- rast("./DATA/Rasters/NEW/DistanceToWaterFeature.tif")
forest_age <- rast("./DATA/Rasters/NEW/ForestAge.tif")
cut_block <- rast("./DATA/Rasters/NEW/RecentCutblock.tif")
rugosity <- rast("./DATA/Rasters/NEW/TerrainRugosity.tif")
canopy_height <- rast("./DATA/Rasters/NEW/MeanCanopyHeight.tif")

# create a spatraster of the island of victoria
water <- rast("./DATA/Rasters/DistanceToWaterFeature.tif")
ISLAND <-  ifel(water >= 0 & water <= 6956.472, 1, water) #1 = island, CHECK THAT 50 IS THE MAX
terra::plot(ISLAND)
ISLAND <- ifel(ISLAND == 1, 1, 0)
ISLAND <- project(ISLAND, "EPSG:4326")
terra::plot(ISLAND)
ISLAND <- raster(ISLAND)
ISLAND <- as.factor(ISLAND)


# create suitability object
RSF_suit <- suitability(
  CTMM = RSF_mean,
  R = COVs,
  grid = ISLAND,
  level = 0.95
)

# save output
writeRaster(RSF_suit, file = "./RESULTS/RSFs/ctmm_RSF_suitability_new.tif", DF = "CDF")




