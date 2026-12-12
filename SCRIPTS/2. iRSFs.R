# load packages
library(raster)
library(ctmm)
library(stringr)
library(sf)
library(terra)
library(tictoc)

# load data
load("./RESULTS/AKDEs/Other/AKDEs_all.rda")
load("./DATA/Tel_data_all.rda")

# load rasters
dist_road <- rast("./DATA/Rasters/NEW/DistanceToRoad.tif")
dist_water <- rast("./DATA/Rasters/NEW/DistanceToWaterFeature.tif")
forest_age <- rast("./DATA/Rasters/NEW/ForestAge.tif")
cut_block <- rast("./DATA/Rasters/NEW/RecentCutblock.tif")
rugosity <- rast("./DATA/Rasters/NEW/TerrainRugosity.tif")
canopy_height <- rast("./DATA/Rasters/NEW/MeanCanopyHeight.tif")


# convert Spatrasters to rasters
dist_road <- raster(dist_road)
dist_water <- raster(dist_water)
forest_age <- raster(forest_age)
cut_block <- raster(cut_block)
rugosity <- raster(rugosity)
canopy_height <- raster(canopy_height)

# create list of raster
COVs <- list(dist_road = dist_road,
             dist_water = dist_water,
             forest_age = forest_age,
             cut_block = cut_block,
             rugosity = rugosity,
             canopy_height = canopy_height
             )



RSF <- list()
for(i in 1:length(DATA)){
  # print individual number
  tic(paste0("individual ", i))
  
  # extract individual
  IND <- DATA[[i]]
  
  # extract AKDE
  AKDE <- AKDEs[[i]]
  
  # fit RSFs
  RSF[[i]] <- rsf.fit(IND, UD = AKDE, R = COVs, 
                      max.mem = "15 Gb", error = 0.065, cores = 5) 
  
  toc()
} # close the loop

# transfer names to new RSF list
names(RSF) <- names(DATA)

# save output
save(RSF, file = "./RESULTS/RSFs/ctmm_RSF_new.rda")

# Warning messages:
#1: In cov.loglike(hess, grad) :
#  MLE is near a boundary or optimizer failed.
#2: In rsf.fit(IND, UD = AKDE, R = COVs, max.mem = "15 Gb", error = 0.065,  :
#                Calculation stopped before 26.8 Gb allocation.
#              3: In cov.loglike(hess, grad) :
#                MLE is near a boundary or optimizer failed.

# get population average
RSF_mean <- mean(RSF)

# save output
save(RSF_mean, file = "./RESULTS/RSFs/ctmm_mean_RSF_new.rda")
