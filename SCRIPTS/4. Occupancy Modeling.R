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



# get raster of island
#TWI <- rast("./DATA/Rasters/TWI.tif")
#TWI <- project(TWI, "EPSG:4326")
#TWI <- ifel(TWI >= 2.7 & TWI <= 31, 1, TWI) # 94 = young forest
#LAND <- road + water + cut_block
#LAND <- max(forest_age, water, na.rm = TRUE)
#LAND <- LAND + road + water + cut_block
# create a stack
# load rasters
dist_road <- rast("./DATA/Rasters/NEW/DistanceToRoad.tif")
dist_water <- rast("./DATA/Rasters/NEW/DistanceToWaterFeature.tif")
forest_age <- rast("./DATA/Rasters/NEW/ForestAge.tif")
cut_block <- rast("./DATA/Rasters/NEW/RecentCutblock.tif")
rugosity <- rast("./DATA/Rasters/NEW/TerrainRugosity.tif")
canopy_height <- rast("./DATA/Rasters/NEW/MeanCanopyHeight.tif")
load("./RESULTS/Occupancy/Occupancy_model.rda")
TWI <- rast("./DATA/Rasters/TWI.tif")
water <- rast("./DATA/Rasters/NEW/DistanceToWaterFeature.tif")
TWI <- project(TWI, "EPSG:4326")
water <- project(water, "EPSG:4326")
TWI <- ifel(TWI >= 2.7 & TWI <= 31, 94, TWI) # 94 = young forest
water <- ifel(water == 0,1,NA)
ISLAND <- merge(TWI, water)
ISLAND[ISLAND == 1] <- NA
#LAND <- road + water + cut_block
#LAND <- max(forest_age, water, na.rm = TRUE)
#LAND <- LAND + road + water + cut_block

COVS <- c(canopy_height, forest_age, rugosity, dist_water, dist_road, cut_block)

TEST <- mask(COVS,ISLAND)

TEST <- aggregate(TEST, fact = 12, fun = "mean", na.rm = TRUE)

# pull coords of island
predict_df <- as.data.frame(TEST, xy = TRUE, na.rm = TRUE)
# rename columns
colnames(predict_df) <- c("x", "y","canopy_height", "forest_age", "rugosity", "dist_water", "dist_road", "cut_block")

predict_coords <- st_as_sf(predict_df, coords = c("x", "y"), crs = 4326)
predict_coords <- st_transform(predict_coords, crs = 32611)
predict_coords <- cbind(predict_coords, st_coordinates(predict_coords))
predict_df$easting <- predict_coords$X
predict_df$northing <- predict_coords$Y

predict_df$x <- NULL
predict_df$y <- NULL

# convert to km
predict_df$easting <- predict_df$easting / 1000
predict_df$northing <- predict_df$northing / 1000

coords <- as.matrix(predict_df[, c("easting", "northing")])

# setting intercept column to 0 rather than 1 so that it doesn't include an intercept value
X.0 <- cbind(intercept = 0, # normally 1
             canopy_height = predict_df$canopy_height,
             forest_age = predict_df$forest_age,
             rugosity = predict_df$rugosity,
             dist_water = predict_df$dist_water,
             dist_road = predict_df$dist_road,
             cut_block = predict_df$cut_block)
#load("./RESULTS/Occupancy/Occupancy_model.rda")


X.0 <- as.matrix(X.0)


out_predict <- predict(object = out, 
                       X.0 = X.0,
                       coords.0 = coords,
                       n.omp.threads = 5,
                       type = "occupancy",
                       verbose = TRUE)

#save(out_predict, file = "./RESULTS/Occupancy/Occupancy_model_predictions.rda")


# convert to a spatraster
out_predict_df <- data.frame(x = predict_df$easting,
                             y = predict_df$northing,
                             mean.psi = apply(out_predict$psi.0.samples, 2, mean),
                             sd.psi = apply(out_predict$psi.0.samples, 2, sd))




spatial_pnts <- vect(out_predict_df, geom = c("x", "y"), crs = "EPSG:32611")
ext(spatial_pnts)
spatial_pnts <- project(spatial_pnts, crs(ISLAND))
ext(spatial_pnts)
predict_rast <- rasterize(spatial_pnts, ISLAND, field = "mean.psi")
minmax(predict_rast)

#predict_rast <- rast(out_predict_df, type = "xyz", digits = 4)

predict_rast <- project(predict_rast, "EPSG:4326")
w <- matrix(1, nrow = 12, ncol = 12) # idk check
TEST <- focal(predict_rast, w = w, fun = "max", na.rm = TRUE)

# save outputs
writeRaster(TEST, "./RESULTS/Occupancy/predict_raster.tif", overwrite = TRUE)






# switch RSF back to Spatraster
RSF_suit <- brick("./RESULTS/RSFs/ctmm_RSF_suitability.tif")
RSF_suit <- rast("./RESULTS/RSFs/ctmm_RSF_suitability.tif")

# pull extent of UDs for plotting

TWI <- rast("./DATA/Rasters/TWI.tif")
TWI <- project(TWI, "EPSG:4326")
TWI <- ifel(TWI >= 2.7 & TWI <= 31, 94, TWI) # 94 = young forest
#LAND <- road + water + cut_block
#LAND <- max(forest_age, water, na.rm = TRUE)
#LAND <- LAND + road + water + cut_block

RSF_LAND <- mask(RSF_suit[[2]], TWI)
#plot(TEST)

predict_rast <- rast("./RESULTS/Occupancy/predict_raster.tif")

# scale rasters by dividing the values by the raster's maximum value
max(RSF_LAND)
max(predict_rast)

RSF_LAND_scale <- RSF_LAND / 59

OM_pred_scale <- OM_pred / 59

DIFF <- RSF_LAND_scale - OM_pred_scale




RSF_pred<- ggplot() +
  geom_spatraster(data = DIFF) + 
  scale_fill_gradient(
    low = "#D2D2D2",#FFFDD1
    high= "#1937E6",
    na.value = "transparent"
  ) +
  theme_bw() +
  coord_sf(crs = st_crs(4326)) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),
        panel.background = element_rect(fill = "transparent"),
        plot.background = element_rect(fill = "transparent", color = NA),
        legend.position = "bottom",
        #legend.position.inside = c(0.28,0.12),
        legend.title = element_text(size=20, family = "sans", face = "bold", hjust = 0.5),
        legend.text = element_text(size=20, family = "sans", face = "bold"),
        legend.background = element_rect(fill = "transparent"),
        plot.title = element_text(hjust = 0, size = 24, family = "sans", face = "bold"),
        axis.title.y = element_blank(),
        axis.title.x = element_blank(),
        axis.text.y = element_blank(),
        axis.text.x  = element_blank(),
        axis.ticks = element_blank(),
        strip.background=element_blank(),
        plot.margin = unit(c(0.2,0.2,0.2,0.2), "cm")) +
  labs(title = "(a)") 

plot(RSF_pred)
ggsave("./FIGURES/Figure_3_tel.png", width = 16, height = 16, units = "in", 
       dpi = 300, bg = "transparent")















# , -0.65, -0.75

beta <- c(0.5, -0.65, -0.75) # intercept, canopy height and forest age = positive, rugosity = negative but slight
alpha <- c(0.5, 0.1, 0.1) # intercept, day, tod
phi_min <- 3 / min(dist(OCCU_list$coords)) # minimum distance between two mics
phi_max <- 3 / max(dist(OCCU_list$coords)) # maximumdistance between two mics
sigma.sq <- 2

oven.inits <- list(alpha = alpha, 
                   beta = beta, 
                   phi = phi_min,
                   sigma.sq = sigma.sq,
                   w = rep(0, nrow(OCCU_list$coords)),
                   z = apply(OCCU_list$y, 1, max, na.rm = TRUE))

oven.priors <- list(alpha.normal = list(mean = alpha, var = c(1,0.5,0.5)), 
                    beta.normal = list(mean = beta, var = c(1,0.5,0.5)), #,0.5,0.5
                    phi.unif = c(phi_max, phi_min)
)




out <- spPGOcc(occ.formula = ~ dist_water + dist_road,
               det.formula = ~ scale(day)+ scale(tod),
               data = OCCU_list,
               inits = oven.inits,
               priors = oven.priors,
               n.batch = 150, 
               batch.length = 75, 
               n.burn = 5000, # < batch length * batch
               n.chains = 5,
               cov.model = 'exponential', 
               NNGP = TRUE,
               verbose = TRUE
) # increasing threads using n.omp.threads for spatial models can greatly reduce run times

# print results
summary(out)








out <- spPGOcc(occ.formula = ~ dist_water + dist_road,
               det.formula = ~ scale(day)+ scale(tod),
               data = OCCU_list,
               inits = oven.inits,
               priors = oven.priors,
               n.batch = 150, 
               batch.length = 75, 
               n.burn = 5000, # < batch length * batch
               n.chains = 5,
               cov.model = 'exponential', 
               NNGP = TRUE,
               verbose = TRUE
) # increasing threads using n.omp.threads for spatial models can greatly reduce run times

# print results
summary(out)








save(out, file = "./RESULTS/Occupancy/Occupancy_model_log_raster.rda")








# ESS around or below 100 combined with RHAt around or above 1.1 mean its to converging

out$ESS$lambda

out$rhat$lambda.lower.tri

# species-specific intercepts
plot(out$beta.samples[, 1:6], density = FALSE)
# save plot
plot(out, 'theta', density = FALSE)




save(OUT, file = "./RESULTS/Occupancy/Occupancy_model.rda")






















# before
# ensure data is numeric

# set priors based on the vingette
oven.inits <- list(alpha = 0, 
                   beta = 0, 
                   z = apply(OCCU_list$y, 1, max, na.rm = TRUE))
oven.priors <- list(alpha.normal = list(mean = 0, var = 2.72), 
                    beta.normal = list(mean = 0, var = 2.72))




# convert to a list rather than dataframe
# ensure parts of a list are matrices
OCCU_list <- list(y = as.matrix(data.frame(one = TOTAL$detected)),
                  occ.covs = as.matrix(data.frame(rugosity = TOTAL$rugosity,
                                                  canopy_height = TOTAL$canopy_height,
                                                  forest_age = TOTAL$forest_age,
                                                  dist_road = TOTAL$dist_road,
                                                  dist_water = TOTAL$dist_water)),
                  det.covs = list(day = as.matrix(TOTAL$day),
                                  tod = as.matrix(TOTAL$tod)),
                  coords = as.matrix(data.frame(easting = TOTAL$easting,
                                                northing = TOTAL$northing))
)


#OCCU_list <- list(y = data.frame(one = TOTAL$detected),
#                  occ.covs = data.frame(rugosity = TOTAL$rugosity,
#                                                  canopy_height = TOTAL$canopy_height,
#                                                  forest_age = TOTAL$forest_age,
#                                                  dist_road = TOTAL$dist_road,
#                                                  dist_water = TOTAL$dist_water),
#                  det.covs = list(day = data.frame(TOTAL$day),
#                                  tod = data.frame(TOTAL$tod)),
#                  coords = data.frame(easting = TOTAL$easting,
#                                                northing = TOTAL$northing)
#)



# using spPGOcc() to account for spatial autocorrelation
TEST <- PGOcc(occ.formula = ~ scale(canopy_height) + I(scale(canopy_height)^2) + scale(forest_age) + scale(rugosity) + scale(dist_road) + scale(dist_water),
              det.formula = ~ scale(day) + I(scale(day)^2) + scale(tod) + I(scale(tod)^2),
              data = OCCU_list,
              inits = oven.inits,
              priors = oven.priors, # previously set priors
              n.omp.threads = 1,
              verbose = TRUE,
              n.report = 1000, # report progress on 1000th MCMC iteration
              n.samples = 5000,
              n.burn = 3000, # only a small amount of burning is needed for single-species models
              n.thin = 2, # again only a small amount is needed
              n.chains = 3
              #n.batch = 10,
              #batch_length = 25,
              #cov.model = "exponential",
              #NNGP = TRUE,
              #verbose = TRUE
              
) # increasing threads using n.omp.threads for spatial models can greatly reduce run times

# print results
summary(TEST)
