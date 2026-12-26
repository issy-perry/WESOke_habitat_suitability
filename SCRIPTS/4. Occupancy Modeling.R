# load packages
library(terra)
library(dplyr)
library(tidyr)
library(spOccupancy)
library(lubridate)
library(sf)

# call previous data setup script to run
source("./SCRIPTS/3. ARU Data Preparation.R")

# set prior priors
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

# save results
save(out, file = "./RESULTS/Occupancy/Occupancy_model.rda")

