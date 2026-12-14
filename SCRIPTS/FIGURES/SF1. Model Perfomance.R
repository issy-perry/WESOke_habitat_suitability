library(spOccupancy)

load("./RESULTS/Occupancy/Occupancy_model.rda")

# covariate-specifics
plot(out$beta.samples[, 1:6], density = FALSE)
# model convergence
plot(out, 'theta', density = FALSE)

