library(sf)
library(tidyterra)
library(patchwork)
library(terra)
library(raster)
library(ctmm)
library(ggplot2)

# switch RSF back to Spatraster
RSF_suit <- rast("./RESULTS/RSFs/ctmm_RSF_suitability_new.tif")
predict_rast <- rast("./RESULTS/Occupancy/predict_raster.tif")
forest_age <- rast("./DATA/Rasters/NEW/ForestAge.tif")

# create outline of island
TWI <- rast("./DATA/Rasters/TWI.tif")
TWI <- project(TWI, "EPSG:4326")
TWI <- ifel(TWI >= 2.7 & TWI <= 31, 1, TWI) # 94 = young forest
RSF_LAND <- mask(RSF_suit[[2]], TWI)
forest_age <- mask(forest_age, TWI)
#plot(TEST)

# scale rasters by their maximum value
RSF_LAND_scale <- RSF_LAND / 867097
OM_pred_scale <- predict_rast / 0.8927804

# determine the difference
DIFF <- RSF_LAND_scale - OM_pred_scale

# plot 
COMP_plot <- ggplot() +
  geom_spatraster(data = DIFF) + 
  scale_fill_gradient2(
    low = "#10969A",   
    mid = "#D2D2D2",     
    high = "#D0731A",   
    midpoint = 0, 
    limits = c(-1,1),
    na.value = "transparent",
    name = "difference in models"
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
        legend.title = element_text(size=12, family = "sans", face = "bold", hjust = 0.5),
        legend.text = element_text(size=10, family = "sans", face = "bold"),
        legend.background = element_rect(fill = "transparent"),
        plot.title = element_text(hjust = 0, size = 12, family = "sans", face = "bold"),
        axis.title.y = element_blank(),
        axis.title.x = element_blank(),
        axis.text.y = element_blank(),
        axis.text.x  = element_blank(),
        axis.ticks = element_blank(),
        strip.background=element_blank(),
        plot.margin = unit(c(0.2,0.2,0.2,0.2), "cm")) +
  labs(title = "(a)") 
#plot(COMP_plot)


# plot forest age across island
forest_plot <- ggplot() +
  geom_spatraster(data = forest_age) + 
  scale_fill_gradient(
    low = "#F3FFEF",#FFFDD1
    high= "#184808",
    na.value = "transparent",
    name = "forest age"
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
        legend.title = element_text(size=12, family = "sans", face = "bold", hjust = 0.5),
        legend.text = element_text(size=10, family = "sans", face = "bold"),
        legend.background = element_rect(fill = "transparent"),
        plot.title = element_text(hjust = 0, size = 12, family = "sans", face = "bold"),
        axis.title.y = element_blank(),
        axis.title.x = element_blank(),
        axis.text.y = element_blank(),
        axis.text.x  = element_blank(),
        axis.ticks = element_blank(),
        strip.background=element_blank(),
        plot.margin = unit(c(0.2,0.2,0.2,0.2), "cm")) +
  labs(title = "(b)") 

# assemble plots
ggarrange(COMP_plot, forest_plot,
          common.legend = FALSE,
          nrow = 1, ncol = 2)

# save output
ggsave("./FIGURES/Figure_S3.png", width = 8.5, height = 5.5, units = "in", 
       dpi = 300, bg = "transparent")
