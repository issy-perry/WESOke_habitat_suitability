library(raster)
library(terra)
library(tidyterra)
library(sf)
library(ggplot2)
library(tidyverse)
library(ggpubr)
library(patchwork)

# switch RSF back to Spatraster
RSF_suit <- rast("./RESULTS/RSFs/ctmm_RSF_suitability_new.tif")
predict_rast <- rast("./RESULTS/Occupancy/predict_raster.tif")

# create boundary of island for masking later
TWI <- rast("./DATA/Rasters/TWI.tif")
TWI <- project(TWI, "EPSG:4326")
TWI <- ifel(TWI >= 2.7 & TWI <= 31, 1, TWI) # 94 = young forest
RSF_LAND <- mask(RSF_suit[[2]], TWI)
#plot(TEST)

# scale prediction rasters by their max values
RSF_LAND_scale <- RSF_LAND / 867097
OM_pred_scale <- predict_rast / 0.8927804

# obtain predictive differences
DIFF <- RSF_LAND_scale - OM_pred_scale

# plot predicitve differences
COMP_plot <- ggplot() +
  geom_spatraster(data = DIFF) + 
  scale_fill_gradient2(
    low = "#10969A",   
    mid = "#D2D2D2",     
    high = "#D0731A",   
    midpoint = 0, 
    limits = c(-1,1), 
    na.value = "transparent",
    name = "difference"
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


# plot rsf suitability predictions
rsf_plot <- ggplot() +
  geom_spatraster(data = RSF_LAND_scale) + 
  scale_fill_gradient(
    low = "#F7EBD7",#FFFDD1
    high= "#AB680B",
    na.value = "transparent",
    name = "suitability"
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

# plot habitat occupancy predictions
occu_plot <- ggplot() +
  geom_spatraster(data = OM_pred_scale) + 
  scale_fill_gradient(
    low = "#DAECEC",#FFFDD1 
    high= "#033637",
    na.value = "transparent",
    name = "prediction"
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
  labs(title = "(c)") 

# load tel data
load("./DATA/Tel_data_all.rda")
DATA <- do.call(rbind.data.frame, DATA)
# pull coords
DATA$OM_pred <- terra::extract(OM_pred_scale, DATA[,c("longitude", "latitude")], ID = FALSE)[,1]

# manually creating bins because streamlining it is too much of a headache right now
DATA_bins <- data.frame("0.05" = (sum(DATA$OM_pred >= 0 & DATA$OM_pred <= 0.05, na.rm = TRUE)/nrow(DATA)) * 100,
                        "0.1" = (sum(DATA$OM_pred >= 0.05 & DATA$OM_pred <= 0.1, na.rm = TRUE)/nrow(DATA)) *100,
                        "0.15" = (sum(DATA$OM_pred >= 0.1 & DATA$OM_pred <= 0.15, na.rm = TRUE)/nrow(DATA))*100,
                        "0.2" = (sum(DATA$OM_pred >= 0.15 & DATA$OM_pred <= 0.2, na.rm = TRUE)/nrow(DATA)) * 100, 
                        "0.25" = (sum(DATA$OM_pred >= 0.2 & DATA$OM_pred <= 0.25, na.rm = TRUE)/nrow(DATA)) * 100,
                        "0.3" = (sum(DATA$OM_pred >= 0.25 & DATA$OM_pred <= 0.3, na.rm = TRUE)/nrow(DATA)) * 100,
                        "0.35" = (sum(DATA$OM_pred >= 0.3 & DATA$OM_pred <= 0.35, na.rm = TRUE)/nrow(DATA)) * 100,
                        "0.4" = (sum(DATA$OM_pred >= 0.35 & DATA$OM_pred <= 0.4, na.rm = TRUE)/nrow(DATA)) * 100,
                        "0.45" =(sum(DATA$OM_pred >= 0.4 & DATA$OM_pred <= 0.45, na.rm = TRUE)/nrow(DATA)) * 100,
                        "0.5" = (sum(DATA$OM_pred >= 0.45 & DATA$OM_pred <= 0.5, na.rm = TRUE)/nrow(DATA)) * 100,
                        "0.55" = (sum(DATA$OM_pred >= 0.5 & DATA$OM_pred <= 0.55, na.rm = TRUE)/nrow(DATA)) * 100,
                        "0.6" = (sum(DATA$OM_pred >= 0.55 & DATA$OM_pred <= 0.6, na.rm = TRUE)/nrow(DATA)) * 100,
                        "0.65" = (sum(DATA$OM_pred >= 0.6 & DATA$OM_pred <= 0.65, na.rm = TRUE)/nrow(DATA)) * 100,
                        "0.7" = (sum(DATA$OM_pred >= 0.65 & DATA$OM_pred <= 0.7, na.rm = TRUE)/nrow(DATA)) * 100,
                        "0.75" = (sum(DATA$OM_pred >= 0.7 & DATA$OM_pred <= 0.75, na.rm = TRUE)/nrow(DATA)) * 100,
                        "0.8" = (sum(DATA$OM_pred >= 0.75 & DATA$OM_pred <= 0.8, na.rm = TRUE)/nrow(DATA)) * 100,
                        "0.85" = (sum(DATA$OM_pred >= 0.8 & DATA$OM_pred <= 0.85, na.rm = TRUE)/nrow(DATA)) * 100,
                        "0.9" = (sum(DATA$OM_pred >= 0.85 & DATA$OM_pred <= 0.9, na.rm = TRUE)/nrow(DATA)) * 100,
                        "0.95" = (sum(DATA$OM_pred >= 0.9 & DATA$OM_pred <= 0.95, na.rm = TRUE)/nrow(DATA)) * 100,
                        "1" = (sum(DATA$OM_pred >= 0.95 & DATA$OM_pred <= 1, na.rm = TRUE)/nrow(DATA)) * 100)


# column names have Xs lets remove
colnames(DATA_bins) <- c("0.05", "0.1", "0.15", "0.2", "0.25", "0.3", "0.35", "0.4", "0.45", "0.5", "0.55",
                         "0.6", "0.65", "0.7", "0.75", "0.8", "0.85", "0.9", "0.95", "1")

# pivot to be in the corre
DATA_bins <- pivot_longer(
  DATA_bins,
  cols = everything(),
  names_to = "bin",
  values_to = "percentage_tel_bin"
)

# plot bins
bins_plot <- ggplot() +
  geom_bar(data = DATA_bins, aes(x = bin, y = percentage_tel_bin), fill = "darkgray", stat = "identity") +
  labs(x = "", y = "Percentage", title = "") +
  theme_bw() +
  theme(plot.background = element_rect(fill = "transparent", color = NA),
        legend.position = "none",
        panel.grid = element_blank(),
        #axis.text.x  = element_blank(),
        axis.ticks = element_blank(),
        strip.background=element_blank(),
        plot.margin = unit(c(0.2,0.2,0.2,0.2), "cm"),
        axis.text.y = element_text(size = 10),
        axis.title.x = element_text(size = 12),
        axis.title.y = element_text(size = 12),
        axis.text.x  = element_text( size = 10, angle = 45, family = "sans", margin = margin(10)),
        plot.title = element_text(hjust = 0, size = 12, family = "sans", face = "bold"))+
  labs(title = "(d)", x = "Habitat Occupancy Predictions") 


# create layout
layout_design <- "
  AAABBCC
  AAABBCC
  AAADDDD
"

# assemble plots
COMP_plot + rsf_plot + occu_plot + bins_plot + plot_layout(design = layout_design, heights = c(1, 1.5)) &   
  theme(plot.background = element_rect(fill = "transparent", color = NA), 
        panel.background = element_rect(fill = "transparent", color = NA),
        plot.title.position = "plot"
  )

# save plot
ggsave("./FIGURES/Figure_3.png", width = 8.5, height = 7.5, units = "in", 
       dpi = 300, bg = "transparent")
