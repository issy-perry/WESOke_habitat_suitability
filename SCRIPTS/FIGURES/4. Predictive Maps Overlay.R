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

# create boundary of island
TWI <- rast("./DATA/Rasters/TWI.tif")
TWI <- project(TWI, "EPSG:4326")
TWI <- ifel(TWI >= 2.7 & TWI <= 31, 1, TWI) # 94 = young forest
RSF_LAND <- mask(RSF_suit[[2]], TWI)
#plot(TEST)

# scale predictive rasters by their max values
RSF_LAND_scale <- RSF_LAND / 867097
OM_pred_scale <- predict_rast / 0.8927804

# load data
load("./RESULTS/AKDEs/Other/AKDEs_all.rda")
load("./DATA/Tel_data_all.rda")

# separate vargas from others
DATA_1 <- DATA[c("33333","44444")] # vargas
DATA_2 <- DATA[c("35559", "40910", "40911", "42512","42568","35560", "35560",
                 "35567","35568", "42514","42518","40912")] # grids 1 and 2

# UDs
AKDEs_1 <- AKDEs[c("33333","44444")] # vargas
AKDEs_2 <- AKDEs[c("35559", "40910", "40911", "42512","42568","35560", "35560",
                   "35567","35568", "42514","42518","40912")] # grids 1 and 2

# extract information about HRs into a dataframe for plotting in ggplot 
UD_1_df <- data.frame()
for(i in 1:length(AKDEs_1)){
  # extract individual
  UD <- AKDEs_1[[i]] 
  
  # convert UD to sf object
  UD_sf <- as.sf(UD, level.UD = 0.95, level = 0.95)
  
  # reassign crs
  UD_sf <- st_transform(UD_sf, 4236)
  
  # add ID back in
  UD_sf$ID <- names(AKDEs_1[i])
  
  # bind to dataframe
  UD_1_df <- rbind(UD_1_df, UD_sf)
} # end of loop

UD_2_df <- data.frame()
for(i in 1:length(AKDEs_2)){
  # extract individual
  UD <- AKDEs_2[[i]] 
  
  # convert UD to sf object
  UD_sf <- as.sf(UD, level.UD = 0.95, level = 0.95)
  
  # reassign crs
  UD_sf <- st_transform(UD_sf, 4236)
  
  # add ID back in
  UD_sf$ID <- names(AKDEs_2[i])
  
  # bind to dataframe
  UD_2_df <- rbind(UD_2_df, UD_sf)
} # end of loop



# get extents of data and crop rasters to them
DATA_1 <- do.call(rbind.data.frame, DATA_1)
DATA_1_sf <- st_as_sf(DATA_1, coords = c("longitude", "latitude"), 
                      crs = crs(OM_pred_scale))
DATA_ext <- ext(DATA_1_sf)
POLY <- as.polygons(DATA_ext, crs = "EPSG:4326") 
# create a 4000 m buffer around the polygon (buffer ensures all points and UD boundaries are within the raster's boundary)
POLY_buff <- buffer(POLY, width = 1900)
# create new extent that includes buffer
DATA_ext <- ext(POLY_buff)
COVER <- crop(OM_pred_scale,
              DATA_ext,
              snap = "out")
#COVER <- as.factor(LAND_crop)

# plot vargas telemetry data with occupancy predictions
telvargas_plot <- ggplot() +
  geom_spatraster(data = COVER) + 
  scale_fill_gradient(
    low = "#DAECEC",#FFFDD1 
    high= "#033637",
    na.value = "transparent",
    name = "habitat prediction"
  ) +
  geom_sf(data = UD_1_df, alpha = 0.25,  fill = "#FFBD17", col = "#54370C") +
  theme_bw() +
  coord_sf(crs = st_crs(4326)) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),
        panel.background = element_rect(fill = "transparent"),
        plot.background = element_rect(fill = "transparent", color = NA),
        legend.position = "bottom",
        #legend.position.inside = c(0.28,0.12),
        legend.title = element_text(size=11, family = "sans", face = "bold", hjust = 0.5),
        legend.text = element_text(size=11, family = "sans", face = "bold", margin = margin(t = 11)),
        legend.background = element_rect(fill = "transparent"),
        plot.title = element_text(hjust = 0, size = 12, family = "sans", face = "bold"),
        axis.title.y = element_blank(),
        axis.title.x = element_blank(),
        axis.text.y = element_blank(),
        axis.text.x  = element_blank(),
        axis.ticks = element_blank(),
        strip.background=element_blank(),
        #legend.key.size = unit(1.2, "cm"),
        #legend.spacing.x = unit(0.5, "cm"),
        #legend.spacing.y = unit(0.3, "cm"),
        #legend.text = element_text(size = 20),
        plot.margin = unit(c(0.2,0.2,0.2,0.2), "cm")) +
  labs(title = "(a)") +
  ggspatial::annotation_scale(
    location = "tr",
    pad_y = unit(-0.0095, "cm"),
    bar_cols = c("white", "#404040"),
    text_family = "sans") +
  ggspatial::annotation_north_arrow(
    location = "br", which_north = "true",
    pad_x = unit(0.8, "cm"), pad_y = unit(0.8, "cm"),
    height = unit(0.4, "cm"), width = unit(0.4, "cm"),
    style = north_arrow_orienteering(
      text_face = "bold",
      text_size = 10,
      text_col = "black",
      fill = c("white", "#404040"))) 



# get extents of data and crop rasters to them
DATA_2 <- do.call(rbind.data.frame, DATA_2)
DATA_2_sf <- st_as_sf(DATA_2, coords = c("longitude", "latitude"), 
                      crs = crs(OM_pred_scale))
DATA_ext <- ext(DATA_2_sf)
POLY <- as.polygons(DATA_ext, crs = "EPSG:4326") 
# create a 4000 m buffer around the polygon (buffer ensures all points and UD boundaries are within the raster's boundary)
POLY_buff <- buffer(POLY, width = 900)
# create new extent that includes buffer
DATA_ext <- ext(POLY_buff)
COVER <- crop(OM_pred_scale,
              DATA_ext,
              snap = "out")
#COVER <- as.factor(LAND_crop)

# plot other tel data and occupancy predictions
tel2_plot <- ggplot() +
  geom_spatraster(data = COVER) + 
  scale_fill_gradient(
    low = "#DAECEC",#FFFDD1 
    high= "#033637",
    na.value = "transparent",
    name = "habitat prediction"
  ) +
  geom_sf(data = UD_2_df, alpha = 0.25,  fill = "#FFBD17", col = "#54370C") +
  theme_bw() +
  coord_sf(crs = st_crs(4326)) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),
        panel.background = element_rect(fill = "transparent"),
        plot.background = element_rect(fill = "transparent", color = NA),
        legend.position = "bottom",
        #legend.position.inside = c(0.28,0.12),
        legend.title = element_text(size=11, family = "sans", face = "bold", hjust = 0.5),
        legend.text = element_text(size=11, family = "sans", face = "bold", margin = margin(t = 11)),
        legend.background = element_rect(fill = "transparent"),
        plot.title = element_text(hjust = 0, size = 12, family = "sans", face = "bold"),
        axis.title.y = element_blank(),
        axis.title.x = element_blank(),
        axis.text.y = element_blank(),
        axis.text.x  = element_blank(),
        axis.ticks = element_blank(),
        strip.background=element_blank(),
        #legend.key.size = unit(1.2, "cm"),
        #legend.spacing.x = unit(0.5, "cm"),
        #legend.spacing.y = unit(0.3, "cm"),
        #legend.text = element_text(size = 20),
        plot.margin = unit(c(0.2,0.2,0.2,0.2), "cm")) +
  labs(title = "(b)")  +
  ggspatial::annotation_scale(
    location = "tr",
    pad_y = unit(-0.0095, "cm"),
    bar_cols = c("white", "#404040"),
    text_family = "sans") +
  ggspatial::annotation_north_arrow(
    location = "br", which_north = "true",
    pad_x = unit(0.8, "cm"), pad_y = unit(0.8, "cm"),
    height = unit(0.4, "cm"), width = unit(0.4, "cm"),
    style = north_arrow_orienteering(
      text_face = "bold",
      text_size = 10,
      text_col = "black",
      fill = c("white", "#404040"))) 


# load coords for grids
grid1 <- read.csv("./DATA/Raw_data/grid1_verified_detections_combined.csv")
grid2 <- read.csv("./DATA/Raw_data/grid2_verified_detections_combined.csv")
gridvargas <- read.csv("./DATA/Raw_data/aru_detections_vargas.csv")
gridvargas <- gridvargas[!is.na(gridvargas$MANUAL.ID),]

# rename columns and remove unnecessary ones so that they're consistent across dataframes
gridvargas <- gridvargas %>%
  rename(latitude = Latitude,
         longitude = Longitude,
         detection_time = DETECT_DATETIME,
         detected = MANUAL.ID,
         aru_site_id = SITE_ID)
grid1[c("IN_FILE","OFFSET")] <- NULL
grid2[c("IN_FILE","OFFSET")] <- NULL
gridvargas[c("X","IN.FILE","OFFSET","PART", "MANUAL.ID")] <- NULL

# pull distinct coordinates for ARUs
coords_1 <- grid1 %>%
  distinct(latitude, longitude, .keep_all = TRUE)
coords_2 <- grid2 %>%
  distinct(latitude, longitude, .keep_all = TRUE)
coords_vargas <- gridvargas %>%
  distinct(latitude, longitude, .keep_all = TRUE)

# convert to sf
DATA_1_sf <- st_as_sf(coords_vargas, coords = c("longitude", "latitude"), 
                      crs = crs(RSF_LAND))
DATA_2_sf <- st_as_sf(coords_1, coords = c("longitude", "latitude"), 
                      crs = crs(RSF_LAND))
DATA_3_sf <- st_as_sf(coords_2, coords = c("longitude", "latitude"), 
                      crs = crs(RSF_LAND))


# get extents of data and crop rasters to them
DATA_ext <- ext(DATA_1_sf)
POLY <- as.polygons(DATA_ext, crs = "EPSG:4326") 
# create a 4000 m buffer around the polygon (buffer ensures all points and UD boundaries are within the raster's boundary)
POLY_buff <- buffer(POLY, width = 900)
# create new extent that includes buffer
DATA_ext <- ext(POLY_buff)
COVER <- crop(RSF_LAND_scale,
              DATA_ext,
              snap = "out")
#COVER <- as.factor(LAND_crop)



# plot grids with suitability predictions
gridvargas_plot <- ggplot() +
  geom_spatraster(data = COVER, maxcell = 5e+07,
                  alpha = 1) + 
  scale_fill_gradient(
    low = "#FFFAF1",#FFFDD1
    high= "#BD7208",
    na.value = "transparent",
    name = "habitat suitability"
  ) +
  geom_sf(data = DATA_1_sf, size = 2.25, shape = 21, 
          fill = "#CEF9FF", col = "#16565F", stroke = 1.5) +
  theme_bw() +
  coord_sf(crs = st_crs(4326)) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),
        panel.background = element_rect(fill = "transparent"),
        plot.background = element_rect(fill = "transparent", color = NA),
        legend.position = "none",
        #legend.position.inside = c(0.28,0.12),
        legend.title = element_text(size=11, family = "sans", face = "bold", hjust = 0.5),
        legend.text = element_text(size=11, angle = 45, family = "sans", face = "bold", margin = margin(t = 11)),
        legend.background = element_rect(fill = "transparent"),
        plot.title = element_text(hjust = 0, size = 12, family = "sans", face = "bold"),
        axis.title.y = element_blank(),
        axis.title.x = element_blank(),
        axis.text.y = element_blank(),
        axis.text.x  = element_blank(),
        axis.ticks = element_blank(),
        strip.background=element_blank(),
        plot.margin = unit(c(0.2,0.2,0.2,0.2), "cm")) +
  labs(title = "(c)") +
  ggspatial::annotation_scale(
    location = "tr",
    pad_y = unit(-0.0095, "cm"),
    bar_cols = c("white", "#404040"),
    text_family = "sans") +
  ggspatial::annotation_north_arrow(
    location = "br", which_north = "true",
    pad_x = unit(0.8, "cm"), pad_y = unit(0.8, "cm"),
    height = unit(0.4, "cm"), width = unit(0.4, "cm"),
    style = north_arrow_orienteering(
      text_face = "bold",
      text_size = 10,
      text_col = "black",
      fill = c("white", "#404040"))) 



# get extents of data and crop rasters to them
#DATA_sf <- st_as_sf(coords_1, coords = c("longitude", "latitude"), 
#                    crs = crs(RSF_LAND))
DATA_ext <- ext(DATA_2_sf)
POLY <- as.polygons(DATA_ext, crs = "EPSG:4326") 
# create a 4000 m buffer around the polygon (buffer ensures all points and UD boundaries are within the raster's boundary)
POLY_buff <- buffer(POLY, width = 900)
# create new extent that includes buffer
DATA_ext <- ext(POLY_buff)
COVER <- crop(RSF_LAND_scale,
              DATA_ext,
              snap = "out")
#COVER <- as.factor(LAND_crop)



# plot grids with suitability predictions
grid1_plot <- ggplot() +
  geom_spatraster(data = COVER, maxcell = 5e+07,
                  alpha = 1) +
  scale_fill_gradient(
    low = "#FFFAF1",#FFFDD1
    high= "#BD7208",
    na.value = "transparent",
    name = "habitat suitability"
  ) +
  geom_sf(data = DATA_2_sf, size = 2.25, shape = 21, 
          fill = "#CEF9FF", col = "#16565F", stroke = 1.5) +
  theme_bw() +
  coord_sf(crs = st_crs(4326)) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),
        panel.background = element_rect(fill = "transparent"),
        plot.background = element_rect(fill = "transparent", color = NA),
        legend.position = "none",
        #legend.position.inside = c(0.28,0.12),
        legend.title = element_text(size=11, family = "sans", face = "bold", hjust = 0.5),
        legend.text = element_text(size=11, angle = 45, family = "sans", face = "bold", margin = margin(t = 11)),
        legend.background = element_rect(fill = "transparent"),
        plot.title = element_text(hjust = 0, size = 12, family = "sans", face = "bold"),
        axis.title.y = element_blank(),
        axis.title.x = element_blank(),
        axis.text.y = element_blank(),
        axis.text.x  = element_blank(),
        axis.ticks = element_blank(),
        strip.background=element_blank(),
        plot.margin = unit(c(0.2,0.2,0.2,0.2), "cm")) +
  labs(title = "(d)") +
  ggspatial::annotation_scale(
    location = "tr",
    pad_y = unit(-0.0095, "cm"),
    bar_cols = c("white", "#404040"),
    text_family = "sans") +
  ggspatial::annotation_north_arrow(
    location = "br", which_north = "true",
    pad_x = unit(0.8, "cm"), pad_y = unit(0.8, "cm"),
    height = unit(0.4, "cm"), width = unit(0.4, "cm"),
    style = north_arrow_orienteering(
      text_face = "bold",
      text_size = 10,
      text_col = "black",
      fill = c("white", "#404040"))) 




# get extents of data and crop rasters to them
#DATA_sf <- st_as_sf(coords_1, coords = c("longitude", "latitude"), 
#                    crs = crs(RSF_LAND))
DATA_ext <- ext(DATA_3_sf)
POLY <- as.polygons(DATA_ext, crs = "EPSG:4326") 
# create a 4000 m buffer around the polygon (buffer ensures all points and UD boundaries are within the raster's boundary)
POLY_buff <- buffer(POLY, width = 900)
# create new extent that includes buffer
DATA_ext <- ext(POLY_buff)
COVER <- crop(RSF_LAND_scale,
              DATA_ext,
              snap = "out")
#COVER <- as.factor(LAND_crop)


# plot grids with suitability predictions
grid2_plot <- ggplot() +
  geom_spatraster(data = COVER, maxcell = 5e+07,
                  alpha = 1) + 
  scale_fill_gradient(
    low = "#FFFAF1",#FFFDD1
    high= "#BD7208",
    na.value = "transparent",
    name = "habitat suitability"
  ) +
  geom_sf(data = DATA_3_sf, size = 2.25, shape = 21, 
          fill = "#CEF9FF", col = "#16565F", stroke = 1.5) +
  theme_bw() +
  coord_sf(crs = st_crs(4326)) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),
        panel.background = element_rect(fill = "transparent"),
        plot.background = element_rect(fill = "transparent", color = NA),
        legend.position = "none",
        #legend.position.inside = c(0.28,0.12),
        legend.title = element_text(size=11, family = "sans", face = "bold", hjust = 0.5),
        legend.text = element_text(size=11, angle = 45, family = "sans", face = "bold", margin = margin(t = 11)),
        legend.background = element_rect(fill = "transparent"),
        plot.title = element_text(hjust = 0, size = 12, family = "sans", face = "bold"),
        axis.title.y = element_blank(),
        axis.title.x = element_blank(),
        axis.text.y = element_blank(),
        axis.text.x  = element_blank(),
        axis.ticks = element_blank(),
        strip.background=element_blank(),
        plot.margin = unit(c(0.2,0.2,0.2,0.2), "cm")) +
  labs(title = "(e)") +
  ggspatial::annotation_scale(
    location = "tr",
    pad_y = unit(-0.0095, "cm"),
    bar_cols = c("white", "#404040"),
    text_family = "sans") +
  ggspatial::annotation_north_arrow(
    location = "br", which_north = "true",
    pad_x = unit(0.8, "cm"), pad_y = unit(0.8, "cm"),
    height = unit(0.4, "cm"), width = unit(0.4, "cm"),
    style = north_arrow_orienteering(
      text_face = "bold",
      text_size = 10,
      text_col = "black",
      fill = c("white", "#404040"))) 



# create patchwork layout
layout_design <- "
  AB
"

# assembel tel plots together
tel_overlay <- telvargas_plot + tel2_plot + plot_layout(design = layout_design, guides = "collect") &   
  theme(plot.background = element_rect(fill = "transparent", color = NA), 
        panel.background = element_rect(fill = "transparent", color = NA),
        plot.title.position = "plot",
        legend.position = "bottom"
  )



# create patchwork layout
layout_design <- "
  ABC
"
# assemble grid plots
ARU_overlay <- gridvargas_plot + grid1_plot + grid2_plot + plot_layout(design = layout_design, guides = "collect") &   
  theme(plot.background = element_rect(fill = "transparent", color = NA), 
        panel.background = element_rect(fill = "transparent", color = NA),
        plot.title.position = "plot",
        legend.position = "bottom"
  )

#ggarrange(ARU_overlay, TEL_overlay,
#          ncol = 1, nrow = 2,
#          common.legend = FALSE)

# assemble total plot
ggarrange(tel_overlay, ARU_overlay,
          ncol = 1, nrow = 2)

# save output
ggsave("./FIGURES/Figure_4.png", width = 8.5, height = 6.5, units = "in", 
       dpi = 300, bg = "transparent")
