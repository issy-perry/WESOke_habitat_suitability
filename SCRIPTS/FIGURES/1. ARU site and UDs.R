

# load packages
library(ctmm)
library(ggplot2)
library(raster)
library(terra)
library(tidyterra)
library(ggpubr)
library(sf)
library(patchwork)
library(ggspatial)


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


# pull extent of UDs for plotting
dist_road <- rast("./DATA/Rasters/NEW/DistanceToRoad.tif")
dist_water <- rast("./DATA/Rasters/NEW/DistanceToWaterFeature.tif")
cut_block <- rast("./DATA/Rasters/NEW/RecentCutblock.tif")
cut_block <- project(cut_block, "EPSG:4326", method = "near")
forest_age <- rast("./DATA/Rasters/ForestAge.tif")
forest_age <- project(forest_age, "EPSG:4326")
# transform rasters back to discrete
road <- ifel(dist_road <= 0, 1, 0) # maybe change later 
water <- ifel(dist_water <= 0, 1, 0) 

# add value for other where there are NAs 
# change values for merging later
road <- road * 91
water <- water * 92
cut_block <- cut_block * 93
forest_age <- ifel(forest_age >= 1 & forest_age <= 200, 94, forest_age) # 94 = young forest
forest_age <- ifel(forest_age >= 200 & forest_age <= 500, 95, forest_age) # 95 = mature forest
forest_age <- ifel(forest_age >= 500 & forest_age <= 917, 96, forest_age) # 95 = mature forest
forest_age <- ifel(water == 0 & is.na(forest_age), 97, forest_age)
# combine into one raster for plotting
#LAND <- road + water + cut_block
#LAND <- max(forest_age, water, na.rm = TRUE)
#LAND <- LAND + road + water + cut_block

# change 0s to NA
#forest_age[forest_age == 0] <- NA
water[is.na(water)] <- 92
road[road == 0] <- NA
water[water == 0] <- NA
cut_block[cut_block == 0] <- NA


LAND <- merge(forest_age, road, water, cut_block)
#plot(LAND) # fill in NAs with other category
#LAND[is.na(LAND)] <- 97 # for other category
#plot(LAND)

LAND <- as.factor(LAND)

# plot total island


# crop raster
DATA1 <- do.call(rbind.data.frame, DATA_1)
DATA1_sf <- st_as_sf(DATA1, coords = c("longitude", "latitude"), 
                     crs = crs(LAND))
DATA1_ext <- ext(DATA1_sf)

DATA2 <- do.call(rbind.data.frame, DATA_2)
DATA2_sf <- st_as_sf(DATA2, coords = c("longitude", "latitude"), 
                     crs = crs(LAND))
DATA2_ext <- ext(DATA2_sf)


DATA1_ext <- as.polygons(DATA1_ext, crs = crs(LAND))
DATA2_ext <- as.polygons(DATA2_ext, crs = crs(LAND))



# plot
ISLAND_plot <- ggplot() +
  #geom_spatraster(data = forest_age, maxcell = 5e+07,
  #                alpha = 0.95, aes(fill = PROJ_AGE_1 )) +
  #scale_fill_gradient(low = "#A9D4A4",
  #                    high = "#032916",
  #                    limits = c(1,917), # min and max of spatraster,
  #                    na.value = "transparent",
  #                    name = "forest age") +
  geom_spatraster(data = LAND, maxcell = 5e+07,
                  alpha = 0.8, aes(fill = PROJ_AGE_1)) +
  #geom_sf(data = UD_1_df, alpha = 0.15,  fill = "#F1BD3A", col = "#754F18") +
  scale_fill_manual(breaks = c(93,94,95,96,91,92,97),
                    labels = c("cut block", "immature forest","mature forest","old growth","road","water","other"),
                    values = c("#E4E2DA","#A9D4A4","#22651A","#032916","#636363","#84B2E0","#B9B9B9"),
                    name = "Land Class") +
  geom_sf(data = DATA1_ext, fill = NA, color = "#FF651C", linewidth = 1) + #F3E6A3
  geom_sf(data = DATA2_ext, fill = NA, color = "#FF651C", linewidth = 1) + #F3E6A3
  theme_bw() +
  #coord_sf(crs = st_crs(4326)) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),
        panel.background = element_rect(fill = "transparent"),
        plot.background = element_rect(fill = "transparent", color = NA),
        legend.position = "bottom",
        #legend.position.inside = c(0.28,0.12),
        legend.title = element_text(size=12, family = "sans", face = "bold", hjust = 0.5),
        legend.text = element_text(size=11, family = "sans", face = "bold"),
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

coords_1 <- grid1 %>%
  distinct(latitude, longitude, .keep_all = TRUE)

coords_2 <- grid2 %>%
  distinct(latitude, longitude, .keep_all = TRUE)

coords_vargas <- gridvargas %>%
  distinct(latitude, longitude, .keep_all = TRUE)


coords_grid_1_2 <- bind_rows(coords_1, coords_2)


# grid vargas
DATA_1_sf <- st_as_sf(coords_vargas, coords = c("longitude", "latitude"), 
                      crs = crs(LAND))
DATA_2_sf <- st_as_sf(coords_grid_1_2, coords = c("longitude", "latitude"), 
                      crs = crs(LAND))





# crop raster
#DATA <- do.call(rbind.data.frame, DATA_1)
DATA_sf <- st_as_sf(coords_vargas, coords = c("longitude", "latitude"), 
                    crs = crs(LAND))
DATA_ext <- ext(DATA_sf)

POLY <- as.polygons(DATA_ext, crs = "EPSG:4326") 
# create a 4000 m buffer around the polygon (buffer ensures all points and UD boundaries are within the raster's boundary)
POLY_buff <- buffer(POLY, width = 400)
# create new extent that includes buffer
POLY_ext <- ext(POLY_buff)
LAND_crop <- crop(LAND,
                  POLY_ext,
                  snap = "out")
COVER <- as.factor(LAND_crop)

# plot
vargas_plot <- ggplot() +
  #geom_spatraster(data = forest_age, maxcell = 5e+07,
  #                alpha = 0.95, aes(fill = PROJ_AGE_1 )) +
  #scale_fill_gradient(low = "#A9D4A4",
  #                    high = "#032916",
  #                    limits = c(1,917), # min and max of spatraster,
  #                    na.value = "transparent",
  #                    name = "forest age") +
  geom_spatraster(data = COVER, maxcell = 5e+07,
                  alpha = 0.8, aes(fill = PROJ_AGE_1)) +
  #geom_sf(data = UD_1_df, alpha = 0.15,  fill = "#F1BD3A", col = "#754F18") +
  scale_fill_manual(breaks = c(93,94,95,96,91,92,97),
                    labels = c("cut block", "immature forest","mature forest","old growth","road","water","other"),
                    values = c("#E4E2DA","#A9D4A4","#22651A","#032916","#636363","#84B2E0","#B9B9B9"),
                    name = "Land Class") +
  geom_sf(data = DATA_1_sf, size = 1.75, shape = 21, 
          fill = "#CEF9FF", col = "#093B42", stroke = 1.5) +
  geom_sf(data = UD_1_df, alpha = 0.25,  fill = "#FFBD17", col = "#54370C") +
  theme_bw() +
  #coord_sf(crs = st_crs(4326)) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),
        panel.background = element_rect(fill = "transparent"),
        plot.background = element_rect(fill = "transparent", color = NA),
        legend.position = "none",
        #legend.position.inside = c(0.28,0.12),
        legend.title = element_text(size=12, family = "sans", face = "bold", hjust = 0.5),
        legend.text = element_text(size=11, family = "sans", face = "bold"),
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
    pad_y = unit(-0.007, "cm"),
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



# crop raster
DATA <- do.call(rbind.data.frame, DATA_2)
DATA_sf <- st_as_sf(DATA, coords = c("longitude", "latitude"), 
                    crs = crs(LAND))
DATA_ext <- ext(DATA_sf)

POLY <- as.polygons(DATA_ext, crs = "EPSG:4326") 
# create a 4000 m buffer around the polygon (buffer ensures all points and UD boundaries are within the raster's boundary)
POLY_buff <- buffer(POLY, width = 400)
# create new extent that includes buffer
POLY_ext <- ext(POLY_buff)
LAND_crop <- crop(LAND,
                  POLY_ext,
                  snap = "out")
COVER <- as.factor(LAND_crop)

# plot
site1_2_plot <- ggplot() +
  geom_spatraster(data = COVER, maxcell = 5e+07,
                  alpha = 0.8, aes(fill = PROJ_AGE_1)) +
  #geom_sf(data = UD_1_df, alpha = 0.15,  fill = "#F1BD3A", col = "#754F18") +
  scale_fill_manual(breaks = c(93,94,95,96,91,92,97),
                    labels = c("cut block", "immature forest","mature forest","old growth","road","water","other"),
                    values = c("#E4E2DA","#A9D4A4","#22651A","#032916","#636363","#84B2E0","#B9B9B9"),
                    name = "Land Class") +
  geom_sf(data = DATA_2_sf, size = 1.75, shape = 21, 
          fill = "#CEF9FF", col = "#093B42", stroke = 1.5) +
  geom_sf(data = UD_2_df, alpha = 0.25,  fill = "#FFBD17", col = "#54370C") +
  theme_bw() +
  #coord_sf(crs = st_crs(4326)) +
  theme(panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),
        panel.background = element_rect(fill = "transparent"),
        plot.background = element_rect(fill = "transparent", color = NA),
        legend.position = "none",
        #legend.position.inside = c(0.28,0.12),
        legend.title = element_text(size=12, family = "sans", face = "bold", hjust = 0.5),
        legend.text = element_text(size=11, family = "sans", face = "bold"),
        legend.background = element_rect(fill = "transparent"),
        plot.title = element_text(hjust = 0, size = 12, family = "sans", face = "bold"),
        axis.title.y = element_blank(),
        axis.title.x = element_blank(),
        axis.text.y = element_blank(),
        axis.text.x  = element_blank(),
        axis.ticks = element_blank(),
        strip.background=element_blank(),
        plot.margin = unit(c(0.2,0.2,0.2,0.2), "cm")) +
  labs(title = "(b)")  +
  ggspatial::annotation_scale(
    location = "tr",
    pad_y = unit(-0.0085, "cm"),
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

# create layout
layout_design <- "
  AAABB
  AAACC
"

# assemble plots
ISLAND_plot + site1_2_plot + vargas_plot + plot_layout(design = layout_design, heights = c(1, 1.5)) &   
  theme(plot.background = element_rect(fill = "transparent", color = NA), 
        panel.background = element_rect(fill = "transparent", color = NA),
        plot.title.position = "plot"
  )

ggsave("./FIGURES/Figure_1.png", width = 8.5, height = 7.5, units = "in", 
       dpi = 300, bg = "transparent")
