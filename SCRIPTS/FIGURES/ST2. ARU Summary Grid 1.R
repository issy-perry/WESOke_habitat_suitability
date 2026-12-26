library(tidyverse)
library(sf)
library(flextable)
# load data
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
# add detection information
grid1$detected <- ifelse(grid1$detected == "barred_owl", 0, 1)
grid2$detected <- ifelse(grid2$detected == "barred_owl", 0, 1)
gridvargas$detected <- ifelse(gridvargas$detected %in% c("WESO-F","WESO-M","WESO-MF", "WESO-U"), 1, 0)

# add day of year and time of day
grid1$detection_time <- ymd_hms(grid1$detection_time)
grid1$day <- yday(grid1$detection_time) # vingette says use ymd but that doesn't work
class(grid1$day) # numeric in vingette as well
grid1$tod <- hour(grid1$detection_time) * 60 + minute(grid1$detection_time) + second(grid1$detection_time) / 60
class(grid1$tod) # numeric in vingette as well
# grid2
grid2$detection_time <- ymd_hms(grid2$detection_time)
grid2$day <- yday(grid2$detection_time) # vingette says use ymd but that doesn't work
class(grid2$day) # numeric in vingette as well
grid2$tod <- hour(grid2$detection_time) * 60 + minute(grid2$detection_time) + second(grid2$detection_time) / 60
class(grid2$tod) # numeric in vingette as well
# vargas
gridvargas$detection_time <- ymd_hm(gridvargas$detection_time)
gridvargas$day <- yday(gridvargas$detection_time)
gridvargas$tod <- hour(gridvargas$detection_time) * 60 + minute(gridvargas$detection_time) + second(gridvargas$detection_time) / 60
# reproject lat long to just coordinates (spOccupancy doesn't like lat long) (rown needs to be obs)
grid1_coords <- st_as_sf(grid1[c("longitude","latitude")], coords = c("longitude", "latitude"), crs = 4326)
grid1_coords <- st_transform(grid1_coords, crs = 32611)
grid1_coords <- cbind(grid1_coords, st_coordinates(grid1_coords))
grid1$easting <- grid1_coords$X
grid1$northing <- grid1_coords$Y
# grid 2
grid2_coords <- st_as_sf(grid2[c("longitude","latitude")], coords = c("longitude", "latitude"), crs = 4326)
grid2_coords <- st_transform(grid2_coords, crs = 32611)
grid2_coords <- cbind(grid2_coords, st_coordinates(grid2_coords))
grid2$easting <- grid2_coords$X
grid2$northing <- grid2_coords$Y
# vargas
gridvargas_coords <- st_as_sf(gridvargas[c("longitude","latitude")], coords = c("longitude", "latitude"), crs = 4326)
gridvargas_coords <- st_transform(gridvargas_coords, crs = 32611)
gridvargas_coords <- cbind(gridvargas_coords, st_coordinates(gridvargas_coords))
gridvargas$easting <- gridvargas_coords$X
gridvargas$northing <- gridvargas_coords$Y

# add site information
grid1$grid <- "grid 1"
grid2$grid <- "grid 2"
gridvargas$grid <- "grid vargas"
# bind dataframes together
TOTAL <- bind_rows(grid1, grid2, gridvargas)

# add zeros to na rows for forest age
TOTAL[is.na(TOTAL$forest_age), "forest_age"] <- 0
# remove NA timestamp row
TOTAL <- TOTAL[!is.na(TOTAL$tod),]


# get # of visits per aru
TOTAL <- TOTAL[order(TOTAL$aru_site_id, TOTAL$detection_time),]
TOTAL$visit <- ave(seq_len(nrow(TOTAL)), TOTAL$aru_site_id, FUN = seq_along)

TOTAL <- TOTAL %>%
  group_by(aru_site_id) |>
  mutate(
    start_date = min(detection_time),
    end_date = max(detection_time)#,
    #visit = ave(seq_len(nrow(TOTAL)), TOTAL$aru_site_id, FUN = seq_along)
  ) |>
  ungroup() %>%
  arrange(desc(row_number())) %>%
  distinct(aru_site_id, .keep_all = TRUE) # remove duplicates

# remove unneccessary rows (just want a summary of ARUs)
TOTAL[c("detection_time", "detected", "day", "tod", "easting", "northing","forest_age")] <- NULL 

# reorder columns and rows
TOTAL <- TOTAL[order(TOTAL$grid, TOTAL$aru_site_id),]
TOTAL <- TOTAL %>%
  relocate(grid, .before = aru_site_id)
TOTAL <- TOTAL %>%
  relocate(visit, .after = end_date)


# create table
aru_table <- flextable(TOTAL[TOTAL$grid == "grid 1",])


# set font type
aru_table <- font(aru_table, fontname = "sans", part = "all")

# increase line spacing so text is not so close to each other
#aru_table <- line_spacing(aru_table, space = 1.5, part = "body")

# increase the widths of columns manually
aru_table <- width(aru_table, j = "grid", width = 1)
aru_table <- width(aru_table, j = "aru_site_id", width = 1)
aru_table <- width(aru_table, j = "latitude", width = 1)
aru_table <- width(aru_table, j = "longitude", width = 1)
aru_table <- width(aru_table, j = "start_date", width = 1)
aru_table <- width(aru_table, j = "end_date", width = 1)
aru_table <- width(aru_table, j = "visit", width = 1)

# save table
save_as_image(aru_table, path = "./FIGURES/Table_S2.png", 
              res = 600)

plot(aru_table)
