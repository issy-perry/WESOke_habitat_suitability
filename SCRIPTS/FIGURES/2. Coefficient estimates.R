library(ctmm)
library(spOccupancy)
library(tidyverse)
library(ggpubr)
library(patchwork)

# load models
load("./RESULTS/RSFs/ctmm_mean_RSF_new.rda")
load("./RESULTS/Occupancy/Occupancy_model.rda")
# create a dataframe to house information for each individual
RSF_extract <- data.frame()

#extract summary output for an individual
df <- data.frame(t(summary(RSF_mean, units = FALSE)[["CI"]]))

#if value is available in summary output, extract it into the individual's dataframe. 
#if value is not available in summary output, include an NA in the column
for(i in 1:1) {
  # canopy height
  if ("canopy_height..1.canopy_height." %in% colnames(df)) {
    RSF_extract [i, "canopy_height_low"] <- df["low", "canopy_height..1.canopy_height."]
  }else{
    RSF_extract[i, "canopy_height_low"] <- NA
  }
  if ("canopy_height..1.canopy_height." %in% colnames(df)) {
    RSF_extract [i, "canopy_height_est"] <- df["est", "canopy_height..1.canopy_height."]
  }else{
    RSF_extract[i, "canopy_height_est"] <- NA
  }
  if ("canopy_height..1.canopy_height." %in% colnames(df)) {
    RSF_extract [i, "canopy_height_high"] <- df["high", "canopy_height..1.canopy_height."]
  }else{
    RSF_extract[i, "canopy_height_high"] <- NA
  }
  # cut block
  if ("cut_block..1.cut_block." %in% colnames(df)) {
    RSF_extract [i, "cut_block_low"] <- df["low", "cut_block..1.cut_block."]
  }else{
    RSF_extract[i, "cut_block_low"] <- NA
  }
  if ("cut_block..1.cut_block." %in% colnames(df)) {
    RSF_extract [i, "cut_block_est"] <- df["est", "cut_block..1.cut_block."]
  }else{
    RSF_extract[i, "cut_block_est"] <- NA
  }
  if ("cut_block..1.cut_block." %in% colnames(df)) {
    RSF_extract [i, "cut_block_high"] <- df["high", "cut_block..1.cut_block."]
  }else{
    RSF_extract[i, "cut_block_high"] <- NA
  }
  # forest age
  if ("forest_age..1.forest_age." %in% colnames(df)) {
    RSF_extract [i, "forest_age_low"] <- df["low", "forest_age..1.forest_age."]
  }else{
    RSF_extract[i, "forest_age_low"] <- NA
  }
  if ("forest_age..1.forest_age." %in% colnames(df)) {
    RSF_extract [i, "forest_age_est"] <- df["est", "forest_age..1.forest_age."]
  }else{
    RSF_extract[i, "forest_age_est"] <- NA
  }
  if ("forest_age..1.forest_age." %in% colnames(df)) {
    RSF_extract [i, "forest_age_high"] <- df["high", "forest_age..1.forest_age."]
  }else{
    RSF_extract[i, "forest_age_high"] <- NA
  }
  # rugosity
  if ("rugosity..1.rugosity." %in% colnames(df)) {
    RSF_extract [i, "rugosity_low"] <- df["low", "rugosity..1.rugosity."]
  }else{
    RSF_extract[i, "rugosity_low"] <- NA
  }
  if ("rugosity..1.rugosity." %in% colnames(df)) {
    RSF_extract [i, "rugosity_est"] <- df["est", "rugosity..1.rugosity."]
  }else{
    RSF_extract[i, "rugosity_est"] <- NA
  }
  if ("rugosity..1.rugosity." %in% colnames(df)) {
    RSF_extract [i, "rugosity_high"] <- df["high", "rugosity..1.rugosity."]
  }else{
    RSF_extract[i, "rugosity_high"] <- NA
  }
  # distance to water
  if ("dist_water..1.dist_water." %in% colnames(df)) {
    RSF_extract [i, "dist_water_low"] <- df["low", "dist_water..1.dist_water."]
  }else{
    RSF_extract[i, "dist_water_low"] <- NA
  }
  if ("dist_water..1.dist_water." %in% colnames(df)) {
    RSF_extract [i, "dist_water_est"] <- df["est", "dist_water..1.dist_water."]
  }else{
    RSF_extract[i, "dist_water_est"] <- NA
  }
  if ("dist_water..1.dist_water." %in% colnames(df)) {
    RSF_extract [i, "dist_water_high"] <- df["high", "dist_water..1.dist_water."]
  }else{
    RSF_extract[i, "dist_water_high"] <- NA}
  
  # cutblock
  if ("dist_road..1.dist_road." %in% colnames(df)) {
    RSF_extract [i, "dist_road_low"] <- df["low", "dist_road..1.dist_road."]
  }else{
    RSF_extract[i, "dist_road_low"] <- NA
  }
  if ("dist_road..1.dist_road." %in% colnames(df)) {
    RSF_extract [i, "dist_road_est"] <- df["est", "dist_road..1.dist_road."]
  }else{
    RSF_extract[i, "dist_road_est"] <- NA
  }
  if ("dist_road..1.dist_road." %in% colnames(df)) {
    RSF_extract [i, "dist_road_high"] <- df["high", "dist_road..1.dist_road."]
  }else{
    RSF_extract[i, "dist_road_high"] <- NA
  }} #end of inner loop

RSF_extract$Animal <- "WESOKE"

# remove cutblock columns
#RSF_extract[c(4:6,13:15)] <- NULL
# pivot and plot rsf estimates
RSF_pivot <- RSF_extract %>% 
  select(Animal, contains("_low")) %>% 
  pivot_longer(cols = -c(Animal), names_to = "type", values_to = "low") %>% 
  mutate(type = gsub("_low", "", type)) %>% 
  full_join(RSF_extract %>% 
              select(Animal, contains("_est")) %>% 
              pivot_longer(cols = -c(Animal), names_to = "type", values_to = "est") %>% 
              mutate(type = gsub("_est", "", type)), 
            by = c("Animal", "type")) %>% 
  full_join(RSF_extract %>% 
              select(Animal, contains("_high")) %>% 
              pivot_longer(cols = -c(Animal), names_to = "type", values_to = "high") %>% 
              mutate(type = gsub("_high", "", type)), 
            by = c("Animal", "type"))  %>% 
  
  ggplot() +
  geom_errorbar(aes(x = est, xmin = low, xmax = high, y = type), 
                width = 0.5, linewidth = 2.5, color = "#EA9F36", position = position_dodge(width = 0.5)) +
  geom_point(aes(x = est, y = type), color = "#EA9F36", shape = "l", size = 13,  position = position_dodge(width = 0.5)) +
  geom_vline(xintercept = 0, col = "darkgray", linetype = "dashed", size = 0.5) +
  theme(panel.background = element_blank(), 
        axis.line = element_line(color = "black"), 
        legend.position = "bottom",
        legend.title = element_blank(),
        legend.text = element_text(size=12, family = "sans", face = "bold"),
        axis.text.y = element_text(size = 12),
        axis.title.x = element_text(size = 12),
        axis.text.x  = element_text( size = 10,  family = "sans"),
        plot.title = element_text(hjust = 0, size = 12, family = "sans", face = "bold")) +
  labs(y = NULL, x = "Poisson Regression Coefficients", title = "(a)") 



load("./RESULTS/Occupancy/Occupancy_model_linear_raster.rda")
#samples <- cbind(
#  as.matrix(out$beta.samples), 
#  as.matrix(out$theta.samples),   
#  as.matrix(out$theta.samples)   
#)

#df <- as.data.frame(
#  t(apply(samples, 2, quantile, probs = c(0.025, 0.50, 0.95))))

#TEST <- df[c(2:6),]

#TEST$Animal <- "owl"

# converting like above isnt working just doing manually for now
summary(out)
TEST <- data.frame(canopy_height_low = -0.9055,
                   canopy_height_est = -0.2532,
                   canopy_height_high = 0.4473,
                   cut_block_low = -1.6802,
                   cut_block_est = 0.9052,
                   cut_block_high = 3.7282,
                   forest_age_low = -0.5407,
                   forest_age_est = 0.1948,
                   forest_age_high = 0.9384,
                   rugosity_low = -1.4074,
                   rugosity_est = -0.2147,
                   rugosity_high = 1.0677,
                   dist_water_low = 0.0304,
                   dist_water_est = 0.4386,
                   dist_water_high = 0.8935,
                   dist_road_low = -0.9394,
                   dist_road_est = -0.3892,
                   dist_road_high = 0.1151,
                   Animal = "owl")
# remove cutblock columns
#OM_extract[c(4:6,13:15)] <- NULL
# pivot and plot occupancy estimates
OM_pivot <- TEST %>% 
  select(Animal, contains("_low")) %>% 
  pivot_longer(cols = -c(Animal), names_to = "type", values_to = "low") %>% 
  mutate(type = gsub("_low", "", type)) %>% 
  full_join(TEST %>% 
              select(Animal, contains("_est")) %>% 
              pivot_longer(cols = -c(Animal), names_to = "type", values_to = "est") %>% 
              mutate(type = gsub("_est", "", type)), 
            by = c("Animal", "type")) %>% 
  full_join(TEST %>% 
              select(Animal, contains("_high")) %>% 
              pivot_longer(cols = -c(Animal), names_to = "type", values_to = "high") %>% 
              mutate(type = gsub("_high", "", type)), 
            by = c("Animal", "type"))  %>% 
  
  ggplot() +
  geom_errorbar(aes(x = est, xmin = low, xmax = high, y = type), 
                width = 0.5, linewidth = 2.5, color = "#36D8DE", position = position_dodge(width = 0.5)) +
  geom_point(aes(x = est, y = type), color = "#36D8DE", shape = "l", size = 13,  position = position_dodge(width = 0.5)) +
  geom_vline(xintercept = 0, col = "darkgray", linetype = "dashed", size = 0.5) +
  theme(panel.background = element_blank(), 
        axis.line = element_line(color = "black"), 
        legend.position = "bottom",
        legend.title = element_blank(),
        legend.text = element_text(size=12, family = "sans", face = "bold"),
        axis.text.y = element_text(size = 12),
        axis.title.x = element_text(size = 12),
        axis.text.x  = element_text( size = 10,  family = "sans"),
        plot.title = element_text(hjust = 0, size = 12, family = "sans", face = "bold")) +
  labs(y = NULL, x = "Posterior Estimates", title = "(b)") 

# assemble together
ggarrange(RSF_pivot, OM_pivot,
          ncol = 2, nrow = 1,
          common.legend = FALSE)

# save plots
ggsave("./FIGURES/Figure_2.png", width = 8.5, height = 5.5, units = "in", 
       dpi = 300, bg = "transparent")
