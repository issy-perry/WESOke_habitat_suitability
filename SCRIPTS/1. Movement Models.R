# load packages
library(ctmm)
library(stringr)
library(sf)
library(terra)
library(tictoc)


# import tel data
DATA_df <- read.csv("./DATA/Raw_data/all_owl_telemetry_data.csv")

# remove time zone from timestamp
DATA_df$time_pst <- str_sub(DATA_df$time_pst, end = -4)

# convert to telemetry object
DATA <- as.telemetry(data.frame(ID = DATA_df$ID,
                                timestamp = DATA_df$time_pst,
                                longitude = DATA_df$longitude,
                                latitude = DATA_df$latitude))

# remove vargas individuals
#DATA[c("33333","44444")] <- NULL


# assign projection
projection(DATA) <- median(DATA)

# save tel data
save(DATA, file = "./DATA/Tel_data_all.rda")


# create list for results
FITS <- list()
for(i in 1:length(DATA)){
  #extract the ith individual
  IND <- DATA[[i]]
  # fit the movement model using the usual workflow 
  # (following vargas data analysis workflow)
  # generate the variogram
  vg.cilla <- variogram(cilla)
  # fit the variogram
  GUESS <- ctmm.guess(cilla, interactive= FALSE)
  # fit the movement models
  FIT <- ctmm.select(cilla,
                     CTMM = GUESS,
                     cores = -1,
                     trace = TRUE)
  # add result to list
  FITS[[i]] <- FIT
} # end of loop

# rename list
names(FITS) <- names(DATA)

# save results
save(FITS, file = "./RESULTS/FITS/Other/Fits_all.rda")

# estimate HRs
AKDEs <- akde(DATA,
              FITS,
              weights = T,
              res = 50)

# rename list
names(AKDEs) <- names(DATA)

# save results
save(AKDEs, file = "./RESULTS/AKDEs/Other/AKDEs_all.rda")
