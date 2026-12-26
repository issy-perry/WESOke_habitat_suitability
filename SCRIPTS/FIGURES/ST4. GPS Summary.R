library(ctmm)
library(flextable)
# load data
load("./DATA/Tel_data_all.rda")

# manually creating df because extracting information in a more dynamic way is being difficult
INFO <- data.frame(ID = names(DATA),
                   grid = c("grid vargas", # 33333
                            "NA", # 35559 # but very close to panel i
                            "NA", # 35560
                            "NA", # 35567
                            "NA", # 35568
                            "panel i", # 35570
                            "NA", # 40910
                            "NA", # 40911
                            "NA", # 40912
                            "panel i", # 42512
                            "NA", # 42514
                            "panel h", # 42518
                            "NA", # 42568
                            "grid vargas"),
                   start_date = c(min(DATA[[1]]$timestamp), 
                                  min(DATA[[2]]$timestamp),
                                  min(DATA[[3]]$timestamp),
                                  min(DATA[[4]]$timestamp),
                                  min(DATA[[5]]$timestamp),
                                  min(DATA[[6]]$timestamp),
                                  min(DATA[[7]]$timestamp),
                                  min(DATA[[8]]$timestamp),
                                  min(DATA[[9]]$timestamp),
                                  min(DATA[[10]]$timestamp),
                                  min(DATA[[11]]$timestamp),
                                  min(DATA[[12]]$timestamp),
                                  min(DATA[[13]]$timestamp),
                                  min(DATA[[14]]$timestamp)),
                   end_date = c(max(DATA[[1]]$timestamp), 
                                max(DATA[[2]]$timestamp),
                                max(DATA[[3]]$timestamp),
                                max(DATA[[4]]$timestamp),
                                max(DATA[[5]]$timestamp),
                                max(DATA[[6]]$timestamp),
                                max(DATA[[7]]$timestamp),
                                max(DATA[[8]]$timestamp),
                                max(DATA[[9]]$timestamp),
                                max(DATA[[10]]$timestamp),
                                max(DATA[[11]]$timestamp),
                                max(DATA[[12]]$timestamp),
                                max(DATA[[13]]$timestamp),
                                max(DATA[[14]]$timestamp)),
                   fixes = c(nrow(DATA[[1]]),
                             nrow(DATA[[2]]),
                             nrow(DATA[[3]]),
                             nrow(DATA[[4]]),
                             nrow(DATA[[5]]),
                             nrow(DATA[[6]]),
                             nrow(DATA[[7]]),
                             nrow(DATA[[8]]),
                             nrow(DATA[[9]]),
                             nrow(DATA[[10]]),
                             nrow(DATA[[11]]),
                             nrow(DATA[[12]]),
                             nrow(DATA[[13]]),
                             nrow(DATA[[14]]))
)


# create table
tel_table <- flextable(INFO)

# set font type
tel_table <- font(tel_table, fontname = "sans", part = "all")

# increase line spacing so text is not so close to each other
#aru_table <- line_spacing(aru_table, space = 1.5, part = "body")

# increase the widths of columns manually
tel_table <- width(tel_table, j = "ID", width = 1)
tel_table <- width(tel_table, j = "grid", width = 1)
tel_table <- width(tel_table, j = "start_date", width = 1.5)
tel_table <- width(tel_table, j = "end_date", width = 1.5)
tel_table <- width(tel_table, j = "fixes", width = 1)


# save table
save_as_image(tel_table, path = "./FIGURES/Table_S4.png", 
              res = 600)

plot(aru_table)
