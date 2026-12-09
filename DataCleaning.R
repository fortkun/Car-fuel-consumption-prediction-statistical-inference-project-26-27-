source("Visualization.R")

mpgdat <- read.csv("auto_mpg.csv", na.strings = "?")

dim(mpgdat) 
names(mpgdat)
str(mpgdat)

mpgdat <- na.omit(mpgdat)
mpgdat<- unique(mpgdat)

mpgdat$car_name <- as.character(mpgdat$car_name)

mpgdat$car_name <- sub("^chevroelt", "chevrolet", mpgdat$car_name)
mpgdat$car_name <- sub("^toyouta", "toyota",    mpgdat$car_name)
mpgdat$car_name <- sub("^vokswagen", "volkswagen", mpgdat$car_name)
mpgdat$car_name <- sub("^hi ", "ih ", mpgdat$car_name)
mpgdat$car_name <- sub("^maxda", "mazda", mpgdat$car_name)
mpgdat$car_name <- sub("^chevy","chevrolet",mpgdat$car_name)
mpgdat$car_name <- sub("^vw","volkswagen", mpgdat$car_name)
mpgdat$car_name <- sub("^mercedes benz","mercedes-benz", mpgdat$car_name)
mpgdat$car_name <- sub("^capri ii","mercury capri ii", mpgdat$car_name)
mpgdat$car_name <- sub("@", "&", mpgdat$car_name)

mpgdat$origin <- as.character(mpgdat$origin)

mpgdat$origin[mpgdat$origin == "1"] <- "US"
mpgdat$origin[mpgdat$origin == "2"] <- "JP"
mpgdat$origin[mpgdat$origin == "3"] <- "EU"

mpgdat$origin <- as.factor(mpgdat$origin)
mpgdat$cylinders <- as.factor(mpgdat$cylinders)

dim(mpgdat) 
names(mpgdat)
str(mpgdat)

write.csv(mpgdat, "auto_mpg(cleaned).csv", row.names = FALSE)
