used_cars <- read.csv("D:/Projects/R/SML/car/used_cars.csv", stringsAsFactors = FALSE)
head(used_cars)

# There is no NAN

colSums(is.na(used_cars))

used_cars[used_cars == " "] <- NA 
used_cars[used_cars == ""] <- NA

levels(used_cars$accident)
