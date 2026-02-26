# Open data set

used_cars <- read.csv("D:/Projects/R/SML/car/used_cars.csv", stringsAsFactors = FALSE)


# Which data is missed or NAN
colSums(is.na(used_cars))

# Check the characteristics of the data set 
str(used_cars)
summary(used_cars)
head(used_cars)

# Turn milage as chr to numeric
used_cars$milage <- gsub(",", "", used_cars$milage)
used_cars$milage <- gsub(" mi.", "", used_cars$milage)
used_cars$milage <- as.numeric(used_cars$milage)

# Turn price as chr to num
used_cars$price <- gsub("\\$", "", used_cars$price)
used_cars$price <- gsub(",", "", used_cars$price)
used_cars$price <- as.numeric(used_cars$price)

# Turn engine to engine volume(engine_l) 
library(stringr)

##format 1 : *.*L
l1 <- str_extract(used_cars$engine, "[0-9]+\\.?[0-9]*L")

## format 2: *.*Liter
l2 <- str_extract(used_cars$engine, "[0-9]+\\.?[0-9]*\\s*Liter")

##combination of formats
used_cars$engine_l <- ifelse(!is.na(l1), l1, l2)

## Turn to numeric value
used_cars$engine_l <- as.numeric(str_extract(used_cars$engine_l, "[0-9]+\\.?[0-9]*"))

## Fill missed value
used_cars$engine_l[is.na(used_cars$engine_l)] <- median(used_cars$engine_l, na.rm = TRUE)

##summary(used_cars$engine_l)

## elimination of engine column
used_cars$engine <- NULL

## categorical values
cat_cols <- c("brand","model","fuel_type","transmission",
              "ext_col","int_col","accident","clean_title")

used_cars[cat_cols] <- lapply(used_cars[cat_cols], as.factor)


# Print levels for each categorical column
for (i in cat_cols) {
  cat("Levels of", i, ":\n")
  print(levels(used_cars[[i]]))
  cat("\n")
}

## color
used_cars$ext_col_clean <- case_when(
  str_detect(tolower(used_cars$ext_col), "white") ~ "White",
  str_detect(tolower(used_cars$ext_col), "black") ~ "Black",
  str_detect(tolower(used_cars$ext_col), "gray|grey|silver") ~ "Gray",
  str_detect(tolower(used_cars$ext_col), "red") ~ "Red",
  str_detect(tolower(used_cars$ext_col), "blue") ~ "Blue",
  TRUE ~ "Other"
)

used_cars$ext_col_clean <- as.factor(used_cars$ext_col_clean)

table(used_cars$ext_col_clean)

## accident
used_cars$accident_clean <- case_when(
  used_cars$accident == "None reported" ~ 0,
  used_cars$accident == "At least 1 accident or damage reported" ~ 1,
  TRUE ~ NA_real_
)
used_cars$accident_clean[is.na(used_cars$accident_clean)] <- 0

##clean title
used_cars$clean_title_clean <- ifelse(used_cars$clean_title == "Yes", 1, 0)

##fuel 
used_cars$fuel_clean <- case_when(
  str_detect(tolower(used_cars$fuel_type), "gas") ~ "Gasoline",
  str_detect(tolower(used_cars$fuel_type), "diesel") ~ "Diesel",
  str_detect(tolower(used_cars$fuel_type), "hybrid") ~ "Hybrid",
  TRUE ~ "Other"
)

used_cars$fuel_clean <- as.factor(used_cars$fuel_clean)

##transmition 
used_cars$transmission_clean <- case_when(
  str_detect(tolower(used_cars$transmission), "auto|a/t|automatic") ~ "Automatic",
  str_detect(tolower(used_cars$transmission), "manual|m/t") ~ "Manual",
  str_detect(tolower(used_cars$transmission), "cvt") ~ "CVT",
  TRUE ~ "Other"
)

used_cars$transmission_clean <- as.factor(used_cars$transmission_clean)

##elimination of main column
used_cars$ext_col    <- NULL
used_cars$accident  <- NULL
used_cars$clean_title <- NULL
used_cars$fuel_type <- NULL
used_cars$transmission <- NULL

# eliminate model ?!?! noise
used_cars$model <- NULL
used_cars$int_col <- NULL
str(used_cars)
summary(used_cars)

# turn model_year to age
used_cars$age <- 2026 - used_cars$model_year

summary(used_cars$age)
used_cars$model_year <- NULL

write.csv(used_cars, file = "cleaned_used_cars.csv", row.names = FALSE)
