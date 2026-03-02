# ==============================================================================
# STEP 1: DATA IMPORT & INITIAL INSPECTION
# ==============================================================================
library(dplyr)
library(stringr)

used_cars <- read.csv("used_cars.csv", stringsAsFactors = FALSE)

# Which columns have NA values?
colSums(is.na(used_cars))

# Are there any hidden missing values (like "" or " ")?
colSums(apply(used_cars, 2, function(x) trimws(x) == ""), na.rm = TRUE)

# Inspect the data types
str(used_cars)

# ==============================================================================
# STEP 2: NUMERIC VARIABLES CLEANING
# ==============================================================================
# All initial values are characters. We must convert milage, price, and engine to numeric.

# 2.1 Convert 'milage' to numeric
used_cars$milage <- gsub(",", "", used_cars$milage)
used_cars$milage <- gsub(" mi.", "", used_cars$milage)
used_cars$milage <- as.numeric(used_cars$milage)

# 2.2 Convert 'price' to numeric
used_cars$price <- gsub("\\$", "", used_cars$price)
used_cars$price <- gsub(",", "", used_cars$price)
used_cars$price <- as.numeric(used_cars$price)

# 2.3 Extract 'engine' volume
# Format 1: *.*L
l1 <- str_extract(used_cars$engine, "[0-9]+\\.?[0-9]*L")
# Format 2: *.*Liter
l2 <- str_extract(used_cars$engine, "[0-9]+\\.?[0-9]*\\s*Liter")

# Combine formats and convert to numeric
used_cars$engine_l <- ifelse(!is.na(l1), l1, l2)
used_cars$engine_l <- as.numeric(str_extract(used_cars$engine_l, "[0-9]+\\.?[0-9]*"))

# Fill missing engine volume values with the median
used_cars$engine_l[is.na(used_cars$engine_l)] <- median(used_cars$engine_l, na.rm = TRUE)

# Drop the original 'engine' column
used_cars$engine <- NULL

# ==============================================================================
# STEP 3: CATEGORICAL VARIABLES CLEANING & FEATURE ENGINEERING
# ==============================================================================
# Convert standard categorical columns to factors
cat_cols <- c("brand", "model", "fuel_type", "transmission", "ext_col", "int_col", "accident", "clean_title")
used_cars[cat_cols] <- lapply(used_cars[cat_cols], as.factor)

# Print levels for initial inspection (Optional)
# for (i in cat_cols) {
#   cat("Levels of", i, ":\n")
#   print(levels(used_cars[[i]]))
#   cat("\n")
# }

# 3.1 Exterior Color (ext_col)
# Consolidating high-cardinality categorical variables into a few primary groups.
# This prevents the creation of excessive dummy variables, mitigates the risk of overfitting,
# and provides the model with statistically significant sample sizes.
used_cars$ext_col_clean <- case_when(
  str_detect(tolower(used_cars$ext_col), "white") ~ "White",
  str_detect(tolower(used_cars$ext_col), "black") ~ "Black",
  str_detect(tolower(used_cars$ext_col), "gray|grey|silver") ~ "Gray",
  str_detect(tolower(used_cars$ext_col), "red") ~ "Red",
  str_detect(tolower(used_cars$ext_col), "blue") ~ "Blue",
  TRUE ~ "Other"
)
used_cars$ext_col_clean <- as.factor(used_cars$ext_col_clean)

# 3.2 Accident History
# Converting accident text into binary format (1 = Accident reported, 0 = Clean).
# Missing data is filled with the median (0).
used_cars$accident_clean <- case_when(
  used_cars$accident == "None reported" ~ 0,
  used_cars$accident == "At least 1 accident or damage reported" ~ 1,
  TRUE ~ NA_real_
)
used_cars$accident_clean[is.na(used_cars$accident_clean)] <- median(used_cars$accident_clean, na.rm = TRUE)

# 3.3 Clean Title
# Converting to binary. We assume empty values ("") mean 'No' (0), but acknowledge this is an assumption.
used_cars$clean_title_clean <- ifelse(used_cars$clean_title == "Yes", 1, 0)

# 3.4 Transmission
# Grouping transmission types into 4 main categories.
used_cars$transmission_clean <- case_when(
  str_detect(tolower(used_cars$transmission), "auto|a/t|automatic") ~ "Automatic",
  str_detect(tolower(used_cars$transmission), "manual|m/t") ~ "Manual",
  str_detect(tolower(used_cars$transmission), "cvt") ~ "CVT",
  TRUE ~ "Other"
)
used_cars$transmission_clean <- as.factor(used_cars$transmission_clean)

# 3.5 Fuel Type
# Grouping fuel types. *Bug fixed: changed 'used_cars$transmission' to 'used_cars$fuel_type' in the condition*
used_cars$fuel_clean <- case_when(
  str_detect(tolower(used_cars$fuel_type), "gas") ~ "Gasoline",
  str_detect(tolower(used_cars$fuel_type), "diesel") ~ "Diesel",
  str_detect(tolower(used_cars$fuel_type), "hybrid") ~ "Hybrid",
  str_detect(tolower(used_cars$fuel_type), "plug-in hybrid") ~ "Plug-IN Hybrid",
  is.na(used_cars$fuel_type) | trimws(used_cars$fuel_type) == "" ~ NA_character_,
  TRUE ~ "Other"
)

# Imputing missing fuel types using the Mode function
get_mode <- function(v) {
  uniqv <- unique(na.omit(v))
  uniqv[which.max(tabulate(match(v, uniqv)))]
}
used_cars$fuel_clean[is.na(used_cars$fuel_clean)] <- get_mode(used_cars$fuel_clean)
used_cars$fuel_clean <- as.factor(used_cars$fuel_clean)

# ==============================================================================
# STEP 4: FEATURE ENGINEERING (AGE) & LOG TRANSFORMATION
# ==============================================================================

# 4.1 Car Age
# Calculating car age based on a 2026 prediction baseline.
used_cars$age <- 2026 - used_cars$model_year
used_cars$model_year <- NULL

# 4.2 Log Transformation of Target Variable (Price)
# The original price distribution is heavily right-skewed.
# We apply a log transformation to normalize the distribution, which significantly 
# improves the performance of Linear Regression models.
# hist(used_cars$price, breaks=400, main="Price Distribution", xlab="Price")
# hist(log(used_cars$price), main="Log-Price Distribution")
used_cars$log_price <- log(used_cars$price)
used_cars$price <- NULL

# ==============================================================================
# STEP 5: DROP NOISY / REDUNDANT COLUMNS
# ==============================================================================
# The 'model' and 'int_col' variables have extremely high cardinality and cause excessive noise.
# We drop them to prevent overfitting and improve model generalization.

# boxplot(log_price ~ model, data=used_cars, las=2, cex.axis=0.6)
used_cars$model <- NULL

# boxplot(log_price ~ int_col, data=used_cars, las=2, cex.axis=0.6)
used_cars$int_col <- NULL

# Drop original categorical columns since we created cleaned versions
used_cars$ext_col <- NULL
used_cars$accident <- NULL
used_cars$clean_title <- NULL
used_cars$fuel_type <- NULL
used_cars$transmission <- NULL

# ==============================================================================
# STEP 6: FINAL REVIEW & EXPORT
# ==============================================================================
str(used_cars)
summary(used_cars)

write.csv(used_cars, file = "cleaned_used_cars.csv", row.names = FALSE)