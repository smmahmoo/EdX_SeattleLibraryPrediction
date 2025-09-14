##########################################################################################################################################
# Seattle Library Checkout Prediction
# Salman Mahmood
# 08/26/2025
##########################################################################################################################################

repos_cran <- "https://cloud.r-project.org"

if (!require("tidyverse",  character.only=TRUE)) install.packages("tidyverse",  repos=repos_cran, dependencies=TRUE)
if (!require("lubridate",  character.only=TRUE)) install.packages("lubridate",  repos=repos_cran, dependencies=TRUE)
if (!require("caret",      character.only=TRUE)) install.packages("caret",      repos=repos_cran, dependencies=TRUE)
if (!require("data.table", character.only=TRUE)) install.packages("data.table", repos=repos_cran, dependencies=TRUE)
if (!require("httr2",      character.only=TRUE)) install.packages("httr2",      repos=repos_cran, dependencies=TRUE)
if (!require("jsonlite",   character.only=TRUE)) install.packages("jsonlite",   repos=repos_cran, dependencies=TRUE)
if (!require("iterators",  character.only=TRUE)) install.packages("iterators",  repos=repos_cran, dependencies=TRUE)
if (!require("ggplot2",    character.only=TRUE)) install.packages("ggplot2",    repos=repos_cran, dependencies=TRUE)
if (!require("scales",     character.only=TRUE)) install.packages("scales",     repos=repos_cran, dependencies=TRUE)
if (!require("zoo",        character.only=TRUE)) install.packages("zoo",        repos=repos_cran, dependencies=TRUE)
if (!require("ranger",     character.only=TRUE)) install.packages("ranger",     repos=repos_cran, dependencies=TRUE)
if (!require("Metrics",    character.only=TRUE)) install.packages("Metrics",    repos=repos_cran, dependencies=TRUE)


# Load libraries
library(tidyverse)
library(lubridate)
library(caret)
library(data.table)
library(httr2)
library(jsonlite)
library(iterators)
library(ggplot2)
library(scales)
library(zoo)
library(ranger)
library(Metrics)

####################################################################################################################################
# Helper Functions
####################################################################################################################################

# Helper Function 1: input is the entire data table, the function takes the CheckoutDateTime (which is a string) column 
# and changes it to a IDate.
# This function creates another column called Date which has the Unix timestamp of CheckoutDateTime.

make_Date <- function(DT) {
  # Strip time and AM/PM, change to "MM/DD/YYYY" format
  x <- as.character(DT[["CheckoutDateTime"]])
  DT[, CheckoutDateTime := as.IDate(sub(" .*", "", x), format = "%m/%d/%Y")]
  DT[, Date := as.integer(as.POSIXct(as.IDate(sub(" .*", "", x), format = "%m/%d/%Y"), tz = "UTC"))]
}

#=================================================================================================================================#

# Helper Function 2: Input is the entire data table and the Integrated_Library_System__ILS__Data_Dictionary lookup table
# This function joins the lookup table twice, once to translate ItemType and again to translate Collection.

apply_lookup <- function(DT, lookup__table) {
  
  # Translate ItemType
  DT <- merge(DT, lookup_table, by.x = "ItemType", by.y = "Code", all.x = TRUE, sort = FALSE)
  
  # Translate Collection
  DT <- merge(DT, lookup_table, by.x = "Collection", by.y = "Code", all.x = TRUE, sort = FALSE)
  
  # Rename columns and select only the columns we need
  DT <- DT %>% rename(FormatSubgroup = "FormatSubgroup.y")
  DT <- DT %>% select(c("Date","BibNumber","CheckoutDateTime", "ItemType", "Collection","FormatSubgroup"))
}

#=================================================================================================================================#

# Helper Function 3: Use OpenWeatherMap to add teh daily average weather in Seattle.
# This data is included as a CSV, no need to download it using this API.
# This is included in case the CSV does not exist.

apply_weather <- function(DT){
  API_KEY <- "YOUR-API-KEY"
  date <- DT %>% select("Date") %>% unique()
  geo_str <- paste0( "http://api.openweathermap.org/geo/1.0/direct?q=Seattle,Washington&limit=1&appid=", API_KEY)
  geo_req <- request(geo_str) %>% req_perform()
  geo_res <-fromJSON(resp_body_string(geo_req))
  print(geo_res)
  
  results <- foreach(x=iter(date, by='row', .combine='rbind')) %do% {
    get_str <- paste0( "https://api.openweathermap.org/data/3.0/onecall/timemachine?lat=",geo_res$lat,"&lon=",geo_res$lon,"&dt=",x,"&units=imperial&appid=", API_KEY)
    req <- request(get_str) %>% req_perform() 
    req <- fromJSON(resp_body_string(req))
    selection_cols <- c("dt", "sunrise", "sunset", "temp", "feels_like", "pressure", "humidity", "dew_point", "clouds", "wind_speed", "wind_deg", "weather_main", "weather_desc") 
    req <- req$data %>% mutate(weather_main = weather[[1]]$main, weather_desc = weather[[1]]$description) %>% select(selection_cols)
    print(req)
  }
  
  results_out <- rbindlist(results, use.names = TRUE, fill = TRUE)
  print(results_out)
  fwrite(results_out, file = file.path(csv_dir, "weather_data.csv"))
}

#=================================================================================================================================#

# Helper Function 4: Chunks the rows of a list to length <= 300
# Another function for the weather data, if you want to limit the API calls.

chunk_dt <- function(DT, size = 300) {
  # don’t modify DT by reference; compute grouping factor from row indices
  grp <- ceiling(seq_len(nrow(DT)) / size)
  split(DT, grp)  # returns a list of data.tables
}

# Read just the columns we need
needed_cols <- c("BibNumber","CheckoutDateTime", "ItemType", "Collection")

#=================================================================================================================================#

# Helper Function 5: Cleaning multi-word values by removing white spcae and replacing it with a '_'.
# Instead of 'Video Game' this function will change it to 'Video_Game'.

clean_underscore <- function(x) {
  if (is.factor(x)) x <- as.character(x)
  x <- trimws(x)
  # keep NA as NA
  x[!is.na(x)] <- gsub("\\s+", "_", x[!is.na(x)])   # spaces/tabs → underscore
  x
}

#=================================================================================================================================#

# Main Function: This function takes the data and apply's the helper functions 
aggregate_one <- function(f) {
  message("reading: "+ f )
  DT <- fread(f, header = TRUE, select = needed_cols, showProgress = TRUE)
  DT <- make_Date(DT)
  DT <- DT[!is.na(Date)]
  DT <- apply_lookup(DT, lookup_table)
  
  print(DT)
}

####################################################################################################################################
# Data Set Creation
####################################################################################################################################

# The data can be downloaded from Kaggle,
# https://www.kaggle.com/datasets/seattle-public-library/seattle-library-checkout-records
# The data used is Checkouts_By_Title_Data_Lens_2006.csv to Checkouts_By_Title_Data_Lens_2017.csv
# In the same data set there is another csv Integrated_Library_System__ILS__Data_Dictionary.csv
# This file is used to translate the ItemType and Collection columns to human readable names.

#=================================================================================================================================#
# Variable init and initial file read
#=================================================================================================================================#

# Download the data from Kaggle and save the csv files in a folder. 
# Update csv_dir below with that folder location

csv_dir <- "/Users/salmanmahmood/Library/CloudStorage/OneDrive-Personal/Documents/Courses and Certifications/Data Science/Capstone/Final Submission Seattle/"
files <- list.files(csv_dir, "Checkouts_By.*\\.csv$", full.names = TRUE)

lookup_table <- fread(file.path(csv_dir, "Integrated_Library_System__ILS__Data_Dictionary.csv"))
lookup_table <- lookup_table %>% rename(FormatSubgroup = "Format Subgroup")
#=================================================================================================================================#
# Initialization point
#=================================================================================================================================#

if (!file.exists(file.path(csv_dir, "daily_counts_wide.csv"))){
  if (!file.exists(file.path(csv_dir, "daily_counts_long.csv"))){
    # Aggregate each file independently¬
    message("Aggregating per file...")
    per_file <- lapply(files, aggregate_one)
    print(per_file)
    
    # Merge all per-file results and aggregate again
    message("Merging & final aggregation...")
    daily_long <- rbindlist(per_file, use.names = TRUE, fill = TRUE)
  }else {
    daily_long <- fread(file.path(csv_dir, "daily_counts_long.csv"))
  }
  
  cols <- c("FormatSubgroup")
  daily_long <- daily_long[, (cols) := lapply(.SD, clean_underscore), .SDcols = cols]  
  print(daily_long)
  
  # Pivot to wide (Item types as columns). For many item types, keep long format.
  message("Pivoting to wide...")
  daily_wide <- dcast(daily_long, Date+CheckoutDateTime ~ FormatSubgroup, value.var = "BibNumber", fill = 0)
  print(daily_wide)
} else {
  daily_wide <- fread(file.path(csv_dir, "daily_counts_wide.csv"))
}

if (!file.exists(file.path(csv_dir, "weather_data.csv"))) {
  apply_weather(daily_wide)
}
weather_csv <- fread(file.path(csv_dir, "weather_data.csv"))
final_output = merge(daily_wide, weather_csv, by.x = "Date", by.y = "dt", all.x = TRUE, sort = FALSE)
print(final_output)

# Save results
fwrite(daily_long, file = file.path(csv_dir, "daily_counts_long.csv"))
fwrite(final_output, file = file.path(csv_dir, "daily_counts_wide.csv"))

# Peek a the data set
print(head(daily_long))
print(final_output)

####################################################################################################################################
# Exploratory Data Analysis
####################################################################################################################################

#=================================================================================================================================#
# Config 
#=================================================================================================================================#
eda_csv  <- "/Users/salmanmahmood/Downloads/SeattleLIbraryData/"
eda_file <- "daily_counts_wide.csv"
unix_col_idx <- 1
date_col_idx <- 2
subcat_idx   <- 3:20
weather_idx  <- 21:28
date_feat_idx <- 32:38
fourier_idx <- 40:45

#=================================================================================================================================#
# 1) Load & normalize
#=================================================================================================================================#

eda_filepath <- paste0(eda_csv, eda_file)
DT <- fread(eda_filepath) %>% select(-sunrise, -sunset)

setnames(DT, unix_col_idx, "Date_unix")
setnames(DT, date_col_idx, "Date")

DT[, Date_unix := suppressWarnings(as.integer(Date_unix))]
DT[, Date      := as.IDate(as.character(Date))]

# coerce subcategory counts to numeric; NA -> 0
for (j in subcat_idx) DT[[j]] <- suppressWarnings(as.numeric(DT[[j]]))
DT[, (subcat_idx) := lapply(.SD, function(x){ x[is.na(x)] <- 0; x }), .SDcols = subcat_idx]

# weather as numeric (keep NA for now)
wx_cols <- names(DT)[intersect(weather_idx, seq_len(ncol(DT)))]
for (nm in wx_cols) DT[[nm]] <- suppressWarnings(as.numeric(DT[[nm]]))

sub_cols <- names(DT)[intersect(subcat_idx, seq_len(ncol(DT)))]

# total checkouts
DT[, TotalCheckouts := rowSums(.SD, na.rm = TRUE), .SDcols = subcat_idx]

# date features (for EDA)
DT[, `:=` (
  dow   = factor(wday(Date), levels = 1:7,
                 labels = c("Mon","Tue","Wed","Thu","Fri","Sat","Sun")),
  month = factor(month(Date), levels = 1:12, labels = month.abb),
  woy   = isoweek(Date),
  dom   = mday(Date),
  doy   = yday(Date),
  year  = year(Date),
  is_weekend = as.integer(wday(Date) >= 6)
)]

exclude <- intersect(c("Date","Date_unix","Category"), names(DT))
num_cols <- names(DT)[sapply(DT, is.numeric)]
scale_cols <- setdiff(num_cols, exclude)

# ---- compute per-column min/max and scale to [0,1] ----
mins <- DT[, lapply(.SD, function(x) suppressWarnings(min(x, na.rm = TRUE))), .SDcols = scale_cols]
maxs <- DT[, lapply(.SD, function(x) suppressWarnings(max(x, na.rm = TRUE))), .SDcols = scale_cols]

for (nm in scale_cols) {
  mn  <- mins[[nm]]
  mx  <- maxs[[nm]]
  rng <- mx - mn
  if (!is.finite(rng) || rng <= 0) {
    # constant or all-NA column → set to 0
    DT[, (nm) := 0]
  } else {
    # (x - min) / (max - min), NA stays NA
    DT[, (nm) := (get(nm) - mn) / rng]
  }
}

print(DT)

#=================================================================================================================================#
# 3) Time-series views
#=================================================================================================================================#

# Overall trend
ggplot(DT[, .(Total = sum(TotalCheckouts)), by = Date],
       aes(Date, Total)) +
  geom_line(linewidth = 0.5) +
  scale_y_continuous(labels = comma) +
  labs(title = "Daily Total Checkouts (All Categories)",
       x = NULL, y = "Checkouts")

# Faceted by Category (top 8 by volume)
topK <- DT[, .(Total = sum(TotalCheckouts)), by=year][order(-Total)][1:8, year]
ggplot(DT[year %in% topK, .(Total = sum(TotalCheckouts)), by=.(Date, year)],
       aes(Date, Total, colour = year(Date))) +
  geom_line(linewidth = 0.3) +
  facet_wrap(~ year(Date), scales = "free_x", ncol = 2) +
  scale_y_continuous(labels = comma) +
  guides(colour = "none") +
  labs(title = "Daily Checkouts by Year",
       x = NULL, y = "Checkouts")

# Seasonal profile by Day-of-Week
ggplot(DT, aes(dow, TotalCheckouts)) +
  stat_summary(fun = mean, geom = "col") +
  labs(title = "Average Checkouts by Day of Week",
       x = "Day of Week", y = "Avg Daily Checkouts")

# Month-of-year profile
ggplot(DT, aes(month, TotalCheckouts)) +
  stat_summary(fun = mean, geom = "col") +
  labs(title = "Average Checkouts by Month",
       x = "Month", y = "Avg Daily Checkouts")

#=================================================================================================================================#
# 4) Subcategory structure (optional)
#=================================================================================================================================#

# Share of each subcategory within Category (long format)
subcat_names <- names(DT)[subcat_idx]
Long <- melt(DT, id.vars = c("Date", "TotalCheckouts"),
             measure.vars = subcat_names, variable.name = "Subcat",
             value.name = "Count")

Long[, Share := Count / pmax(1, TotalCheckouts)]

# Top 6 subcats overall
top_sub <- Long[, .(Total = sum(Count)), by=Subcat][order(-Total)][1:6, Subcat]
ggplot(Long[Subcat %in% top_sub],
       aes(Date, Count, colour = Subcat)) +
  geom_line(linewidth = 0.3, alpha = 0.8) +
  facet_wrap(~ Subcat, scales = "free_y", ncol = 2) +
  scale_y_continuous(labels = comma) +
  guides(colour = "none") +
  labs(title = "Top Subcategory Volume Over Time",
       x = NULL, y = "Daily Checkouts")

#=================================================================================================================================#
# 5) Weather relationships
#=================================================================================================================================#

# Correlation of weather with TotalCheckouts (Pearson & Spearman)
cor_table_wx <- function(DT, wx_cols, target = "TotalCheckouts") {
  out <- lapply(wx_cols, function(nm) {
    x <- DT[[nm]]; y <- DT[[target]]
    ok <- is.finite(x) & is.finite(y)
    if (sum(ok) < 10) return(NULL)
    data.table(feature = nm,
               pearson  = suppressWarnings(cor(x[ok], y[ok], method="pearson")),
               spearman = suppressWarnings(cor(x[ok], y[ok], method="spearman")),
               n = sum(ok))
  })
  rbindlist(out, fill = TRUE)[order(-abs(pearson))]
}
ct_wx <- cor_table_wx(DT, wx_cols)

cor_table_subcat <- function(DT, sub_cols, target = "TotalCheckouts") {
  out <- lapply(sub_cols, function(nm) {
    x <- DT[[nm]]; y <- DT[[target]]
    ok <- is.finite(x) & is.finite(y)
    if (sum(ok) < 10) return(NULL)
    data.table(feature = nm,
               pearson  = suppressWarnings(cor(x[ok], y[ok], method="pearson")),
               spearman = suppressWarnings(cor(x[ok], y[ok], method="spearman")),
               n = sum(ok))
  })
  rbindlist(out, fill = TRUE)[order(-abs(pearson))]
}
ct_subcat <- cor_table_subcat(DT, sub_cols)

# Scatter + smooth for top 3 pearson
top3_pearson <- head(ct_wx$feature[order(-(ct_wx$pearson))], 3)
for (nm in top3_pearson) {
  p <- ggplot(DT, aes_string(nm, "TotalCheckouts")) +
    geom_point(alpha = 0.15, size = 0.8) +
    geom_smooth(method = "loess", se = FALSE) +
    labs(title = paste("Checkouts vs", nm), x = nm, y = "Total Checkouts")
  print(p)
}

# Scatter + smooth for top 3 spearman
top3_spearman <- head(ct_wx$feature[order(-(ct_wx$spearman))], 3)
for (nm in top3_spearman) {
  p <- ggplot(DT, aes_string(nm, "TotalCheckouts")) +
    geom_point(alpha = 0.15, size = 0.8) +
    geom_smooth(method = "loess", se = FALSE) +
    labs(title = paste("Checkouts vs", nm), x = nm, y = "Total Checkouts")
  print(p)
}

top3_pearson <- head(ct_subcat$feature[order(-(ct_subcat$pearson))], 3)
for (nm in top3_pearson) {
  p <- ggplot(DT, aes_string(nm, "TotalCheckouts")) +
    geom_point(alpha = 0.15, size = 0.8) +
    geom_smooth(method = "loess", se = FALSE) +
    labs(title = paste("Checkouts vs", nm), x = nm, y = "Total Checkouts")
  print(p)
}

# Scatter + smooth for top 3 spearman
top3_spearman <- head(ct_subcat$feature[order(-(ct_subcat$spearman))], 3)
for (nm in top3_spearman) {
  p <- ggplot(DT, aes_string(nm, "TotalCheckouts")) +
    geom_point(alpha = 0.15, size = 0.8) +
    geom_smooth(method = "loess", se = FALSE) +
    labs(title = paste("Checkouts vs", nm), x = nm, y = "Total Checkouts")
  print(p)
}

#=================================================================================================================================#
# 6) Aggregation to monthly + STL decomposition (seasonality)
#=================================================================================================================================#

monthly <- DT[, .(Total = sum(TotalCheckouts)), by=.(YearMon = as.yearmon(Date))]
monthly <- monthly[order(YearMon)]
ts_m <- ts(monthly$Total, frequency = 12,
           start = c(as.integer(format(min(DT$Date), "%Y")),
                     as.integer(format(min(DT$Date), "%m"))))

decomp <- stl(ts_m, s.window = "periodic")
plot(decomp, main = "STL Decomposition of Monthly Checkouts")

# Identify outliers, if any

q <- quantile(DT$TotalCheckouts, probs = c(0.25, 0.75), na.rm = TRUE)
iqr <- q[2] - q[1]
lo  <- q[1] - 0.75*iqr
hi  <- q[2] + 0.75*iqr
DT[, is_outlier := as.integer(TotalCheckouts < lo | TotalCheckouts > hi)]
cat("Outlier days:", DT[, sum(is_outlier, na.rm=TRUE)], "\n")

print(DT)

# Fourier seasonality for annual cycle (helps tree/linear models)
K <- 3  # number of harmonics
for (k in 1:K) {
  DT[, paste0("fourier_sin_",k) := sin(2*pi*k*doy/365.25)]
  DT[, paste0("fourier_cos_",k) := cos(2*pi*k*doy/365.25)]
}
print(DT)

# Save engineered table for modeling if you like:
fwrite(DT, file = file.path(eda_csv, "daily_features_engineered.csv"))


####################################################################################################################################
# Prediction Model Creation
####################################################################################################################################

#=================================================================================================================================#
# Config 
#=================================================================================================================================#
final_csv  <- "/Users/salmanmahmood/Downloads/SeattleLIbraryData/"
final_file <- "daily_features_engineered.csv"

unix_col_idx <- 1
date_col_idx <- 2
subcat_idx   <- 3:20
weather_idx  <- 21:28
date_feat_idx <- 32:38
fourier_idx <- 40:45

#=================================================================================================================================#
# Load & normalize
#=================================================================================================================================#

final_filepath <- paste0(final_csv, final_file)
DT <- fread(final_filepath)

names(DT)

# Train-Test Split
setorder(DT, Date)
n <- nrow(DT)
split_idx <- floor(0.8 * n)   # last 20% = holdout
train <- DT[1:split_idx]
test  <- DT[(split_idx+1):n]

# Features = date feats + weather cols
date_feats   <- c("dow","month","woy","dom","doy", "is_weekend")
weather_cols <- names(DT)[intersect(weather_idx, seq_len(ncol(DT)))]
fourier_cols <- names(DT)[intersect(fourier_idx, seq_len(ncol(DT)))]
feature_cols <- c(date_feats, weather_cols, fourier_cols)

# Compute train medians for numeric features (excluding factors)
num_feats <- feature_cols[sapply(train[, ..feature_cols], is.numeric)]
feat_medians <- train[, lapply(.SD, function(x) median(x, na.rm = TRUE)), .SDcols = num_feats]
for (nm in num_feats) {
  med <- feat_medians[[nm]]
  if (is.finite(med)) {
    set(train, which(is.na(train[[nm]])), nm, med)
    set(test,  which(is.na(test[[nm]])),  nm, med)
  }
}

train_reg <- train %>% select(Date, feature_cols, "TotalCheckouts")
test_reg <- test %>% select(Date, feature_cols, "TotalCheckouts")

train_clf <- train %>% select(Date, feature_cols, "TotalCheckouts")
test_clf <- test %>% select(Date, feature_cols, "TotalCheckouts")

global_avg <- mean(DT$TotalCheckouts, na.rm = TRUE)
train_clf[, avg_train := global_avg]
test_clf[,  avg_train := global_avg]
train_clf[, Busy := TotalCheckouts > avg_train]
test_clf[,  Busy := TotalCheckouts  > avg_train]

# Make Busy a factor with explicit, ordered levels carried from train → test
train_clf[, Busy := factor(Busy, levels = c(FALSE, TRUE), labels = c("FALSE","TRUE"))]
test_clf[,  Busy := factor(Busy,  levels = c(FALSE, TRUE), labels = c("FALSE","TRUE"))]

print(train_reg)
print(train_clf)

# -----------------------------
# Train models (ranger)
# -----------------------------
rf_reg <- ranger(
  formula = as.formula(paste("TotalCheckouts ~", paste(feature_cols, collapse = " + "))),
  data    = train_reg,
  num.trees = 1000,
  mtry = floor(sqrt(length(feature_cols))),
  min.node.size = 5,
  seed = 123,
  importance = "impurity"
)

rf_clf <- ranger(
  formula = as.formula(paste("Busy ~", paste(feature_cols, collapse = " + "))),
  data    = train_clf,
  num.trees = 1000,
  mtry = floor(sqrt(length(feature_cols))),
  min.node.size = 1,
  seed = 124,
  probability = TRUE,
  classification = TRUE,
  importance = "impurity"
)

# -----------------------------
# Evaluate on holdout
# -----------------------------
print(rf_reg)
pred_reg_test <- predict(rf_reg, data = test_reg)$predictions
rmse_reg <- rmse(test_reg$TotalCheckouts, pred_reg_test)

print(rf_clf)

pred_clf_prob <- predict(rf_clf, data = test_clf)$predictions[, "TRUE"]
pred_clf_lbl  <- pred_clf_prob >= 0.5
acc_clf <- mean(pred_clf_lbl == test_clf$Busy, na.rm = TRUE)

cat(sprintf("Holdout RMSE (TotalCheckouts): %.3f\n", rmse_reg))
cat(sprintf("Holdout Accuracy: %.3 f\n", acc_clf))

