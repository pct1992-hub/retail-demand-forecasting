# Settings shared by every script. Run all scripts from the project root.

suppressPackageStartupMessages({
  library(data.table)  # fast reading of the large raw files
  library(tidyverse)
})

RAW_DIR <- Sys.getenv("M5_RAW_DIR", "data/raw")
# "full" is 150 items in all 10 stores. "small" is the 20-item, 3-store set used to build the pipeline.
SCALE   <- Sys.getenv("M5_SCALE", "full")
stopifnot(SCALE %in% c("small", "full"))
OUT_DIR <- Sys.getenv("M5_OUT_DIR", file.path("data/processed", SCALE))

# Source: Kaggle. Needs a Kaggle account that has accepted the competition rules.
M5_PAGE      <- "https://www.kaggle.com/competitions/m5-forecasting-accuracy/data"
M5_ZIP       <- file.path(RAW_DIR, "m5-forecasting-accuracy.zip")
M5_CHECKSUMS <- Sys.getenv("M5_CHECKSUMS", "data/m5_checksums.csv")  # safe to publish; holds no data


# The evaluation file has all 1,941 days. The validation file stops 28 days earlier.
SALES_FILE    <- "sales_train_evaluation.csv"
PRICES_FILE   <- "sell_prices.csv"
CALENDAR_FILE <- "calendar.csv"
M5_FILES      <- c(SALES_FILE, PRICES_FILE, CALENDAR_FILE)

# Sample design
CATEGORY       <- "FOODS"
N_PER_GROUP    <- if (SCALE == "full") c(high = 50, medium = 50, low = 50) else c(high = 7, medium = 7, low = 6)
SAMPLE_SEED    <- 20261224
HOLDOUT_WEEKS  <- 52  # the last year is for testing, so it is not used to choose items or stores

# Treating long gaps: a run of this many zero weeks or more counts as a long gap.
# The zeros stay in the data. Accuracy is reported with and without these weeks.
LONG_GAP_WEEKS <- 8

# Testing design
HORIZON  <- 12  # weeks ahead
N_STARTS <- 4   # back-to-back 12-week tests at the end of the data; the last one stays locked

# Model selection rule, written down before looking at any model score:
# lowest item-store WAPE on the tuning starts wins. If options are within half a point,
# take the one with the lower WAPE for the total of all stores and items.
TIE_POINTS <- 0.005
N_WORKERS  <- 8

# Fix for low forecasts, also decided in advance. The model gives a middle forecast (median)
# and an average forecast (mean). Blend them, and take the blend with the smallest bias, as
# long as item-store WAPE is no more than one point worse than the middle forecast alone.
BLENDS <- c(0, 0.25, 0.5, 0.75, 1)
MAX_WAPE_COST <- 0.01
