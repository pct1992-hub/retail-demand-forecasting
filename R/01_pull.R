# Get the M5 zip from Kaggle, extract the three files we use, and record their checksums.
#
# Two ways to get the zip. Both need a Kaggle account that has accepted the rules:
#   1. Download it in a browser from M5_PAGE and save it in data/raw/, or
#   2. Install and sign in to the Kaggle command line tool, and this script fetches it.

source("R/00_config.R")
dir.create(RAW_DIR, recursive = TRUE, showWarnings = FALSE)

if (!file.exists(M5_ZIP) && nzchar(Sys.which("kaggle"))) {
  system2("kaggle", c("competitions", "download", "-c", "m5-forecasting-accuracy", "-p", shQuote(RAW_DIR)))
}
if (!file.exists(M5_ZIP)) {
  stop("Zip not found. Download it from ", M5_PAGE, " and save it as ", M5_ZIP)
}

in_zip <- unzip(M5_ZIP, list = TRUE)
print(in_zip[, c("Name", "Length")])
missing_files <- setdiff(M5_FILES, basename(in_zip$Name))
if (length(missing_files)) stop("Not in the zip: ", paste(missing_files, collapse = ", "))
unzip(M5_ZIP, files = in_zip$Name[basename(in_zip$Name) %in% M5_FILES],
      exdir = RAW_DIR, junkpaths = TRUE)

# First run records the checksums. Later runs, on any computer, must match them.
found <- tibble(file = M5_FILES, md5 = unname(tools::md5sum(file.path(RAW_DIR, M5_FILES))))
if (file.exists(M5_CHECKSUMS)) {
  recorded <- read_csv(M5_CHECKSUMS, show_col_types = FALSE)
  if (!identical(found$md5, recorded$md5[match(found$file, recorded$file)])) {
    stop("The files differ from the ones this project was built on. See ", M5_CHECKSUMS)
  }
  cat("Files match the recorded checksums.\n")
} else {
  write_csv(found, M5_CHECKSUMS)
  cat("Recorded checksums in", M5_CHECKSUMS, "\n")
}
