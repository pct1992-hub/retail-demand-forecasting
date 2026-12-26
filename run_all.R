# Rebuild everything from the Kaggle zip. Run from the project root:
#   Rscript run_all.R                     everything, about 40 minutes on an 8-core PC or better
#   Rscript run_all.R "18_export"         start from this step, for example after a failure
#
# "small" steps use the first 20-item, 3-store sample, which the report compares with the full one.
# "unlocked" scores the test year. Without it, 16_final_test.R only rehearses on the year before.
# The method was frozen before the February 2016 weeks were first scored, so running it
# again repeats that result. It is not a new test.
#
# Not listed below: 00, 09 and 12 hold settings and functions that other scripts load, and
# 20 is used only inside a test copy of the dashboard.

steps <- c("01_pull", "02_clean", "03_quality_checks", "04_review_chart", "05_segment", "06_baselines",
           "07_check_baselines", "08_diagnose", "10_choose_model", "11_test_model", "13_reconcile",
           "14_check_reconciliation", "15_final_round", "16_final_test", "16_final_test unlocked",
           "17_check_final_test", "18_export", "19_build_dashboard",
           "02_clean small", "05_segment small", "06_baselines small", "10_choose_model small", "11_test_model small",
           "21_report_results")
from <- commandArgs(trailingOnly = TRUE)
if (length(from)) {
  if (!from[1] %in% steps) stop("No step called ", from[1], ". Steps: ", paste(steps, collapse = ", "))
  steps <- steps[match(from[1], steps):length(steps)]
}
if (file.exists("dashboard/Demand Forecast.pbip")) {
  cat("dashboard/ already exists, so it is left as it is.\n"); steps <- setdiff(steps, "19_build_dashboard")
}

rscript <- file.path(R.home("bin"), "Rscript"); begun <- Sys.time()
for (step in steps) {
  part <- c(strsplit(step, " ")[[1]], ""); t0 <- Sys.time()
  cat("\n=====", step, "=====\n")
  Sys.setenv(M5_UNLOCK = if (part[2] == "unlocked") "score-feb-2016" else "",
             M5_SCALE  = if (part[2] == "small") "small" else "full")
  status <- system2(rscript, file.path("R", paste0(part[1], ".R")))
  if (status != 0) stop(step, " failed. Nothing after it was run.")
  cat(sprintf("----- %s took %.1f minutes\n", step, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}
cat(sprintf("\nDone in %.0f minutes. To rebuild the report: quarto render report/report.qmd\n", as.numeric(difftime(Sys.time(), begun, units = "mins"))))
