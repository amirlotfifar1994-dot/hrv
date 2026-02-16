# 04_MAKE_REPORT.R
# Safe runner: prefers 00_SETUP_clean.R to avoid accidental re-simulation/overwrite.

here <- normalizePath(getwd())

# If we're in scripts/ folder, jump to project root
if (basename(here) == "scripts" && file.exists(file.path("..", "00_SETUP_clean.R"))) {
  setwd("..")
}

if (file.exists("00_SETUP_clean.R")) {
  source("00_SETUP_clean.R")
} else {
  # fallback (may re-simulate if your old setup mixes simulation!)
  source(file.path("scripts", "00_SETUP.R"))
}

logf <- file.path(OUT, "04_make_report_log.txt")
cat("=== MAKE REPORT START ===\n", file=logf, append=FALSE)
sink(logf, split=TRUE, append=TRUE)

setwd(ROOT)
stopifnot(file.exists("TESTMODE_make_report.R"))
source("TESTMODE_make_report.R")

cat("=== MAKE REPORT END ===\n")
sink()
