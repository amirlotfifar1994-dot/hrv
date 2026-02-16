# 03_RUN_SECTION8_CORE.R
source("00_SETUP.R")

logf <- file.path(OUT, "03_section8_core_log.txt")
cat("=== SECTION 8 CORE START ===\n", file=logf, append=FALSE)
sink(logf, split=TRUE, append=TRUE)

# Load required objects into environment (Section 8 expects these)
df <- read.csv(file.path(ROOT, "data", "participants_testmode.csv"))
df_trial_level <- read.csv(file.path(ROOT, "data", "trials_testmode.csv"))
df$Group <- as.factor(df$Group)
df$Sex <- as.factor(df$Sex)
df_trial_level$Group <- as.factor(df_trial_level$Group)

posterior <- readRDS(file.path(OUT, "posterior_extracted.rds"))
df_parameters <- read.csv(file.path(OUT, "df_parameters_testmode.csv"))

# Run scripts (core only)
setwd(SEC8)

core_scripts <- c(
  "00_setup_and_packages.R",
  "01_descriptives_and_baseline.R",
  "02_manipulation_check_deltaHRV.R",
  "03_H1_performance_EVrel.R",
  "04_H2_mediation_deltaHRV.R",
  "05_H3_RL_parameters.R",
  "06_H4_individual_differences.R",
  "07_H5_trial_level_coupling.R"
)

missing <- core_scripts[!file.exists(core_scripts)]
if (length(missing) > 0) stop("Missing Section 8 scripts: ", paste(missing, collapse=", "))

for (s in core_scripts) {
  cat("\n--- Running:", s, " ---\n")
  source(s)
}

cat("\n=== SECTION 8 CORE END ===\n")
sink()
