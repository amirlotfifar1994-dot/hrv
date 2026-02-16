# 01_RUN_SECTION9_FIT.R
source("00_SETUP.R")

logf <- file.path(OUT, "01_section9_fit_log.txt")
cat("=== SECTION 9 FIT START ===\n", file=logf, append=FALSE)
sink(logf, split=TRUE, append=TRUE)

# 1) Load trials
trials_path <- file.path(ROOT, "data", "trials_testmode.csv")
stopifnot(file.exists(trials_path))
df_trial_level <- read.csv(trials_path)
df_trial_level$Group <- as.factor(df_trial_level$Group)

# 2) Build stan data
setwd(SEC9)
stopifnot(file.exists("fit_rl_model.R"))
source("fit_rl_model.R")
stopifnot(exists("build_stan_data_from_trials"))

stan_data <- build_stan_data_from_trials(df_trial_level, T = 360)
cat("Stan data built: N=", stan_data$N, " T=", stan_data$T, "\n")

# 3) Locate Stan model code
stan_files <- list.files(pattern="\\.stan$", ignore.case=TRUE)
if (length(stan_files) == 0) stop("No .stan file found in Section 9")
stan_file <- stan_files[1]
cat("Using Stan file:", stan_file, "\n")

# 4) Compile stanmodel (cached by auto_write)
cat("Compiling model (if needed)...\n")
sm <- rstan::stan_model(file = stan_file)

# 5) Sampling (TEST-mode speed)
cat("Sampling...\n")
fit <- rstan::sampling(
  object  = sm,
  data    = stan_data,
  chains  = 2,
  iter    = 600,
  warmup  = 300,
  seed    = 123,
  refresh = 50
)

# 6) Save stanfit
fit_path <- file.path(SEC9, "dual_alpha_fit_stanfit.rds")
saveRDS(fit, fit_path)
cat("Saved stanfit:", fit_path, "\n")

cat("=== SECTION 9 FIT END ===\n")
sink()
