# RUN_ALL_TESTMODE.R
# One-command reproducible run for TESTMODE data (patched_project_v2)

source("00_SETUP_clean.R")

# ------------------- toggles -------------------
DO_RL_FIT      <- TRUE    # Stan RL fit (Section 9) - light testmode settings
DO_EXPORT      <- TRUE    # posterior_extracted + df_parameters_testmode
DO_SEC8_CORE   <- TRUE    # Section 8 core scripts (00..07 + optional 08/09/10)
DO_BRMS_H1     <- FALSE   # Section 8 Bayesian sensitivity (heavy; needs brms/cmdstanr)
DO_SENS        <- FALSE   # Sensitivity analyses (requires extra columns in participants df)
DO_MICE        <- TRUE    # missing data check / MICE

DO_DIAG        <- TRUE    # convergence diagnostics + H3 posterior contrasts
DO_PPC         <- FALSE   # posterior predictive checks (Section 9.6.1) (can be slow)
PPC_DRAWS      <- 50      # keep it small for testmode

DO_PARAM_REC   <- FALSE   # parameter recovery simulation (Section 9.6.2) (very slow)
DO_LOO         <- FALSE   # LOO model comparison (Section 9.6.3) (needs log_lik in model)

DO_BLIND_EXPORT<- FALSE   # Section 10: create blinded participant dataset + key
DO_BEHAV_QC    <- FALSE   # Section 10: behavioral QC (needs RT + Choice columns in trials)

# ------------------- load data -------------------
df <- read.csv(file.path(DATA, "participants_testmode.csv"))
df_trial_level <- read.csv(file.path(DATA, "trials_testmode.csv"))

df$Group <- as.factor(df$Group)
if ("Sex" %in% names(df)) df$Sex <- as.factor(df$Sex)
df_trial_level$Group <- as.factor(df_trial_level$Group)

# ------------------- Section 9: fit dual-alpha model -------------------
if (DO_RL_FIT) {
  setwd(SEC9)
  source("fit_rl_model.R")
  stan_data <- build_stan_data_from_trials(df_trial_level, T = 360)

  fit_path <- file.path(SEC9, "dual_alpha_fit_stanfit.rds")
  if (!file.exists(fit_path)) {
    fit <- fit_dual_alpha_model(
      stan_data = stan_data,
      stan_file = "dual_alpha_rl.stan",
      chains = 2, iter = 600, warmup = 300,
      seed = 20251124,
      adapt_delta = 0.95, max_treedepth = 12
    )
    saveRDS(fit, fit_path)
  } else {
    fit <- readRDS(fit_path)
  }
  setwd(ROOT)
}

# ------------------- export posterior + df_parameters -------------------
if (DO_EXPORT) {
  fit_path <- file.path(SEC9, "dual_alpha_fit_stanfit.rds")
  stopifnot(file.exists(fit_path))
  fit <- readRDS(fit_path)

  posterior <- rstan::extract(fit)
  saveRDS(posterior, file.path(OUT, "posterior_extracted.rds"))

  setwd(SEC9); source("fit_rl_model.R")
  stan_data_tmp <- build_stan_data_from_trials(df_trial_level, T = 360)
  setwd(ROOT)

  df_parameters <- data.frame(
    Participant_ID = stan_data_tmp$ids,
    Group = ifelse(stan_data_tmp$group == 1, "Biofeedback", "Control"),
    alpha_pos = apply(posterior$alpha_pos, 2, mean),
    alpha_neg = apply(posterior$alpha_neg, 2, mean),
    beta      = apply(posterior$beta,      2, mean),
    kappa     = apply(posterior$kappa,     2, mean)
  )
  write.csv(df_parameters, file.path(OUT, "df_parameters_testmode.csv"), row.names = FALSE)
}

# ------------------- Section 8 analyses -------------------
if (DO_SEC8_CORE) {
  posterior <- readRDS(file.path(OUT, "posterior_extracted.rds"))
  df_parameters <- read.csv(file.path(OUT, "df_parameters_testmode.csv"))

  setwd(SEC8)
  source("00_setup_and_packages.R")
  source("01_descriptives_and_baseline.R")
  source("02_manipulation_check_deltaHRV.R")
  source("03_H1_performance_EVrel.R")
  source("04_H2_mediation_deltaHRV.R")
  source("05_H3_RL_parameters.R")
  source("06_H4_individual_differences.R")
  source("07_H5_trial_level_coupling.R")

  if (DO_BRMS_H1) source("08_H1_bayesian_sensitivity_safe.R")
  if (DO_SENS)    source("09_sensitivity_analyses_safe.R")
  if (DO_MICE)    source("10_missing_data_MICE.R")
  setwd(ROOT)
}

# ------------------- Diagnostics + H3 posterior contrasts -------------------
if (DO_DIAG) {
  fit <- readRDS(file.path(SEC9, "dual_alpha_fit_stanfit.rds"))
  setwd(SEC9)
  source("convergence_diagnostics.R")
  source("hypothesis_testing.R")
  run_convergence_diagnostics(fit)
  test_H3_parameters(fit)
  setwd(ROOT)
}

# ------------------- Section 9.6.1 PPC -------------------
if (DO_PPC) {
  fit <- readRDS(file.path(SEC9, "dual_alpha_fit_stanfit.rds"))
  setwd(SEC9)
  source("bayesian_analysis.R")
  posterior_predictive_checks(
    fit = fit,
    df_trial_level = df_trial_level,
    draws = PPC_DRAWS,
    p_high_default = 0.80,
    p_low_default  = 0.20
  )
  setwd(ROOT)
}

# ------------------- Section 9.6.2 Parameter recovery (slow) -------------------
if (DO_PARAM_REC) {
  setwd(SEC9)
  source("parameter_recovery_simulation.R")
  run_parameter_recovery(
    stan_file = "dual_alpha_rl.stan",
    N = 50,
    T = 360,
    chains = 2,
    iter = 1000,
    warmup = 500,
    adapt_delta = 0.95,
    max_treedepth = 12
  )
  setwd(ROOT)
}

# ------------------- Section 9.6.3 LOO comparison -------------------
if (DO_LOO) {
  fit <- readRDS(file.path(SEC9, "dual_alpha_fit_stanfit.rds"))
  setwd(SEC9)
  source("model_comparison.R")
  run_model_comparison_loo(fit_dual = fit)
  setwd(ROOT)
}

# ------------------- Section 10 utilities -------------------
if (DO_BLIND_EXPORT) {
  setwd(file.path(ROOT, "Section 10"))
  source("blinding_integrity.R")
  create_blinded_dataset(
    df = df,
    id_col = "Participant_ID",
    group_col = "Group",
    blinded_col = "Group_Blind",
    file_blinded = file.path(ROOT, "exports", "participant_data_blinded.csv"),
    file_key = file.path(ROOT, "exports", "group_blinding_key.csv")
  )
  setwd(ROOT)
}

if (DO_BEHAV_QC) {
  setwd(file.path(ROOT, "Section 10"))
  source("behavioral_data_quality_checks.R")

  needed <- c("RT", "Choice")
  if (!all(needed %in% names(df_trial_level))) {
    cat("Behavioral QC skipped: trials file missing columns: ",
        paste(setdiff(needed, names(df_trial_level)), collapse = ", "), "\n")
  } else {
    # if Choice is numeric 1/2, map to A/B
    tmp <- df_trial_level
    if (is.numeric(tmp$Choice)) tmp$Choice <- ifelse(tmp$Choice == 1, "A", "B")

    # run per participant
    ids <- unique(tmp$Participant_ID)
    qc_all <- do.call(rbind, lapply(ids, function(pid) {
      dfi <- tmp[tmp$Participant_ID == pid, ]
      behavioral_qc(dfi, participant_id = pid, trial_rt_col = "RT", choice_col = "Choice")
    }))
    dir.create(file.path(ROOT, "logs"), showWarnings = FALSE)
    write.csv(qc_all, file.path(ROOT, "logs", "behavioral_qc_summary.csv"), row.names = FALSE)
  }
  setwd(ROOT)
}

cat("\nDONE.\n")
