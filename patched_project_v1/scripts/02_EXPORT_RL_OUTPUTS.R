# 02_EXPORT_RL_OUTPUTS.R
source("00_SETUP.R")

logf <- file.path(OUT, "02_export_rl_log.txt")
cat("=== EXPORT RL START ===\n", file=logf, append=FALSE)
sink(logf, split=TRUE, append=TRUE)

# Load trials
df_trial_level <- read.csv(file.path(ROOT, "data", "trials_testmode.csv"))
df_trial_level$Group <- as.factor(df_trial_level$Group)

# Load stanfit
fit_path <- file.path(SEC9, "dual_alpha_fit_stanfit.rds")
stopifnot(file.exists(fit_path))
fit <- readRDS(fit_path)
stopifnot(any(class(fit) == "stanfit"))

# Extract posterior (now safe)
cat("Extracting posterior...\n")
posterior <- rstan::extract(fit)
saveRDS(posterior, file.path(OUT, "posterior_extracted.rds"))
cat("Saved posterior_extracted.rds\n")

# Build df_parameters
setwd(SEC9)
source("fit_rl_model.R")
stan_data_tmp <- build_stan_data_from_trials(df_trial_level, T = 360)

alpha_pos_hat <- apply(posterior$alpha_pos, 2, mean)
alpha_neg_hat <- apply(posterior$alpha_neg, 2, mean)
beta_hat      <- apply(posterior$beta,      2, mean)
kappa_hat     <- apply(posterior$kappa,     2, mean)

df_parameters <- data.frame(
  Participant_ID = stan_data_tmp$ids,
  Group = ifelse(stan_data_tmp$group == 1, "Biofeedback", "Control"),
  alpha_pos = alpha_pos_hat,
  alpha_neg = alpha_neg_hat,
  beta      = beta_hat,
  kappa     = kappa_hat
)

setwd(ROOT)
write.csv(df_parameters, file.path(OUT, "df_parameters_testmode.csv"), row.names=FALSE)
cat("Saved df_parameters_testmode.csv\n")

cat("=== EXPORT RL END ===\n")
sink()
