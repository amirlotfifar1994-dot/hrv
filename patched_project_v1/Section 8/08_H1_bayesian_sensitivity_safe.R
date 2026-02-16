# 08_H1_bayesian_sensitivity_safe.R
# Makes brms backend robust: cmdstanr if available, else rstan.
# Expects `df` in environment.

backend <- if (requireNamespace("cmdstanr", quietly=TRUE)) "cmdstanr" else "rstan"
cat("brms backend:", backend, "\n")

priors_H1 <- c(
  prior(normal(0,   0.5), class = "b"),
  prior(exponential(1),  class = "sigma"),
  prior(normal(0.75, 0.2), class = "Intercept")
)

model_H1_bayes <- brm(
  EV_rel ~ Group + baseline_logRMSSD + mean_resp_rate +
    resp_variance + Age + Sex,
  data   = df,
  prior  = priors_H1,
  family = gaussian(),
  chains = 4,
  iter   = 4000,
  warmup = 2000,
  cores  = min(4, max(1, parallel::detectCores() - 1)),
  seed   = 20251124,
  backend = backend
)

summary(model_H1_bayes)
pp_check(model_H1_bayes, ndraws = 100)

post_draws <- posterior::as_draws_df(model_H1_bayes)
post_group <- dplyr::select(post_draws, b_GroupBiofeedback)
p_positive <- mean(post_group$b_GroupBiofeedback > 0)
cat("P(Group effect > 0 | data) =", p_positive, "\n")

model_H1_null <- brm(
  EV_rel ~ baseline_logRMSSD + mean_resp_rate +
    resp_variance + Age + Sex,
  data   = df,
  prior  = priors_H1,
  family = gaussian(),
  chains = 4,
  iter   = 4000,
  cores  = min(4, max(1, parallel::detectCores() - 1)),
  seed   = 20251124,
  backend = backend
)

BF_H1 <- bayes_factor(model_H1_bayes, model_H1_null, log = FALSE, repetitions = 10)
print(BF_H1)
