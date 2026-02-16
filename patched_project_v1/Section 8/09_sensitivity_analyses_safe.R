# 09_sensitivity_analyses_safe.R
# Wrapper that runs 09_sensitivity_analyses.R only where variables exist.
# Expects `df` in environment.

run_if_has <- function(vars, label, expr) {
  if (all(vars %in% names(df))) {
    cat("\n[Running]", label, "\n")
    force(expr)
  } else {
    cat("\n[Skipping]", label, "missing:", paste(setdiff(vars, names(df)), collapse=", "), "\n")
  }
}

# 8.10.1 Alternative HRV metrics
run_if_has(c("logSDNN","EV_rel","Group","mean_resp_rate","resp_variance","Age","Sex"), "H1 with logSDNN", {
  model_H1_logSDNN <- lm(EV_rel ~ Group + logSDNN + mean_resp_rate + resp_variance + Age + Sex, data=df)
  print(summary(model_H1_logSDNN))
})

run_if_has(c("logHF","EV_rel","Group","mean_resp_rate","resp_variance","Age","Sex"), "H1 with logHF", {
  model_H1_logHF <- lm(EV_rel ~ Group + logHF + mean_resp_rate + resp_variance + Age + Sex, data=df)
  print(summary(model_H1_logHF))
})

# 8.10.2 Subclinical exclusion
run_if_has(c("BDI_II","GAD_7","EV_rel","Group","baseline_logRMSSD","mean_resp_rate","resp_variance","Age","Sex"), "Exclude subclinical", {
  df_no_subclinical <- dplyr::filter(df, BDI_II < 14, GAD_7 < 10)
  model_H1_no_subclinical <- lm(EV_rel ~ Group + baseline_logRMSSD + mean_resp_rate + resp_variance + Age + Sex, data=df_no_subclinical)
  print(summary(model_H1_no_subclinical))
})

# 8.10.3 Menstrual cycle phase
run_if_has(c("Sex","Cycle_Phase","EV_rel","Group","baseline_logRMSSD","mean_resp_rate","resp_variance","Age"), "Cycle phase (female)", {
  df_female <- dplyr::filter(df, Sex == "Female")
  model_H1_cycle <- lm(EV_rel ~ Group + baseline_logRMSSD + mean_resp_rate + resp_variance + Age + Cycle_Phase, data=df_female)
  print(summary(model_H1_cycle))
})

# 8.10.4 EV_rel windows
run_if_has(c("EV_rel_conservative","EV_rel_liberal","EV_rel_full","Group","baseline_logRMSSD","mean_resp_rate","resp_variance","Age","Sex"), "EV_rel window variants", {
  model_H1_conservative <- lm(EV_rel_conservative ~ Group + baseline_logRMSSD + mean_resp_rate + resp_variance + Age + Sex, data=df)
  model_H1_liberal      <- lm(EV_rel_liberal      ~ Group + baseline_logRMSSD + mean_resp_rate + resp_variance + Age + Sex, data=df)
  model_H1_full         <- lm(EV_rel_full         ~ Group + baseline_logRMSSD + mean_resp_rate + resp_variance + Age + Sex, data=df)
  print(summary(model_H1_conservative)); print(summary(model_H1_liberal)); print(summary(model_H1_full))
})

# 8.10.6 ITT vs PP
run_if_has(c("Adherence_flag","EV_rel","Group","baseline_logRMSSD","mean_resp_rate","resp_variance","Age","Sex"), "Per-protocol (Adherence_flag)", {
  df_per_protocol <- dplyr::filter(df, Adherence_flag == 1)
  model_H1_PP <- lm(EV_rel ~ Group + baseline_logRMSSD + mean_resp_rate + resp_variance + Age + Sex, data=df_per_protocol)
  print(summary(model_H1_PP))
})
