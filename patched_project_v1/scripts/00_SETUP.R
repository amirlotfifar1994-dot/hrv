# 00_SETUP.R
ROOT <- normalizePath(getwd())
SEC8 <- file.path(ROOT, "Section 8")
SEC9 <- file.path(ROOT, "Section 9")
OUT  <- file.path(ROOT, "outputs_testmode")

dir.create(file.path(ROOT, "data"), showWarnings = FALSE)
dir.create(OUT, showWarnings = FALSE)

dir.create("C:/temp_rstan", showWarnings = FALSE)
Sys.setenv(TMPDIR="C:/temp_rstan", TEMP="C:/temp_rstan", TMP="C:/temp_rstan")

suppressPackageStartupMessages({ library(rstan) })
rstan::rstan_options(auto_write = TRUE)
options(mc.cores = 1)
message("ROOT: ", ROOT)

# 00_SIMULATE_TESTMODE_DATA.R
suppressPackageStartupMessages({
  library(dplyr)
})

source("simulate_rl_data.R")

set.seed(20251124)

N  <- 160
T  <- 360
ids <- sprintf("P%03d", 1:N)

# گروه‌ها (متعادل + کمی shuffle)
Group <- rep(c("Biofeedback", "Control"), each = N/2)
Group <- sample(Group, size = N, replace = FALSE)

# کوارییت‌ها
Age <- pmin(pmax(round(rnorm(N, 25, 5)), 18), 45)
Sex <- sample(c("Male", "Female"), N, replace = TRUE)
BMI <- round(rnorm(N, 24, 3), 1)

baseline_logRMSSD <- rnorm(N, mean = 3.2, sd = 0.35)

mean_resp_rate <- rnorm(N, mean = 13.5, sd = 1.8)
resp_variance  <- pmax(rnorm(N, mean = 1.2, sd = 0.35), 0.1)

BDI_II   <- pmin(pmax(round(rnorm(N, 10, 6)), 0), 40)
GAD_7    <- pmin(pmax(round(rnorm(N,  7, 5)), 0), 21)
PSQI     <- pmin(pmax(round(rnorm(N,  5, 2)), 0), 21)
IPAQ_MET <- round(exp(rnorm(N, log(1500), 0.8)))

# دستکاری HRV: Biofeedback کمی بیشتر
delta_logRMSSD <- rnorm(N, mean = ifelse(Group=="Biofeedback", 0.20, 0.05), sd = 0.20)

# پارامترهای RL (کاری می‌کنیم Biofeedback کمی "بهتر" شود)
alpha_pos <- pmin(pmax(rbeta(N, 2.5, 5.5) + ifelse(Group=="Biofeedback", 0.03, 0.00), 0.01), 0.99)
alpha_neg <- pmin(pmax(rbeta(N, 2.0, 6.0) + ifelse(Group=="Biofeedback",-0.02, 0.00), 0.01), 0.99)

# β را به delta هم ربط می‌دهیم تا mediation محتمل شود
z_delta <- as.numeric(scale(delta_logRMSSD))
logbeta <- rnorm(N, mean = 0.6 + 0.20*(Group=="Biofeedback") + 0.35*z_delta, sd = 0.35)
beta    <- exp(logbeta)

kappa <- rnorm(N, mean = ifelse(Group=="Biofeedback", -0.05, 0.10), sd = 0.60)

optimal <- make_optimal_arm_schedule(T)
idx_default <- make_EVrel_windows()
idx_stable  <- sort(unique(c(1:60, 121:180, 241:300)))  # conservative
idx_full    <- 1:T                                     # full

simulate_subject_full <- function(pid, grp, a_pos, a_neg, b, k, T=360) {
  Q <- c(0, 0)
  prev_choice <- -1L
  prev_outcome <- NA_real_
  
  choice <- integer(T)
  outcome <- numeric(T)
  EV_diff <- numeric(T)
  RT_prev <- numeric(T)
  DeltaIBI_z <- numeric(T)
  Switch_After_Loss <- rep(NA_integer_, T)
  
  for (t in 1:T) {
    # EV_diff = Q_A - Q_B (مشاهده‌پذیر در دیتای شبیه‌سازی)
    EV_diff[t] <- Q[1] - Q[2]
    
    # سیگنال قلبی را طوری بساز که بعد از loss کمی بالا برود
    base_mu <- ifelse(!is.na(prev_outcome) && prev_outcome < 0, 0.6, -0.1)
    DeltaIBI_z[t] <- rnorm(1, mean = base_mu, sd = 1.0)
    
    # RT را مرتبط با "قطعیت" بساز (|EV_diff| بیشتر → RT کمتر)
    RT_prev[t] <- pmin(pmax(rlnorm(1, meanlog = -0.7 - 0.08*abs(EV_diff[t]), sdlog = 0.35), 0.2), 1.8)
    
    # پرش/پافشاری (پرزرویی) + یک اثر کوچک از DeltaIBI بعد از loss
    pers_bonus <- if (prev_choice == -1L) 0 else if (prev_choice == 1L) k else -k
    if (!is.na(prev_outcome) && prev_outcome < 0) {
      # بعد از loss: deceleration بیشتر → پافشاری کمتر → سوئیچ بیشتر
      pers_bonus <- pers_bonus + (-0.35) * DeltaIBI_z[t]
    }
    
    logit_pA <- b * (Q[1] - Q[2]) + pers_bonus
    pA <- 1 / (1 + exp(-logit_pA))
    a <- sample(c(1L,2L), 1, prob = c(pA, 1-pA))
    choice[t] <- a
    
    # پاداش طبق برنامه optimal (p_high/p_low)
    p_high <- 0.80; p_low <- 0.20
    p_reward <- if (optimal[t] == a) p_high else p_low
    rew <- rbinom(1, 1, p_reward)
    out <- ifelse(rew==1, 10, -10)
    outcome[t] <- out
    
    # Switch_After_Loss را برای "تریال بعد از loss" تعریف کن
    if (!is.na(prev_outcome) && prev_outcome < 0 && prev_choice %in% c(1L,2L)) {
      Switch_After_Loss[t] <- as.integer(choice[t] != prev_choice)
    }
    
    # یادگیری
    PE <- out - Q[a]
    if (PE >= 0) Q[a] <- Q[a] + a_pos * PE else Q[a] <- Q[a] + a_neg * PE
    
    prev_choice <- a
    prev_outcome <- out
  }
  
  data.frame(
    Participant_ID = pid,
    Group = grp,
    Trial_Num = 1:T,
    Choice = choice,
    Outcome = outcome,
    EV_diff = EV_diff,
    DeltaIBI_z = DeltaIBI_z,
    RT_prev = RT_prev,
    Switch_After_Loss = Switch_After_Loss
  )
}

trials <- bind_rows(lapply(1:N, function(i){
  simulate_subject_full(ids[i], Group[i], alpha_pos[i], alpha_neg[i], beta[i], kappa[i], T)
}))

# EV_rel سازگار با انتخاب‌ها
EV_rel <- sapply(ids, function(pid){
  ch <- trials %>% filter(Participant_ID==pid) %>% arrange(Trial_Num) %>% pull(Choice)
  compute_EV_rel(ch, optimal, idx_default)
})

EV_rel_conservative <- sapply(ids, function(pid){
  ch <- trials %>% filter(Participant_ID==pid) %>% arrange(Trial_Num) %>% pull(Choice)
  compute_EV_rel(ch, optimal, idx_stable)
})

EV_rel_full <- sapply(ids, function(pid){
  ch <- trials %>% filter(Participant_ID==pid) %>% arrange(Trial_Num) %>% pull(Choice)
  mean(ch[idx_full] == optimal[idx_full])
})

# ستون‌های اضافه برای sensitivity (ساده ولی کاربردی)
logSDNN <- baseline_logRMSSD + rnorm(N, 0, 0.12)
logHF   <- baseline_logRMSSD + rnorm(N, 0, 0.18)

Cycle_Phase <- rep(NA_character_, N)
female_idx <- which(Sex=="Female")
Cycle_Phase[female_idx] <- sample(c("Follicular","Ovulatory","Luteal"), length(female_idx), replace=TRUE)

participants <- data.frame(
  ID=ids, Group=Group, Age=Age, Sex=Sex, BMI=BMI,
  baseline_logRMSSD=baseline_logRMSSD,
  delta_logRMSSD=delta_logRMSSD,
  mean_resp_rate=mean_resp_rate, resp_variance=resp_variance,
  BDI_II=BDI_II, GAD_7=GAD_7, PSQI=PSQI, IPAQ_MET=IPAQ_MET,
  EV_rel=EV_rel,
  logSDNN=logSDNN, logHF=logHF, Cycle_Phase=Cycle_Phase,
  EV_rel_conservative=EV_rel_conservative,
  EV_rel_liberal=EV_rel,   # همین window پیش‌فرض
  EV_rel_full=EV_rel_full
)

# کمی missingness (برای اینکه MICE معنی داشته باشد)
set.seed(20251124)
for (col in c("BMI","BDI_II","GAD_7","PSQI","IPAQ_MET")) {
  miss_idx <- sample(1:N, size = round(0.06*N))
  participants[miss_idx, col] <- NA
}

dir.create(file.path(ROOT, "data"), showWarnings = FALSE)
write.csv(participants, file.path(ROOT, "data", "participants_testmode.csv"), row.names=FALSE)
write.csv(trials,       file.path(ROOT, "data", "trials_testmode.csv"),       row.names=FALSE)

cat("Saved:\n",
    file.path(ROOT, "data", "participants_testmode.csv"), "\n",
    file.path(ROOT, "data", "trials_testmode.csv"), "\n")

# sanity checks
stopifnot(nrow(participants)==N)
stopifnot(nrow(trials)==N*T)
stopifnot(all(c("Participant_ID","Trial_Num","Choice","Outcome","Group") %in% names(trials)))
stopifnot(all(c("EV_rel","delta_logRMSSD","baseline_logRMSSD") %in% names(participants)))

