# TESTMODE_make_report.R
# Minimal, robust HTML report generator for TESTMODE runs.
# هدف: بدون وابستگی سنگین (rmarkdown/brms/...) یک گزارش قابل خواندن بسازد.
# خروجی: outputs_testmode/TESTMODE_report.html  + چند شکل PNG

# ---------- helpers ----------
html_escape <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;",  x, fixed = TRUE)
  x <- gsub(">", "&gt;",  x, fixed = TRUE)
  x <- gsub("\"","&quot;",x, fixed = TRUE)
  x
}

fmt_num <- function(x, digits=3) {
  if (length(x) == 0 || all(is.na(x))) return("")
  ifelse(is.na(x), "", formatC(x, format="f", digits=digits))
}

cohen_d <- function(x, g) {
  # two-group Cohen's d with pooled SD (handles NAs)
  g <- as.factor(g)
  lv <- levels(droplevels(g))
  if (length(lv) != 2) return(NA_real_)
  x1 <- x[g == lv[1]]; x2 <- x[g == lv[2]]
  x1 <- x1[!is.na(x1)]; x2 <- x2[!is.na(x2)]
  if (length(x1) < 2 || length(x2) < 2) return(NA_real_)
  m1 <- mean(x1); m2 <- mean(x2)
  s1 <- sd(x1); s2 <- sd(x2)
  sp <- sqrt(((length(x1)-1)*s1^2 + (length(x2)-1)*s2^2) / (length(x1)+length(x2)-2))
  (m1 - m2) / sp
}

safe_ttest <- function(x, g) {
  g <- as.factor(g)
  lv <- levels(droplevels(g))
  if (length(lv) != 2) return(NULL)
  ok <- !is.na(x) & !is.na(g)
  if (sum(ok) < 3) return(NULL)
  tryCatch(t.test(x ~ g), error=function(e) NULL)
}

# ---------- locate project root ----------
ROOT_guess <- normalizePath(getwd())
if (!file.exists(file.path(ROOT_guess, "data", "participants_testmode.csv")) &&
    file.exists(file.path(ROOT_guess, "..", "data", "participants_testmode.csv"))) {
  ROOT_guess <- normalizePath(file.path(ROOT_guess, ".."))
}

ROOT <- if (exists("ROOT")) ROOT else ROOT_guess
OUT  <- if (exists("OUT"))  OUT  else file.path(ROOT, "outputs_testmode")
dir.create(OUT, showWarnings=FALSE, recursive=TRUE)

fig_dir <- file.path(OUT, "figs")
dir.create(fig_dir, showWarnings=FALSE, recursive=TRUE)

# ---------- load data ----------
participants_path <- file.path(ROOT, "data", "participants_testmode.csv")
trials_path       <- file.path(ROOT, "data", "trials_testmode.csv")

df <- if (file.exists(participants_path)) read.csv(participants_path) else NULL
df_trial <- if (file.exists(trials_path)) read.csv(trials_path) else NULL

# RL outputs (optional)
params_path   <- file.path(OUT, "df_parameters_testmode.csv")
post_path     <- file.path(OUT, "posterior_extracted.rds")

df_params <- if (file.exists(params_path)) read.csv(params_path) else NULL
posterior <- if (file.exists(post_path)) readRDS(post_path) else NULL

# ---------- basic checks ----------
now_str <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
n_part  <- if (!is.null(df)) nrow(df) else NA_integer_
n_trials <- if (!is.null(df_trial)) nrow(df_trial) else NA_integer_

# ---------- figures ----------
figs <- character(0)

if (!is.null(df) && all(c("Group","delta_logRMSSD") %in% names(df))) {
  png(file.path(fig_dir, "delta_logRMSSD_boxplot.png"), width=1200, height=800, res=140)
  boxplot(delta_logRMSSD ~ Group, data=df, main="Manipulation check: delta_logRMSSD by Group",
          xlab="Group", ylab="delta_logRMSSD")
  dev.off()
  figs <- c(figs, "figs/delta_logRMSSD_boxplot.png")
}

if (!is.null(df) && all(c("Group","EV_rel") %in% names(df))) {
  png(file.path(fig_dir, "EVrel_boxplot.png"), width=1200, height=800, res=140)
  boxplot(EV_rel ~ Group, data=df, main="H1: EV_rel by Group", xlab="Group", ylab="EV_rel")
  dev.off()
  figs <- c(figs, "figs/EVrel_boxplot.png")
}

if (!is.null(df) && all(c("delta_logRMSSD","EV_rel") %in% names(df))) {
  png(file.path(fig_dir, "delta_vs_EVrel.png"), width=1200, height=800, res=140)
  plot(df$delta_logRMSSD, df$EV_rel, pch=16, xlab="delta_logRMSSD", ylab="EV_rel",
       main="Association: delta_logRMSSD vs EV_rel")
  abline(lm(EV_rel ~ delta_logRMSSD, data=df), lwd=2)
  dev.off()
  figs <- c(figs, "figs/delta_vs_EVrel.png")
}

if (!is.null(df_params) && all(c("Group","alpha_pos","alpha_neg","beta","kappa") %in% names(df_params))) {
  for (p in c("alpha_pos","alpha_neg","beta","kappa")) {
    png(file.path(fig_dir, paste0(p, "_boxplot.png")), width=1200, height=800, res=140)
    boxplot(df_params[[p]] ~ df_params$Group, main=paste0("RL parameter: ", p, " by Group"),
            xlab="Group", ylab=p)
    dev.off()
    figs <- c(figs, paste0("figs/", p, "_boxplot.png"))
  }
}

# Trial-level quick model (optional)
trial_model_txt <- ""
if (!is.null(df_trial) &&
    all(c("DeltaIBI_z","EV_diff","Switch_After_Loss","Group") %in% names(df_trial))) {
  df_trial$Switch_After_Loss <- as.factor(df_trial$Switch_After_Loss)
  df_trial$Group <- as.factor(df_trial$Group)
  m <- tryCatch(lm(DeltaIBI_z ~ EV_diff * Switch_After_Loss + Group, data=df_trial), error=function(e) NULL)
  if (!is.null(m)) {
    sm <- summary(m)
    trial_model_txt <- paste(capture.output(sm), collapse="\n")
  }
}

# ---------- tables / stats ----------
sec_blocks <- list()

if (!is.null(df) && "Group" %in% names(df)) {
  grp_counts <- table(df$Group)
  sec_blocks$counts <- grp_counts
}

baseline_vars <- c("Age","BMI","baseline_logRMSSD")
baseline_rows <- list()
if (!is.null(df) && "Group" %in% names(df)) {
  for (v in baseline_vars) {
    if (v %in% names(df)) {
      tt <- safe_ttest(df[[v]], df$Group)
      d  <- cohen_d(df[[v]], df$Group)
      baseline_rows[[v]] <- list(
        var=v,
        n=sum(!is.na(df[[v]])),
        mean1=mean(df[[v]][df$Group==levels(as.factor(df$Group))[1]], na.rm=TRUE),
        mean2=mean(df[[v]][df$Group==levels(as.factor(df$Group))[2]], na.rm=TRUE),
        p=if (!is.null(tt)) tt$p.value else NA_real_,
        d=d
      )
    }
  }
}

# Manipulation check
manip_row <- NULL
if (!is.null(df) && all(c("Group","delta_logRMSSD") %in% names(df))) {
  tt <- safe_ttest(df$delta_logRMSSD, df$Group)
  d  <- cohen_d(df$delta_logRMSSD, df$Group)
  manip_row <- list(
    var="delta_logRMSSD",
    mean_by_group=tapply(df$delta_logRMSSD, df$Group, mean, na.rm=TRUE),
    sd_by_group=tapply(df$delta_logRMSSD, df$Group, sd, na.rm=TRUE),
    p=if (!is.null(tt)) tt$p.value else NA_real_,
    d=d
  )
}

# H1 EV_rel
h1_row <- NULL
if (!is.null(df) && all(c("Group","EV_rel") %in% names(df))) {
  tt <- safe_ttest(df$EV_rel, df$Group)
  d  <- cohen_d(df$EV_rel, df$Group)
  h1_row <- list(
    var="EV_rel",
    mean_by_group=tapply(df$EV_rel, df$Group, mean, na.rm=TRUE),
    sd_by_group=tapply(df$EV_rel, df$Group, sd, na.rm=TRUE),
    p=if (!is.null(tt)) tt$p.value else NA_real_,
    d=d
  )
}

# RL parameter group diffs
rl_rows <- list()
if (!is.null(df_params) && "Group" %in% names(df_params)) {
  for (p in c("alpha_pos","alpha_neg","beta","kappa")) {
    if (p %in% names(df_params)) {
      tt <- safe_ttest(df_params[[p]], df_params$Group)
      d  <- cohen_d(df_params[[p]], df_params$Group)
      rl_rows[[p]] <- list(
        var=p,
        mean_by_group=tapply(df_params[[p]], df_params$Group, mean, na.rm=TRUE),
        sd_by_group=tapply(df_params[[p]], df_params$Group, sd, na.rm=TRUE),
        p=if (!is.null(tt)) tt$p.value else NA_real_,
        d=d
      )
    }
  }
}

# Posterior quick summary (if structure is list of draws)
post_summary_txt <- ""
if (!is.null(posterior)) {
  # Keep it lightweight: show names and dims only
  nm <- names(posterior)
  dims <- vapply(posterior, function(x) paste(dim(x), collapse="x"), character(1))
  post_summary_txt <- paste(sprintf("%s : %s", nm, dims), collapse="\n")
}

# ---------- write HTML ----------
out_html <- file.path(OUT, "TESTMODE_report.html")

add <- function(lines, x="") c(lines, x)

html <- character(0)
html <- add(html, "<!doctype html>")
html <- add(html, "<html><head><meta charset='utf-8'>")
html <- add(html, "<title>TESTMODE Report</title>")
html <- add(html, "<style>
body{font-family:Arial, sans-serif; margin:24px; line-height:1.4;}
h1,h2{margin:0.4em 0;}
code,pre{background:#f6f6f6; padding:8px; border-radius:8px;}
table{border-collapse:collapse; width:100%; margin:12px 0;}
th,td{border:1px solid #ddd; padding:8px; text-align:left;}
th{background:#f0f0f0;}
.small{color:#666; font-size:0.9em;}
img{max-width:100%; height:auto; border:1px solid #eee; border-radius:8px; margin:10px 0;}
</style>")
html <- add(html, "</head><body>")

html <- add(html, paste0("<h1>HRV Biofeedback - TESTMODE Report</h1>"))
html <- add(html, paste0("<div class='small'>Generated: ", html_escape(now_str), "</div>"))
html <- add(html, "<hr>")

# Overview
html <- add(html, "<h2>Overview</h2>")
html <- add(html, "<ul>")
html <- add(html, paste0("<li>Project root: <code>", html_escape(ROOT), "</code></li>"))
html <- add(html, paste0("<li>Participants rows: <code>", html_escape(n_part), "</code></li>"))
html <- add(html, paste0("<li>Trials rows: <code>", html_escape(n_trials), "</code></li>"))
html <- add(html, paste0("<li>RL parameters file: <code>", html_escape(ifelse(file.exists(params_path), "FOUND", "MISSING")), "</code></li>"))
html <- add(html, paste0("<li>Posterior extracted file: <code>", html_escape(ifelse(file.exists(post_path), "FOUND", "MISSING")), "</code></li>"))
html <- add(html, "</ul>")

# Group counts
if (!is.null(df) && "Group" %in% names(df)) {
  html <- add(html, "<h2>Group counts</h2>")
  html <- add(html, "<table><tr><th>Group</th><th>N</th></tr>")
  for (g in names(sec_blocks$counts)) {
    html <- add(html, paste0("<tr><td>", html_escape(g), "</td><td>", html_escape(sec_blocks$counts[[g]]), "</td></tr>"))
  }
  html <- add(html, "</table>")
}

# Baseline balance
if (length(baseline_rows) > 0) {
  html <- add(html, "<h2>Baseline balance (quick checks)</h2>")
  html <- add(html, "<table><tr><th>Variable</th><th>N</th><th>Mean (Group1)</th><th>Mean (Group2)</th><th>t-test p</th><th>Cohen's d</th></tr>")
  for (v in names(baseline_rows)) {
    r <- baseline_rows[[v]]
    html <- add(html, paste0("<tr><td>", html_escape(r$var),
                             "</td><td>", html_escape(r$n),
                             "</td><td>", html_escape(fmt_num(r$mean1)),
                             "</td><td>", html_escape(fmt_num(r$mean2)),
                             "</td><td>", html_escape(fmt_num(r$p, 4)),
                             "</td><td>", html_escape(fmt_num(r$d)),
                             "</td></tr>"))
  }
  html <- add(html, "</table>")
  html <- add(html, "<div class='small'>Group1/Group2 correspond to the factor level order in the CSV.</div>")
}

# Manipulation check
if (!is.null(manip_row)) {
  html <- add(html, "<h2>Manipulation check</h2>")
  html <- add(html, "<p><b>delta_logRMSSD</b> between-group comparison.</p>")
  html <- add(html, "<table><tr><th>Group</th><th>Mean</th><th>SD</th></tr>")
  for (g in names(manip_row$mean_by_group)) {
    html <- add(html, paste0("<tr><td>", html_escape(g),
                             "</td><td>", html_escape(fmt_num(manip_row$mean_by_group[[g]])),
                             "</td><td>", html_escape(fmt_num(manip_row$sd_by_group[[g]])),
                             "</td></tr>"))
  }
  html <- add(html, "</table>")
  html <- add(html, paste0("<p>t-test p = <code>", html_escape(fmt_num(manip_row$p, 6)), "</code> ; Cohen's d = <code>", html_escape(fmt_num(manip_row$d)), "</code></p>"))
}

# H1
if (!is.null(h1_row)) {
  html <- add(html, "<h2>H1: Performance (EV_rel)</h2>")
  html <- add(html, "<table><tr><th>Group</th><th>Mean</th><th>SD</th></tr>")
  for (g in names(h1_row$mean_by_group)) {
    html <- add(html, paste0("<tr><td>", html_escape(g),
                             "</td><td>", html_escape(fmt_num(h1_row$mean_by_group[[g]])),
                             "</td><td>", html_escape(fmt_num(h1_row$sd_by_group[[g]])),
                             "</td></tr>"))
  }
  html <- add(html, "</table>")
  html <- add(html, paste0("<p>t-test p = <code>", html_escape(fmt_num(h1_row$p, 6)), "</code> ; Cohen's d = <code>", html_escape(fmt_num(h1_row$d)), "</code></p>"))
}

# RL params
if (length(rl_rows) > 0) {
  html <- add(html, "<h2>H3: RL parameters (from df_parameters_testmode.csv)</h2>")
  html <- add(html, "<table><tr><th>Parameter</th><th>Group</th><th>Mean</th><th>SD</th><th>t-test p</th><th>Cohen's d</th></tr>")
  for (p in names(rl_rows)) {
    r <- rl_rows[[p]]
    # show one row per group, repeat p and stats
    grps <- names(r$mean_by_group)
    for (i in seq_along(grps)) {
      g <- grps[i]
      html <- add(html, paste0("<tr><td>", html_escape(p),
                               "</td><td>", html_escape(g),
                               "</td><td>", html_escape(fmt_num(r$mean_by_group[[g]])),
                               "</td><td>", html_escape(fmt_num(r$sd_by_group[[g]])),
                               "</td><td>", if (i==1) html_escape(fmt_num(r$p, 6)) else "",
                               "</td><td>", if (i==1) html_escape(fmt_num(r$d)) else "",
                               "</td></tr>"))
    }
  }
  html <- add(html, "</table>")
}

# Trial-level model
if (nchar(trial_model_txt) > 0) {
  html <- add(html, "<h2>H5: Trial-level coupling (quick linear model)</h2>")
  html <- add(html, "<pre>")
  html <- add(html, html_escape(trial_model_txt))
  html <- add(html, "</pre>")
} else {
  html <- add(html, "<h2>H5: Trial-level coupling</h2>")
  html <- add(html, "<div class='small'>Skipped (required trial-level columns not found, or model failed).</div>")
}

# Posterior summary
if (nchar(post_summary_txt) > 0) {
  html <- add(html, "<h2>Posterior extracted (structure)</h2>")
  html <- add(html, "<pre>")
  html <- add(html, html_escape(post_summary_txt))
  html <- add(html, "</pre>")
}

# Figures
if (length(figs) > 0) {
  html <- add(html, "<h2>Figures</h2>")
  for (f in figs) {
    html <- add(html, paste0("<div><img src='", html_escape(f), "' alt='", html_escape(f), "'></div>"))
  }
} else {
  html <- add(html, "<h2>Figures</h2>")
  html <- add(html, "<div class='small'>No figures generated (missing inputs).</div>")
}

# Session info
html <- add(html, "<h2>Session info</h2>")
html <- add(html, "<pre>")
html <- add(html, html_escape(paste(capture.output(sessionInfo()), collapse="\n")))
html <- add(html, "</pre>")

html <- add(html, "<hr>")
html <- add(html, "<div class='small'>Note: This is a lightweight report meant to run even on minimal R setups. For the full manuscript-style report, use RMarkdown/Quarto if available.</div>")
html <- add(html, "</body></html>")

writeLines(html, out_html)
message("Report written: ", out_html)
