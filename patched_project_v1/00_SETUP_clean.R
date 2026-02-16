# 00_SETUP_clean.R
# Clean, cross-platform setup (no surprise data overwrite)
ROOT <- normalizePath(getwd())
SEC8 <- file.path(ROOT, "Section 8")
SEC9 <- file.path(ROOT, "Section 9")
OUT  <- file.path(ROOT, "outputs_testmode")
DATA <- file.path(ROOT, "data")

dir.create(DATA, showWarnings = FALSE)
dir.create(OUT,  showWarnings = FALSE)

# Safe tempdir (Windows-friendly, but doesn't break Linux/macOS)
tmp_base <- if (.Platform$OS.type == "windows") "C:/temp_rstan" else tempdir()
dir.create(tmp_base, showWarnings = FALSE, recursive = TRUE)
Sys.setenv(TMPDIR = tmp_base, TEMP = tmp_base, TMP = tmp_base)

suppressPackageStartupMessages(library(rstan))
rstan::rstan_options(auto_write = TRUE)
options(mc.cores = max(1, parallel::detectCores() - 1))

message("ROOT: ", ROOT)
message("SEC8: ", SEC8)
message("SEC9: ", SEC9)
message("DATA: ", DATA)
message("OUT : ", OUT)
