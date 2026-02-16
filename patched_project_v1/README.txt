patched_project_v2 (TESTMODE)

What this is:
- A cleaned, reproducible folder layout for your HRV+RL project using the provided TESTMODE CSVs.
- It avoids the "00_SETUP.R overwrites my data" problem and adds Section 9.6 + Section 10 utilities.

Folder layout:
- data/                        input CSVs (participants_testmode.csv, trials_testmode.csv)
- outputs_testmode/            generated outputs (posterior_extracted.rds, df_parameters_testmode.csv, logs/)
- Section 8/                  your Section 8 analysis scripts + safe wrappers
- Section 9/                  Stan RL model + fit + PPC + recovery + model comparison
- Section 10/                 QC / blinding / prereg / adherence / safety helpers
- RUN_ALL_TESTMODE.R           one-command runner (toggles at the top)
- 00_SETUP_clean.R             paths + rstan settings only

Important:
- Report builder (TESTMODE_make_report.R) is still NOT included. 04_MAKE_REPORT.R will fail until you add it.
- Some Section 10 tools require real study columns (e.g., RT, Choice) not present in the TESTMODE trials file.

How to run:
1) Set R working directory to this folder.
2) source("RUN_ALL_TESTMODE.R")
