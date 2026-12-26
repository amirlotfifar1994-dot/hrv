# HRV Biofeedback × Adaptive Decision-Making (RCT Protocol)

This repository contains **(A)** the *protocol manuscript* (Word) and **(B)** a *reproducible TESTMODE analysis pipeline* (R + Stan) plus **(C)** an optional **static dashboard** for sharing simulated/test-mode outputs.

## A) Manuscript (protocol)
- `manuscript/HRV_protocol_v1.docx`

## B) Analysis code (TESTMODE)
All analysis code is in:
- `patched_project_v1/`

### Quick run (R)
1. Open R / RStudio
2. Set working directory to `patched_project_v1/`
3. Run:

```r
source("RUN_ALL_TESTMODE.R")
```

**Inputs (simulated/test-mode):**
- `patched_project_v1/data/participants_testmode.csv`
- `patched_project_v1/data/trials_testmode.csv`

**Outputs (generated):**
- `patched_project_v1/outputs_testmode/`

## C) Static dashboard (GitHub Pages)
The static dashboard is located in:
- `docs/`

### Publish dashboard via GitHub Pages
1. Push this repo to GitHub.
2. Go to **Settings → Pages**.
3. Select **Deploy from a branch**.
4. Branch: `main` (or `master`), Folder: `/docs`.

**Important:** The dashboard is explicitly labeled **TEST MODE / SIMULATED DATA** and is **not** human-participant RCT results.

## Repository intent
This is a protocol and analysis plan (pre-registration: https://osf.io/ahuck/; no data collected yet; see the RCT repository `protocol/Protocol_Notes_2026-12.md` for known differences). Any numbers shown in the dashboard are for **pipeline validation using simulated/test-mode data**.
