# Turkish Phoneme Repetition Effect — Mixed-Effects Analysis

R analysis script from a colloquium presentation investigating onset phoneme repetition in Turkish adjective-noun picture naming (Psycholinguistics/Semantics Colloquium, Heinrich Heine University Düsseldorf, Winter Term 2025/26). Slide decks and raw participant files are intentionally omitted.

## Overview
Evaluates voice-key naming latencies for critical (matching onset) versus control (mismatching onset) Turkish adjective-noun phrases across $N = 17$ participants (1,078 analyzed critical/control observations post-cleaning) using linear mixed-effects modeling.

## Key Modeling & Diagnostics
* **Data Cleaning:** Error-rate calculation prior to filtering, exclusion of invalid voice-key triggers, and factor level alignment.
* **Primary Model:** Linear mixed-effects model (`lmerTest`) with crossed random intercepts for participant and item (`Voicekey ~ category + (1 | SubjID) + (1 | item)`).
* **Distributional & Subgroup Checks:** Raincloud and LMM prediction plots, colour-adjective latency breakdowns, and Levene's test on the `red` subset.

## Repository Structure
* `phoneme_repetition_lme.R` — Cleaned R pipeline for data loading, cleaning, LMM estimation, and figure export.
* `data/` — *Excluded by default.* Place authorized, anonymized participant `.txt` files here if permitted.

## Data Privacy & Reproducibility
Participant voice-key files and stimulus materials are not published in this repository. If `data/` contains no matching files, `phoneme_repetition_lme.R` falls back to a synthetic placeholder dataset so peers can verify script execution.

## Usage
1. Create repository `turkish-phoneme-repetition-lme`.
2. Add `phoneme_repetition_lme.R` and this `README.md`.
3. Run `phoneme_repetition_lme.R` in R or RStudio with `tidyverse`, `ggdist`, `lme4`, `lmerTest`, `ggeffects`, and `car` installed.
