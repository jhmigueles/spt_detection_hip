# R1 revision scripts (Scientific Reports)

Scripts for the first revision (R1) of the manuscript on SPT-window detection from
hip-worn accelerometers. Run them from the project root (`spt_detection_hip/`).
Outputs go to `submission/Scientific Reports/r1/results/`; the results of the
original submission (`results/`, `data/processed/output_evaluation*` without `_r1`)
are not overwritten.

## How to run

1. **Optimisation** (1-2 days). From the project root:
   `Rscript "submission/Scientific Reports/r1/scripts/01_optimisation.R"`.
   Do not run it from RStudio: it starts many R processes, and GGIR working folders are
   kept in a local folder outside the synced project. Progress is written to
   `results/optimisation/logs/master.log` and one log per job. If the script stops, run
   it again: finished jobs are skipped and unfinished
   optimisations resume from their checkpoint.
2. **Analyses**: source scripts 02 to 12 in order from the project root, e.g.
   `source("submission/Scientific Reports/r1/scripts/02_sample_flow.R")`. They read the
   R1 outputs of step 1 by default (`data/processed/output_evaluation*_r1`); to rerun them
   on the outputs of the original submission, set `EVAL_DIRS` (see `functions_r1.R`).

The R1 outputs were produced with GGIR 3.4.0 in R 4.6.2.
Packages: data.table, parallel, lme4, lmerTest, irr, ggplot2, patchwork,
ParBayesianOptimization, GGIR. Package versions are recorded in `renv.lock`.

## Scripts

| Script | Reviewer comment | Manuscript | What it does |
|---|---|---|---|
| 01_optimisation.R | R2.5, R2.6a, R2.8c | Table S1; Figures 1-2 (via 09) | GGIR part 2 for all hip files with the night-time non-wear filter (`nonwearFiltermaxHours = 2`, `nonwearFilterWindow = c(22, 8)`) into `data/processed/output_hipNWF_r1`; corrected 3-fold CV of the two HDCZA search ranges (training files reloaded for each range), final optimisation of HDCZA and HorAngle in the training set, test-set evaluation (optimised HDCZA, HorAngle, default HDCZA) into `data/processed/output_evaluation*_r1`. Fixed seeds, jobs in parallel, resumable |
| 02_sample_flow.R | R2.1a-b, R2.6b, R3.3 | Results; Table S6 | nights excluded per step, nights per participant, calendar_date diagnostics |
| 03_descriptives.R | R2.1c, R2.2 | Methods; Table S5 | sex and age with denominators; descriptives of sleep onset, wake-up time and SPT duration |
| 04_agreement.R | R2.2, R2.3, R2.8e, R3.5 | Figure 3; Table 2; Table S8; Figures S6-S7 | mixed-model bias (CI, P), repeated-measures limits of agreement with bootstrap CIs, Q-Q plots, Bland-Altman figures |
| 05_quintiles.R | R2.4 | Tables S2-S3 | participant- and night-level quintile kappa with open-ended categories |
| 06_lmm_confounders.R | R2.1d, R2.8c, R3.4, R3.6 | Table S4 | covariate models of signed and absolute errors (minutes), df, n, category frequencies |
| 07_sensitivity_ref_filter.R | R2.6b | Table S7 | effect of the \|reference - diary\| < 1 h restriction |
| 08_software_versions.R | R2.6a | Methods | GGIR version of each processing stage and session info |
| 09_fig_optimization_r1.R | R2.5 | Figures 1-2 | optimisation traces of the final optimisations |
| 10_night_flags_and_nights_needed.R | R2.8b | Tables S9-S10; Figure S8 | exploratory: night-level quality flags from hip-only information (non-wear, implausible SPT, HDCZA-HorAngle disagreement) and error of participant means by number of nights |
| 11_reference_quality.R | R2.8d, R3 | Tables S11-S13 | exploratory: accuracy by reference quality (reference-diary agreement, wrist non-wear), large errors compared with the diary, agreement with the diary |
| 12_pre_post_sleep_rest.R | R2.8, R3 | Results; Discussion | exploratory: nights in which the hip SPT window includes >= 2 h of lying rest (below the optimised HorAngle threshold) before sleep onset or after waking, with wrist activity in those intervals |
| functions_r1.R | - | - | shared helpers: split, `fix_calendar_date()`, `build_merged()`, `agreement_rm()` |
| evaluation_function_r1.R | R2.5 | - | original evaluation function (objective of the optimisation) + calendar_date fix; one GGIR working folder per job so that jobs can run in parallel |
| run_helpers_r1.R | - | - | execution helpers for 01 (parallel jobs, checkpoints and resume, retries after technical GGIR failures, logs, local working folder). They control how the jobs run, not the analysis, and do not affect the results |

## Notes

**Reproducibility of 01.** Each Bayesian optimisation has its own fixed seed
(`SEED + job number`), so results do not depend on the number of cores or on the order
in which jobs finish. The final optimisations of both HDCZA search ranges run in the
training set in parallel with the CV; only the range selected by the CV (lowest
mean x SD of the validation error) is evaluated in the test set. The test set is not
used before the final evaluation.

**Part 4 truncation (found during the R1).** The hip runs use `anglethreshold = 100` and
`timethreshold = 1` so that GGIR part 4 follows the SPT window detected by the algorithm
(the guider). Sustained inactivity bouts (vanHees2015), however, only exist between
posture changes of more than 100 degrees, which are rare in hip data (sometimes only a
few per week). Because part 4 takes sleep onset and wake-up from the first and last bout
within the guider window, nights before the first (or after the last) such posture
change of a recording had a truncated sleep onset (or wake-up time), mostly the first
and last nights (about 10% of nights). All R1 scripts therefore use the algorithm's own
SPT window (`guider_onset`, `guider_wakeup`; `use_guider_times()` in `functions_r1.R`),
both in the optimisation objective and in the evaluation.
Part 4 also reports a night only if it contains at least one bout, so with
`anglethreshold = 100` the nights retained depended on chance posture changes (and on
imputed non-wear). All R1 GGIR runs therefore use `anglethreshold = 180`, recommended for
hip data: no posture change qualifies, every epoch becomes a bout, all nights are
reported and part 4 sleep onset and wake-up equal the guider.

**Night-time hip non-wear filter.** Long motionless sleep can be falsely detected as hip
non-wear, which GGIR then imputes. 01 therefore re-runs GGIR part 2 for all hip files
with `nonwearFiltermaxHours = 2` and `nonwearFilterWindow = c(22, 8)` (available since
GGIR 3.1-8; recommended for hip data) and uses these files for the optimisation and
the evaluation.

**calendar_date issue (found during the R1).** In the hip part 4 outputs, GGIR sometimes
assigns the same `calendar_date` to two consecutive nights (e.g. ID 1003, nights 1 and 2
both 2015-03-05). Merging by ID + calendar_date then pairs hip nights with the wrong
reference night and duplicates rows (546 nights in the original submission vs 501 after
the fix, with anglethreshold = 100; 663 in the final R1 analysis with anglethreshold = 180; at most 13 vs 7 nights per participant). The same merge is used inside the
optimisation objective, so 01 re-runs the optimisation with the fix. Cause: GGIR infers
each night's date from its sleep onsets, and with the settings used here (daysleeper
nights, anglethreshold = 100, timethreshold = 1) it can give a night the previous date.
Only the labels are affected. `FIX_DATES = FALSE` reproduces the merge of the original
submission.
