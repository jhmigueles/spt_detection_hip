# R1 revision scripts (Scientific Reports)

Scripts for the first revision (R1) of the manuscript on detecting the SPT window
from hip-worn accelerometers. Run them from the project root (`spt_detection_hip/`).
Results are saved in `submission/Scientific Reports/r1/results/`; the results of the
original submission are not overwritten.

## How to run

1. **Optimisation** (takes 1-2 days): double click `run_01_optimisation.bat`, or run
   `Rscript "submission/Scientific Reports/r1/scripts/01_optimisation.R"` from the
   project root. Do not run it from RStudio. If it stops, run it again: it continues
   where it left off. Progress is written to `r1/results/optimisation/logs/`.
2. **Analyses**: run scripts 02 to 12 in order, e.g.
   `source("submission/Scientific Reports/r1/scripts/02_sample_flow.R")`.

Software: GGIR 3.4.0 and R 4.6.2. Package versions are recorded in `renv.lock`.

## Scripts

| Script | Reviewer comments | Manuscript | What it does |
|---|---|---|---|
| 01_optimisation.R | R2.5, R2.6a | Table S1; Figures 1-2 | Re-runs GGIR for the hip data, optimises HDCZA and HorAngle in the training set and evaluates them in the test set |
| 02_sample_flow.R | R2.1a-b, R2.6b, R3.3 | Results; Table S6 | Participants and nights kept at each step |
| 03_descriptives.R | R2.1c, R2.2 | Methods; Table S5 | Sex, age and descriptive statistics of sleep onset, wake-up time and SPT duration |
| 04_agreement.R | R2.2, R2.3, R2.8e, R3.5 | Figure 3; Table 2; Table S8; Figures S6-S7 | Bias, limits of agreement, RMSE and Bland-Altman figures |
| 05_quintiles.R | R2.4 | Tables S2-S3 | Ranking of participants (quintiles, weighted kappa) |
| 06_lmm_confounders.R | R2.1d, R2.8c, R3.4, R3.6 | Table S4 | Errors by age group, sex, day of the week and non-wear |
| 07_sensitivity_ref_filter.R | R2.6b | Table S7 | Results with and without excluding nights where the reference and the diary differed by 1 h or more |
| 08_software_versions.R | R2.6a | Methods | GGIR and R package versions |
| 09_fig_optimization_r1.R | R2.5 | Figures 1-2 | Optimisation figures |
| 10_night_flags_and_nights_needed.R | R2.8b | Tables S9-S10; Figure S8 | Exploratory: flags for nights at risk of large errors, and number of nights needed |
| 11_reference_quality.R | R2.8d, R3 | Tables S11-S13 | Exploratory: accuracy by quality of the reference, and agreement with the diary |
| 12_pre_post_sleep_rest.R | R2.8, R3 | Results; Discussion | Exploratory: rest in bed before sleep or after waking included in the hip SPT window |
| functions_r1.R | - | - | Functions shared by the scripts |
| evaluation_function_r1.R | R2.5 | - | Objective function of the optimisation |
| run_helpers_r1.R | - | - | Run 01 in parallel, with logs and resuming (no effect on the results) |

## Main changes from the original submission

- **Night dates.** GGIR sometimes gave two consecutive hip nights the same date, so some
  hip nights were matched with the wrong reference night. The R1 scripts correct the
  dates before matching (`fix_calendar_date()` in `functions_r1.R`). Only the labels
  were affected, but the optimisation was repeated because it uses the same matching.
- **Hip sleep onset and wake-up time.** The R1 scripts use the SPT window detected by
  the algorithm, and all GGIR runs use `anglethreshold = 180` so that GGIR reports
  every night with the same times.
- **Night-time hip non-wear.** Long periods without movement during sleep could be
  detected as non-wear. GGIR part 2 is re-run for all hip files with the night-time
  non-wear filter (`nonwearFiltermaxHours = 2`, `nonwearFilterWindow = c(22, 8)`).
- **Cross-validation.** The comparison of the two HDCZA search ranges was corrected,
  and each optimisation has a fixed seed. The test set is only used for the final
  evaluation.
