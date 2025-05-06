---
editor_options: 
  markdown: 
    wrap: 72
---

# Processed Data

This directory contains processed data outputs used in the analysis of this study.

## Contents

- `part4_nightsummary_sleep_full_reference.csv`:  
  This file contains a summary of the Sleep Period Time Windows (SPT-windows) 
  detected from **wrist-worn** accelerometer data, guided by 
  **participant-reported sleep onset and wake-up times**. This reference file is
  used to evaluate the performance of the SPT-window detection algorithms applied 
  to **hip-worn** accelerometer data.
  It was generated using GGIR outputs from the following two datasets:
  - `output_actibateLOGwrist/`
  - `output_activebrainsLOGwrist/`
  
- `output_optimization/`:  
  Directory containing the output from the optimization routine run with the
  script that can be found at `scripts/nested_bayesian_optimization.R`. This
  directory is not included in the repository for size and data restriction constrains.

## Reproducibility

The reference file was created using the R script: `scripts/generate_reference_spt_window.R`

The output_optimization directory is created via GGIR using the R script: `scripts/nested_bayesian_optimization.R`

## Notes

- All participant identifiers are pseudonymized.
- The reference file contains no personally identifiable information.
- It is sufficient for replicating the algorithm evaluation analyses in the main paper.
