# Sleep Period Time Window Detection Using Hip-Worn Accelerometer Data

This repository contains the code and analysis used in the manuscript:\
**"Optimization of sleep period time detection algorithms for hip
accelerometer data."**.

## Overview

We evaluated and optimized two algorithms from the GGIR R
package—**HDCZA** and **HorAngle**—to detect sleep period time windows
(SPT-window) using **hip-worn** accelerometer data.

The reference for evaluation was SPT windows detected from
**wrist-worn** accelerometers, guided by participant-reported sleep
onset and wake-up times.

This repository provides code, processing workflows, and analysis
outputs to ensure transparency and reproducibility.

## Repository Structure

-   `data/`: Contains folders for processed data and a README explaining
    raw data restrictions.
-   `scripts/`: R scripts for running GGIR and evaluating results.
-   `results/`: Figures and tables generated from the analysis.
-   `paper/`: R markdown file with the manuscript contents.

## Data Access

Raw accelerometer data is **not included** in this repository due to
current data sharing constraints. However:

-   We are in the process of setting up a **public data repository**
    that will host the raw accelerometer files used in this study.
-   Once available, a link to the dataset will be added here.

In the meantime: 

-   The `data/raw/` directory contains a placeholder
`README.md` explaining the data access policy. 
-   The `data/processed/` folder includes intermediate files and data 
summaries sufficient to reproduce the results from the analysis stage onward.

## Dependencies

Install required packages using the provided environment file:

`scripts/install_packages.R`

## Reproducibility

-   All analyses use fixed random seeds where applicable.

-   File paths are relative and compatible with cross-platform
    environments.

-   Main script to run the optimization: `scripts/nested_bayesian_optimization.R`

-   Manuscript tables and figures derived from: 

    -   `scripts/tab_quintiles_confusion.R`

    -   `scripts/tab_nights_by_error.R`

    -   `scripts/tab_lmm confounders.R`

    -   `scripts/fig_bland_altman.R`

    -   `scripts/fig_nights_examples.R`

    -   `scripts/fig_optimization.R`

## Figures and Tables

Figures and statistical results presented in the manuscript
are saved in the `results/` directory.

## License

This project is licensed under the MIT License.

## Citation

If you use this code or analysis, please cite our manuscript:

*Citation information will be added here upon publication.*
