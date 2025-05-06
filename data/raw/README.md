---
editor_options: 
  markdown: 
    wrap: 72
---

# Raw Data

This directory contains information about the starting-point data used
in this study. These data were derived from ActiGraph GT3X+
accelerometer data recordings collected in the ActiveBrains
(NCT02295072) and the ACTIBATE (NCT02365129) studies. Accelerometers
were configured as follows:

-   **Sampling frequency:** 100 Hz

-   **Idle Sleep Mode:** deactivated

-   **Recording duration:** 7 day, 6 complete nights

-   **Body attachment sites:** right hip and non-dominant wrist

## GGIR Output Directories (Not Included)

The following directories contain the output of the GGIR R package
applied to wrist-worn accelerometer data, guided by participant-reported
sleep diaries:

The following directories contain the output of the GGIR R package
applied to wrist- and hip-worn accelerometer data, guided by
participant-reported sleep diaries:

-   `output_actibateLOGwrist/`: Contains milestone and result files from
    GGIR applied to **ACTIBATE** `.gt3x` files collected from the
    **wrist**. Sleep period time was detected using the **van Hees
    (2015)** algorithm for sustained inactivity bouts, guided by sleep
    diaries.
-   `output_activebrainsLOGwrist/`: Contains milestone and result files
    from GGIR applied to **ActiveBrains** `.gt3x` files collected from
    the **wrist**. Sleep period time was detected using the **van Hees
    (2015)** algorithm for sustained inactivity bouts, guided by sleep
    diaries.
-   `output_actibateHip/`: Contains milestone and result files from GGIR
    **parts 1 and 2** applied to **ACTIBATE** `.gt3x` files collected
    from the **hip**.
-   `output_activebrainsHip/`: Contains milestone and result files from
    GGIR **parts 1 and 2** applied to **ActiveBrains** `.gt3x` files
    collected from the **hip**.

These directories are **not included in this repository** due to their
size and data sharing restrictions. However, they serve as the
**starting data inputs** for the current analysis and are therefore
considered the "raw data" for this project.

We are in the process of setting up a public data repository where these
files will be made available. A link will be added here once available.

## Configuration Files

The GGIR configuration files used to generate the above outputs are
included in the `data/raw/` directory:

-   `config_LOGwrist.csv`: used in combination with mode = 1:4 to derive
    sleep period time window estimates that served as reference in the
    analyses.

-   `config_hip_GGIR parts 1 and 2.csv`: used in combination with mode =
    1:2 to derive the starting-point hip accelerometer metrics (i.e.,
    ENMO and angles in the x, y, and z axes) to be used in the
    optimization of the algorithms.

These configuration files document the GGIR parameters and processing
settings used and are provided to support reproducibility.

## Summary

-   The GGIR output folders serve as the raw data for this study.
-   The original raw accelerometer recordings (e.g., `.gt3x` files) and
    the GGIR output folders are not included in this repository.
-   The processed summary reference file used for SPT window evaluation
    is found in `data/processed/` and was derived using the script
    available at `scripts/generate_reference_spt_window.R`.
