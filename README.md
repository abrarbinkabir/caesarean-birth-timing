# Supply-Driven Scheduling? Caesarean Births, Weekends and Holidays in Bangladesh

This paper tests whether the timing of planned caesarean births in Bangladesh follows the working days of doctors and hospitals. It compares births on Fridays, the weekly holiday, and around Eid with births on other days, separately for private and public facilities. The data are the last births recorded in the 2019 and 2025 Multiple Indicator Cluster Surveys.

## Structure

```
caesarean-birth-timing/
├── README.md
├── .gitignore
├── code/
│   ├── stata/
│   │   ├── 01_run_all.do          # sets folders, runs everything
│   │   ├── 02_main.do             # cleans data, runs regressions
│   │   └── 03_tables_figures.do   # builds tables and figures
│   └── r/
│       ├── 01_run_all.R           # sets folders, runs everything
│       ├── 02_main.R              # cleans data, runs regressions
│       └── 03_tables_figures.R    # builds tables and figures
├── input/
│   ├── 2019/                      # MICS 2019 files
│   └── 2025/                      # MICS 2025 files
└── output/
    ├── data/                      # cleaned data and estimates
    ├── tables/                    # LaTeX tables
    ├── figures/                   # PNG figures
    └── logs/                      # Stata and R logs
```

## Requirements

Stata 17 or later with these packages from SSC:

```stata
ssc install reghdfe
ssc install ftools
ssc install estout
ssc install ivreghdfe
ssc install ivreg2
ssc install ranktest
```

The Stata graphs use the CMU Serif font. Install the font, or change the `graph set window fontface` line in `03_tables_figures.do`.

The R version needs R 4.3 or later with these packages:

```r
install.packages(c("haven", "dplyr", "tidyr", "stringr", "fixest", "ggplot2", "knitr", "ragg"))
```

## Data

The paper uses the Bangladesh Multiple Indicator Cluster Surveys (MICS) of 2019 and 2025, available from UNICEF (https://mics.unicef.org/surveys) after registration. The survey files are not shared here. Place these SPSS files in both `input/2019/` and `input/2025/` and keep the original file names.

- `wm.sav`  women's questionnaire

Set the `root` folder at the top of `01_run_all` before running the paper's code.
