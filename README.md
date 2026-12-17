# Rare diseases: health care coordination and clinical management

This repository contains the R script and prepared input datasets used to analyse and visualise literature-review data on health care coordination (HCC) and clinical management (CM) in rare diseases.

## Repository structure

```text
p_rare_diseases_hcc_cm/
├── README.md
├── code/
│   └── rd_cm_hcc_article_review.R
└── rawdata/
    └── percentage_of_articles/
        ├── clinical_management/       # 11 Excel files
        └── health_care_coordination/   # 21 Excel files
```

## Input data and outputs

The 32 Excel (.xlsx) files contain prepared literature-review data, including article counts, percentages, study characteristics and tool categories. The R script generates bar charts, geographical maps, Venn diagrams and UpSet plots, saved as PNG files in `figures/percentage_of_articles/`. It does not perform the original literature search or data extraction.

## Running the script

Install the required R packages:

```r
install.packages(c("readxl", "ggplot2", "dplyr", "sf", "rnaturalearth",
                   "rnaturalearthdata", "ggrepel", "stringr", "tidyr",
                   "ggVennDiagram", "janitor", "UpSetR", "purrr"))
```

Download or clone the repository. Set the R working directory to the repository root. If the script still contains an absolute `base_dir` path, replace it and the subsequent `setwd(base_dir)` line with `base_dir <- paste0(getwd(), "/")`. Then run:

```r
source("code/rd_cm_hcc_article_review.R")
```
