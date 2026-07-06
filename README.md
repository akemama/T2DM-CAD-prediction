[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.21217302.svg)](https://doi.org/10.5281/zenodo.21217302)# R code for: Cystatin C outperforms TyG index and traditional lipid ratios in predicting multi-vessel coronary disease in type 2 diabetes.

**Authors:** Cuijun Pang, Xuemei Zhou, et al.

**Corresponding author:** Cuijun Pang (pangcuijun@example.com)

**Journal:** PeerJ (submitted)

---

## Overview

This repository contains all R scripts used for data cleaning, statistical analysis, and figure generation in the above manuscript.

## File descriptions

- `01_data_cleaning.R` - Reads raw Excel data, performs data cleaning, calculates TyG index, TG/HDL-C, non-HDL-C, TyG-BMI, and creates analysis dataset.
- `02_baseline_table.R` - Generates baseline characteristics table (Table 1).
- `03_regression_analysis.R` - Runs univariate and multivariate logistic regression (Tables 2-3).
- `04_roc_analysis.R` - Performs ROC curve analysis, AUC comparison with DeLong test, and generates Figure 1 (Tables 4).
- `05_subgroup_analysis.R` - Conducts age and gender subgroup analyses (Tables 5-6, Figures 2-3).
- `06_cost_analysis.R` - (If applicable) Analyzes hospitalization costs and dose-response relationship.
- `functions.R` - Custom helper functions used across multiple scripts.

## Required R packages

Run the following command to install all required packages:

```r
install.packages(c("readxl", "dplyr", "pROC", "tableone", "ggplot2", "openxlsx"))
```

## Data availability

The raw data are not publicly available due to patient privacy restrictions. A synthetic (simulated) dataset is provided in the `data/` folder for demonstration purposes. The cleaned analysis dataset (`data_clean.rds`) used in this study is available from the corresponding author upon reasonable request.

## Instructions for use

1. Clone this repository or download the ZIP file.
2. Open RStudio and set the working directory to the project folder.
3. Run scripts in numerical order (01 to 06).
4. All outputs (tables and figures) will be saved to the `output/` folder.

## Reproducibility

- R version 4.0 or higher is recommended.
- Results should be reproducible on any machine with the required packages installed.

## License

This code is distributed under the MIT License. Feel free to use and modify with proper attribution.
