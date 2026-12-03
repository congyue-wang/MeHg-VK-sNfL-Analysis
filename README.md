# MeHg-VK-sNfL-Analysis
# R Code for: Modifying effects of dietary vitamin K intake on associations between methylmercury exposure and serum neurofilament light chain in US adults

## 📌 Overview
This repository contains the reproducible R code for the cross-sectional analysis of NHANES 2013–2014 data. The study examines whether dietary vitamin K intake modifies the association between blood methylmercury (MeHg) exposure and serum neurofilament light chain (sNfL) in U.S. adults. 

The code generates all main-text figures (Figure 1–3) and supplementary figures/tables (Figures S1–S7; Tables S1–S3) reported in the manuscript.

## 📊 Data Availability
The raw data used in this study are publicly available from the National Health and Nutrition Examination Survey (NHANES) 2013–2014 cycle. 
*   Data can be downloaded from the CDC website: [https://www.cdc.gov/nchs/nhanes/continuousnhanes/default.aspx?BeginYear=2013](https://www.cdc.gov/nchs/nhanes/continuousnhanes/default.aspx?BeginYear=2013)
*   The analytic dataset is not included in this repository due to NHANES data use guidelines, but it can be exactly reconstructed using the downloaded raw `.xpt` files and the provided R script.

## ⚙️ Requirements & Dependencies
The analysis was performed using **R version 4.4.2**. 
The following R packages are required:
*   `readxl`, `readr`, `dplyr`, `tidyr`
*   `ggplot2`, `patchwork`, `ggtext`, `reshape2`, `scales`
*   `rms`, `survey`, `sandwich`, `lmtest`, `quantreg`

You can install them using:
```R
install.packages(c("readxl", "readr", "dplyr", "tidyr", "ggplot2", "patchwork", "ggtext", "reshape2", "scales", "rms", "survey", "sandwich", "lmtest", "quantreg"))
