# Survival Analysis of the Cox Proportional Hazards Model Using Maximum Likelihood and Firth's Penalized Likelihood Estimation

## Overview

This repository contains the R code developed for my undergraduate thesis.

The study compares **Maximum Likelihood Estimation (MLE)** and **Firth's Penalized Likelihood** in the Cox Proportional Hazards Model to analyze patient survival and identify prognostic factors influencing survival outcomes.

---

## Research Objectives

- Analyze patient survival using the Cox Proportional Hazards Model.
- Compare Maximum Likelihood Estimation (MLE) and Firth's Penalized Likelihood.
- Identify significant prognostic factors associated with survival.
- Evaluate the performance of both estimation methods.

---

## Dataset

The analysis was conducted using the Lung Cancer Diagnosis and Treatment Dataset with Geno- and Phenotypical Characteristics of the Patient by Ríos-Sánchez et al. (2024).

Original dataset: 1,243 patients
Study population: Non-Small Cell Lung Cancer (NSCLC)
Histology included:
- Adenocarcinoma
- Squamous Cell Carcinoma
- Large Cell Carcinoma

Variables analyzed:

- Age Group
- Gender
- Smoking Status
- Cancer Stage
- Histology
- Comorbidity Status
- Survival Time
- Survival Status

> **Note:** The dataset is **not included** in this repository due to licensing and privacy restrictions. The data were obtained through a formal request to the original authors.

---

## Methodology

The analysis consists of the following stages:

1. Data Collection & Preprocessing
2. Exploratory Data Analysis (EDA)
3. Kaplan–Meier Survival Analysis & Log-rank Test
4. Proportional Hazards Assumption Testing
5. Cox Proportional Hazards Modeling (MLE & Firth's Penalized Likelihood)
6. Model Evaluation (AIC, Calibration Slope & C-index)
7. Hazard Ratio Interpretation

---

## Tools
**Software Used**
- Microsoft Excel
- RStudio
  
**Programming Language**
- R

**Packages**
- survival
- coxphf
- survminer
- dplyr
- ggplot2

---

## Reference

Ríos-Sánchez, B., Vigueras, G., García, A., Gómez-Bravo, D., Menasalvas, E., Torrente, M., Parejo, C., Aisopos, F., Vogiatzis, D., Purohit, D., Provencio, M., Vidal, M.-E., & Rodríguez-González, A. (2024). *A Lung Cancer Diagnosis and Treatment Dataset With Geno- and Phenotypical Characteristics of the Patient*. **Data in Brief, 57**, 111167. https://doi.org/10.1016/j.dib.2024.111167

---
