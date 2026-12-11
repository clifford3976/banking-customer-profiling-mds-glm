# Banking Customer Profiling and Balance Prediction — MDS & GLM

![R](https://img.shields.io/badge/R-276DC3?logo=r&logoColor=white)
![Statistics](https://img.shields.io/badge/Statistics-Multivariate%20Analysis-blue)
![MDS](https://img.shields.io/badge/Dimensionality%20Reduction-MDS-orange)
![GLM](https://img.shields.io/badge/Predictive%20Modeling-Gamma%20GLM-success)
![CIMAT](https://img.shields.io/badge/Institution-CIMAT-darkblue)

## Overview

This project investigates banking customer behavior through multivariate statistical analysis, dimensionality reduction, customer profiling, and predictive modeling.

Developed as a final project for the Multivariate Statistics course of the Master's degree in Statistical Computing at CIMAT, the study evaluates whether a low-dimensional representation of banking customers can preserve relevant financial information and provide predictive performance comparable to models based on original variables.

## Objectives

- Analyze heterogeneous banking customer data.
- Construct a dissimilarity matrix using Gower distance.
- Apply Multidimensional Scaling (MDS) to reduce dimensionality.
- Identify and characterize customer profiles.
- Predict total customer balance using Gamma Generalized Linear Models (GLMs).
- Compare conventional and MDS-based predictive models.
- Evaluate predictive performance across customer segments.

## Dataset

The original dataset contains:

| Indicator | Value |
|---|---:|
| Banking customers | 13,860 |
| Variables | 48 |
| Average total balance | 140,234.36 |
| Average monthly income | 29,783.77 |
| Average credit limit | 85,304.69 |
| Average active products | 2.23 |
| Average number of transactions | 53.50 |

The dataset includes numerical, categorical, and binary variables describing demographic, financial, credit, transactional, and behavioral characteristics.

The target variable is `saldo_total` (total customer balance).

**Data availability:** The original dataset is intentionally excluded from this public repository for confidentiality and data protection purposes.

## Methodology

### 1. Exploratory Data Analysis

- Data cleaning and preprocessing.
- Financial and demographic characterization.
- Analysis of balance and credit limit distributions.
- Identification of asymmetric distributions and extreme observations.

### 2. Gower Distance

Gower distance was used to measure dissimilarity between customers while simultaneously incorporating numerical, categorical, and binary variables.

This approach provides a unified representation of customer similarity for mixed-type data.

### 3. Multidimensional Scaling (MDS)

Non-metric multidimensional scaling was applied to represent customers in a three-dimensional latent space.

| Indicator | Result |
|---|---:|
| Retained dimensions | 3 |
| Stress | 0.213 |

The resulting coordinates (`Dim1`, `Dim2`, and `Dim3`) were used for exploratory visualization and predictive modeling.

### 4. Customer Profiling

Four customer profiles were defined using employment status and payroll direct deposit information:

- Employees with payroll direct deposit.
- Employees without payroll direct deposit.
- Self-employed individuals and business owners without payroll direct deposit.
- Economically inactive customers without payroll direct deposit.

![Customer profiles in the MDS space](./figures/4_Grupos.png)

### 5. Generalized Linear Models

Two predictive approaches were compared:

| Model | Explanatory Variables |
|---|---|
| Classical Gamma GLM | Original financial, demographic, and behavioral variables |
| MDS-based Gamma GLM | Three latent MDS coordinates |

Both models use a Gamma distribution with a logarithmic link function, appropriate for positive, right-skewed response variables.

## Experimental Design

- Training set: 70%.
- Testing set: 30%.
- Global and customer-segment-specific modeling.
- Minimum of 50 observations for segment-specific analysis.
- Residual diagnostics and dispersion parameter estimation.

Predictive performance was evaluated using:

- Root Mean Squared Error (RMSE).
- Mean Absolute Error (MAE).
- Coefficient of determination (R²).

## Results

### Global Model Comparison

The following results are reproduced from Table 6 of the original scientific report.

| Model | RMSE | MAE | R² |
|---|---:|---:|---:|
| Classical Gamma GLM | 106,302.69 | 65,552.08 | 0.4098 |
| MDS-based Gamma GLM | 97,639.66 | 67,266.83 | 0.4373 |

The MDS-based model achieved comparable predictive performance using only three latent coordinates, with lower RMSE and higher R², although its MAE was slightly higher.

### Model Diagnostics

| Model | Estimated Dispersion |
|---|---:|
| Classical Gamma GLM | 0.3720 |
| MDS-based Gamma GLM | 0.4333 |

Both models showed limitations when representing customers with extreme financial behavior.

### Customer Segment Analysis

The following R² values are reproduced from Table 7 of the original report.

| Customer Profile | Classical GLM | MDS-based GLM |
|---|---:|---:|
| Employees with payroll | 0.2752 | 0.3904 |
| Employees without payroll | 0.2762 | 0.3967 |
| Self-employed / Business owners | 0.3850 | 0.3884 |
| Economically inactive customers | 0.3802 | 0.1904 |

The results indicate that the effectiveness of dimensionality reduction varies across customer profiles.

## Key Findings

- Gower distance enables customer similarity analysis using mixed-type variables.
- MDS provides a compact representation of complex banking customer characteristics.
- Three latent dimensions retain relevant information for total balance prediction.
- MDS-based models achieve predictive performance comparable to conventional Gamma GLMs.
- Dimensionality reduction does not consistently improve predictive accuracy across all customer segments.
- Customer-specific modeling strategies may provide a more appropriate approach than a single global model.

## Repository Structure

    banking-customer-profiling-mds-glm/
    ├── scripts/
    │   ├── GLM_MDS.R
    │   ├── MDS_Clientes.R
    │   └── Proyecto_EM_MDS_GLM_limpio.R
    ├── figures/
    ├── results/
    ├── docs/
    │   ├── ReporteProyectoFinal.pdf
    │   └── Presentacion_MDS_clientes_bancarios.pptx
    ├── Proyecto final.Rproj
    └── README.md

## Technologies and Libraries

- R
- RStudio
- tidyverse
- cluster
- smacof
- plotly
- viridisLite
- car
- lmtest
- broom

## Documentation

- [Scientific Report](./docs/ReporteProyectoFinal.pdf)
- [Project Presentation](./docs/Presentacion_MDS_clientes_bancarios.pptx)
- [R Scripts](./scripts)
- [Statistical Visualizations](./figures)
- [Analysis Results](./results)

## Limitations and Reproducibility

- The original banking dataset is not publicly distributed.
- Full computational reproduction requires authorized access to the original data.
- The numerical results presented above follow Tables 6 and 7 of the original report, which contain discrepancies with some values in the accompanying narrative.
- The reported predictive performance should be interpreted within the original experimental design and does not establish generalization to external banking populations.

## Authors

- **Clifford Jeffrey Millien**
- **Alexis Zhaid Carrillo García**

Master's Degree in Statistical Computing  
Center for Research in Mathematics (CIMAT)  
Monterrey, Mexico

June 2026

---

*Final academic project — Multivariate Statistics.*
