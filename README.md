# STS3409-Surabaya-Climate-MLE2
Statistical Inference, GLM and Anomaly Detection of Surabaya Climate Data

## STS3409 Computational Statistics – Group Assignment 2

### Project Overview

This project develops an interactive Shiny application to investigate statistical inference, generalized linear models (GLM) and anomaly detection for historical climate indicators in Surabaya, Indonesia, extending the analysis conducted in Group Assignment 1.

### Dataset

- Location: Surabaya, Indonesia
- Source: NASA Earthdata – GLDAS
- Period: 1955–2014
- Frequency: Daily
- Observations: 21,914
- Variables: Surface temperature, solar radiation and wind speed

### Live Shiny Application

https://01a2bc9b-7593-c8c0-03e7-2bb64b4dcea4.share.connect.posit.cloud/

### Repository Structure

| **File** | **Description** |
| --- | --- |
| app.R | Main Shiny application |
| clean.data2.R | Data cleaning and preprocessing |
| inference.R | Hypothesis testing and ANOVA |
| glm_engine.R | Generalized linear modelling and regression |
| outliers.R | Outlier and anomaly detection |
| Surabaya_GLDAS_Daily_1955_2014.csv | Climate dataset |
| data_dictionary.md | Dataset variable definitions |

### Application Features

- Interactive Data Explorer
- Hypothesis testing and ANOVA
- Generalized Linear Models (GLM)
- Regression analysis and model diagnostics
- Outlier detection using Z-score, IQR and Mahalanobis distance
- Seasonal and annual climate data analysis

### Running the Application Locally

Download the repository, install the required R packages (`shiny`, `bslib`, `ggplot2`, `plotly` and `DT`), open the project folder in RStudio and run `shiny::runApp()`.
