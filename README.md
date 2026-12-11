# Multivariate Anomaly Detection

Anomaly detection on the Waveform dataset combining univariate and multivariate methods: IQR, Grubbs test, Mahalanobis distance, Local Outlier Factor (LOF) and clustering-based approaches.

Academic project developed for the anomaly detection module of the Master's in Data Science and Computer Engineering (Universidad de Granada).

> The analysis code is not published in this repository. The report and figures document the methodology and results.

---

## Table of contents

- [Overview](#overview)
- [Dataset](#dataset)
- [Methodology](#methodology)
- [Detection methods](#detection-methods)
- [Results](#results)
- [Main findings](#main-findings)
- [Repository structure](#repository-structure)
- [Technologies](#technologies)
- [Future improvements](#future-improvements)
- [Author](#author)

---

## Overview

The project explores anomaly detection on a multivariate dataset, comparing univariate statistical tests with distance- and density-based methods. The aim is to identify anomalous observations and understand how they behave across variables.

Main components:

- Data preprocessing and exploratory analysis
- Univariate outlier detection with IQR
- Statistical hypothesis testing and normality analysis
- Multivariate anomaly detection with Mahalanobis distance
- Density-based detection with LOF
- Clustering-based methods
- Analysis of pure multivariate outliers

---

## Dataset

The project uses the Waveform dataset, a synthetic benchmark commonly used for pattern recognition and statistical analysis.

Dataset characteristics:

- Multiple numerical variables
- Synthetic Gaussian noise
- Complex multivariate relationships
- Presence of anomalous observations

The dataset is used to detect univariate outliers, analyse multivariate anomalies, compare statistical and distance-based methods, and study pure multivariate outliers.

---

## Methodology

1. Data preprocessing
2. Univariate outlier detection with IQR
3. Statistical hypothesis testing (Grubbs)
4. Normality analysis
5. Multivariate anomaly detection
6. Mahalanobis distance analysis
7. LOF-based anomaly detection
8. Clustering-based analysis
9. Analysis of pure multivariate outliers

### Statistical analysis

- Boxplot-based outlier detection
- Gaussian distribution analysis
- QQ plot analysis
- Distance-based anomaly scoring
- Density-based local anomaly detection
- Multivariate statistical interpretation

---

## Detection methods

### Univariate

- IQR-based outlier detection
- Grubbs hypothesis testing
- Graphical statistical analysis

### Multivariate

- Mahalanobis distance
- Local Outlier Factor (LOF)
- Clustering-based anomaly detection

The project also studies **pure multivariate anomalies**: observations that are not extreme in any single variable but become anomalous when the joint structure of the variables is considered.

---

## Results

### IQR-based outlier detection

![IQR outliers](images/iqr_outliers.png)

### Global boxplot analysis

![Global boxplot](images/global_boxplot_outliers.png)

### Mahalanobis QQ plot

![Mahalanobis QQ plot](images/mahalanobis_qqplot.png)

### LOF-based anomaly detection

![LOF scores](images/lof_scores.png)

---

## Main findings

- The dataset contains many univariate anomalies, likely produced by the synthetic Gaussian noise.
- Several observations are anomalous in multiple variables at once.
- Statistical methods depend strongly on normality assumptions.
- Pure multivariate outliers are identified even though they are not extreme in individual variables.
- LOF and Mahalanobis distance provide complementary perspectives.
- Biplot visualisation is less informative because of the dimensionality and density of the data.

---

## Repository structure

```text
.
├── README.md    Project overview (this file)
├── images/      Figures from the anomaly detection analysis
└── report/      Full project report
```

---

## Technologies

- R
- ggplot2
- outliers
- stats
- cluster
- factoextra
- MVN

---

## Future improvements

- Isolation Forest
- One-Class SVM
- Correlation matrix analysis
- Dimensionality reduction techniques
- Deep learning approaches to anomaly detection
- Comparative benchmarking across methods

---

## Author

**Ana Fuentes Rodríguez**
BSc in Physics | MSc in Data Science and Computer Engineering
