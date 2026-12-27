# Predicting Baseball Pitching Velocity

An R/Quarto analysis of how well body measurements and field tests predict pitching velocity.

## Methods

- Exploratory plots and single-predictor regressions
- Multiple linear regression
- Model comparison with leave-one-out cross-validation and AICc, against a mean-only baseline
- Residual diagnostics

## Main result

The height + throwing hand + 10 m sprint model reduced cross-validated RMSE from 3.81 to 3.57 km/h (about 6%). These measurements have limited value for predicting an individual pitcher's velocity.

[Read the full report]("pitching_velocity_analysis.qmd")

## Run it

1. Install R and Quarto.
2. In R: `install.packages(c("tidyverse", "AICcmodavg", "knitr", "rmarkdown"))`
3. Put `baseball.csv` in the project folder.
4. In a terminal: `quarto render pitching_velocity_analysis.qmd`

## Data

URL Link to Dataset
https://zenodo.org/records/5796004 

Citation
Huang, J. H., Chen, S. H., & Chiu, C. H. (2022). Correlation of pitching velocity with
anthropometric measurements for adult male baseball pitchers in tryout settings. PloS one, 17(3),
e0265525. https://doi.org/10.1371/journal.pone.0265525
