# Workforce Productivity Analytics

## Problem Statement 13 – Business Analytics in R

An interactive workforce productivity analytics dashboard developed using R and Shiny. The application uses a synthetic employee dataset to explore productivity patterns, analyze potential productivity factors, apply regression and machine learning models, and provide interactive productivity predictions.

## Features

- **Overview Dashboard:** Displays total employees, average productivity score, excellent performers and average training hours.
- **Exploratory Data Analysis:** Interactive scatter plots, box plots, histograms and bar charts.
- **Correlation Analysis:** Visualizes relationships between numeric workforce variables.
- **Linear Regression:** Analyzes and predicts productivity scores with model summaries, coefficient visualization, residual analysis and actual-versus-predicted plots.
- **Logistic Regression:** Classifies high performers and displays a confusion matrix and accuracy.
- **Random Forest Analysis:** Displays feature importance, out-of-bag metrics and model error visualization.
- **Interactive Prediction:** Estimates employee productivity using user-provided parameters and generates recommendations.
- **Dataset Explorer:** Provides an interactive table of the generated workforce data.

## Dataset

The project generates a synthetic dataset containing 300 employee records across five departments:

- Engineering
- Sales
- HR
- Finance
- Marketing

The dataset includes employee attributes such as experience, training hours, work-life balance, salary band, manager score, team size, overtime hours, remote working days, productivity scores and performance ratings.

## Technologies Used

- R
- Shiny
- shinydashboard
- ggplot2
- dplyr
- corrplot
- randomForest
- Plotly
- DT
- shinythemes
- scales
- tidyr

## Machine Learning Models

- Linear Regression
- Logistic Regression
- Random Forest Regression

## How to Run

1. Install R from https://cran.r-project.org/.
2. Install RStudio from https://posit.co/download/rstudio-desktop/.
3. Open the `workforce_productivity_analytics.R` script in RStudio.
4. Install the required packages if they are not already installed.
5. Run the script.

The Shiny application will launch in your browser.

## Installation of Packages

Run the following command in the R console:

```r
install.packages(c(
  "shiny",
  "shinydashboard",
  "ggplot2",
  "dplyr",
  "corrplot",
  "caret",
  "randomForest",
  "DT",
  "plotly",
  "shinythemes",
  "scales",
  "tidyr"
))
```

## Project Type

Business Analytics | Data Analytics | Machine Learning | R Shiny

## Dashboard Screenshots

### Overview Dashboard
![Overview Dashboard](outputs/overview.png)

### Exploratory Data Analysis
![EDA](outputs/eda.png)

### Correlation Matrix
![Correlation Matrix](outputs/correlation.png)

### Regression Analysis
![Regression Analysis](outputs/regression.png)

### Random Forest Feature Importance
![Feature Importance](outputs/feature_importance.png)

### Productivity Prediction
![Prediction](outputs/prediction.png)

### Dataset Explorer
![Dataset](outputs/dataset.png)

## Note

This project uses synthetically generated employee data for analytical and demonstration purposes. Model results are based on this generated dataset and are not validated using real organizational workforce data.
