# DIG Trial Interactive Shiny Dashboard

## Project Overview

This interactive Shiny dashboard was developed for Assignment 5 of HDS5105 – Statistical Computing for Biomedical Data, MSc Health Data Science, University of Galway.

The application enables users to explore demographic characteristics, clinical measurements, treatment groups and clinical outcomes using data from 6,800 patients in the Digitalis Investigation Group (DIG) trial.

## Application Features

- **Overview:** Key patient statistics and clinical outcome summaries.
- **Demographics:** Age, sex and race distributions.
- **Clinical Characteristics:** Exploration of ejection fraction, blood pressure, heart rate and other clinical relationships.
- **Treatment Comparison:** Descriptive comparisons between Digoxin and Placebo groups.
- **Clinical Outcomes:** Hospitalization, mortality and primary endpoint summaries.
- **Data Explorer:** Interactive exploration of patient data.

The dashboard includes reactive patient filters based on treatment group, sex and age, along with reset functionality.

## Technologies Used

- R and RStudio
- Shiny
- Shinydashboard
- ggplot2
- DT
- CSS
- Git and GitHub

## Installation

Install the required R packages:

```r
install.packages(c("shiny", "shinydashboard", "ggplot2", "DT"))
```

## Running the Application

Run directly from GitHub:

```r
shiny::runGitHub(
  repo = "HDS5105-DIG-Shiny-App",
  username = "rohit-surya-ks",
  subdir = "DIG_Shiny_App"
)
```

## Live Application

[https://3vidw6-apeksha-c.shinyapps.io/dig-trial-dashboard/](https://3vidw6-apeksha-c.shinyapps.io/dig-trial-dashboard/)

## GitHub Repository

[https://github.com/rohit-surya-ks/HDS5105-DIG-Shiny-App](https://github.com/rohit-surya-ks/HDS5105-DIG-Shiny-App)

## Testing and Validation

The application was tested locally and following deployment. Testing included dashboard navigation, summary statistics, reactive filtering, reset functionality, empty patient selections and interactive data exploration.

## Contributors

- Rohit Surya Kesavan Sathish Kumar
- Apeksha Prabhakar Chavan

## Academic Purpose

This application was developed for educational and exploratory data analysis purposes. The displayed comparisons are descriptive and should not be interpreted as clinical recommendations.
