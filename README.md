# Project Overview

This repository contains the complete analysis pipeline for a research project examining how psychological characteristics influence health-related outcomes across different national contexts. Using secondary data from a large multinational COVID-19 survey, the study investigates whether intellectual humility, open-mindedness, self-control, self-esteem, and cognitive reflection predict self-rated health, protective health behaviours, and support for public health policies, and whether these relationships differ between Turkey and the United States.

The project was conducted during the IIT Kanpur RISE Summer Internship 2026.

# Objectives

The study aimed to:

Examine the relationship between multiple psychological constructs and health-related outcomes.
Compare these relationships between a developed country (United States) and a developing country (Turkey).
Test whether the measurement model was equivalent across countries before comparing structural relationships.
Identify which psychological predictors operate similarly across countries and which are context-dependent.
Data

The analyses use secondary cross-sectional data from a multinational survey conducted during the COVID-19 pandemic, originally including participants from 67 countries. For this study, the dataset was filtered to participants from Turkey and the United States.


# Analysis Workflow

The complete workflow was implemented in R and includes:

Data cleaning and preprocessing
Variable recoding and reverse scoring
Missing data imputation
Exploratory descriptive analyses
Pearson correlation analysis
Confirmatory Factor Analysis (CFA)
Measurement invariance testing (configural, metric, scalar, and strict)
Multi-group Structural Equation Modeling (SEM)
Structural path invariance testing using chi-square difference tests
Visualization

# Repository Structure
Data preparation – scripts for cleaning, recoding, and preprocessing.
Descriptive analysis – summary statistics and correlation analyses.
Measurement models – CFA and measurement invariance analyses.
Structural models – SEM and multi-group comparisons.
Outputs – figures, tables, and model summaries generated during the analyses.

# Software
R
lavaan
tidyverse
missRanger

This repository is intended for research transparency, reproducibility, and educational purposes. The scripts reproduce the analyses performed in the project but do not include the original survey data.
