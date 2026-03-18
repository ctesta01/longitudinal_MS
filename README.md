# Longitudinal MS Symptom Trajectories
![R](https://img.shields.io/badge/R-4.2+-blue)
![Status](https://img.shields.io/badge/status-active-success)

This repository contains a reproducible analysis pipeline for estimating how
fatigue and depression evolve over age and disease duration in multiple
sclerosis using flexible machine learning methods. The main outputs are
prediction surfaces and manuscript figures.

## Introduction

This repository contains the analysis pipeline for modeling longitudinal
trajectories of fatigue and depression in people with multiple sclerosis (MS) as
functions of chronological age and years since first symptom (YSFS). The project
uses flexible, data-adaptive prediction via the super learner, handles partially
missing items in questionnaire instruments using multiple imputation, and
quantifies uncertainty using bootstrap.

The scientific goal is to estimate and visualize how the two psychosocial
measures of fatigue and depression change over time (age and years since first
symptom, measuring disease duration):

- Fatigue is measured by the Modified Fatigue Impact Scale (MFIS)
- Depression is measured by the Center for Epidemiologic Studies Depression Scale (CES-D)

These range across the joint predictor space of age and YSFS, both overall and
within clinically relevant subgroups.

## Code Overview

The analysis proceeds in stages:

1. Load and clean longitudinal CLIMB/QOL data
2. Construct age and YSFS at each visit
3. Perform quality checks and create descriptive summaries
4. Impute missing instrument items using multiple imputation
6. Generate bootstrap resamples for uncertainty estimation
5. Fit super learner models for MFIS and CES-D
7. Restrict visualizations to high-density regions of observed support
8. Produce main figures, cross-sections, subgroup comparisons, and numerical summaries

## Underlying data not included

The data used in this analysis are not publicly available due to institutional
and patient privacy considerations and are therefore not included in this
repository. The data were collected as part of the Comprehensive Longitudinal
Investigation of Multiple Sclerosis (CLIMB) study
(<https://brighammscenter.org/research/research-studies/climb-study>).

## Citation

If you use this code or build upon this work, please cite:

> Testa C, Glanz B, Weiner HL, Chitnis T, Healy BC. Longitudinal trajectories of
fatigue and depression in multiple sclerosis. (In preparation)
