<p align="center">
  <img src="https://img.shields.io/badge/github-repo-blue?style=plastic&logo=github" alt="github">
  <img src="https://img.shields.io/badge/research_project-master_thesis-yellow?style=plastic" alt="research">
  <img src="https://img.shields.io/badge/license-MIT-green?style=plastic" alt="license">
  <img src="https://img.shields.io/badge/R-orange?style=plastic" alt="R">
  <img src="https://img.shields.io/badge/status-ongoing-black?style=plastic" alt="status">
</p>


# When Traits Turn Risky: Emotion Regulation in The Pathway From Personality to Depressive Symptoms 

Research project for my master thesis in the Department of Developmental Psychology (Ghent University). This repository is intended to provide transparency and reproducibility for the data analysis of the project, and to allow other researchers to build upon this work in the future.

## Contents 

This repository contains the code for the data analysis of the project, and is organized as follows within the `source_code` folder:

-  `01_preprocessing/` contains the code for preprocessing the data of all three waves (W6, W10, W11), including data cleaning and preparation for analysis.

- `02_demographics/` contains the code for analyzing the demographic characteristics of the sample, within each wave and across waves.

- `03_main_analyses/` contains the code for the main analyses of the project, including the testing of the hypotheses and the generation of the results presented in the paper. Correlations, regression analyses, and mediation analyses are included in this folder, as well as the code for missing data patterns, outlier detection, and duplicate analyses without outliers.

- `04_exploratory_analyses/` contains the code for exploratory analyses. `01_internalizing_problems/` contains the code for analyses related to controling for baseline internalizing problems. `02_anxiety_symptoms/` contains the code for analyses related to the generalizability of main results to anxiety symptoms.

The files `.Rprofile` and `renv.lock`, and the `renv` folder contain the necessary configuration and dependency information for the R environment. 

## Preregistration 

The preregistration for this project can be found on the Open Science Framework platform at https://osf.io/3usyv/overview. The preregistration includes the research questions, hypotheses, and analysis plan for the project. All code can also be found there. 

## Reproducibility
Due to data sharing restrictions, the actual data used in this project cannot be shared publicly. However, all code necessary to reproduce the results in the paper is available in this repository. To run the analyses, you will need to follow the instructions provided in each script for data preparation and analysis. The code folders (and scripts) are designed to be run sequentially. If you have any questions or encounter any issues while running the code, please do not hesitate to reach out.

## Correspondence
For any questions or inquiries, please contact the corresponding author, Florin Valentin Moldovan, at [florinmoldo22@gmail.com](mailto:florinmoldo22@gmail.com).