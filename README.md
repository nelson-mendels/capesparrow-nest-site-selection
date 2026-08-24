HGTree-V: Ecological Drivers of Cape Sparrow (Passer melanurus) Nest-Site Selection

Authors: Nielsen Baxley, Astoria Fox, Nelson Mendels |
Analyst & Developer: Nelson Mendels |
Date: November 2025

Overview

This repository contains the full analytical workflow for HGTree-V, a study examining nest-site selection in the Cape Sparrow (Passer melanurus) along the Lower Kuiseb River in Namibia. The project assesses how structural tree features (DBH, height, canopy cover, and species) and social cues (nearest-neighbor nest presence and distance) influence the likelihood of nest placement. The full scientific paper (PDF) is located in the paper/ folder.

Repository Structure

/data – cleaned field data & canopy measurements
/scripts – R scripts for cleaning, modeling, and visualization
/figures – descriptive and model-generated figures
/manuscript – final manuscript (PDF)

Required R Packages

Install packages: tidyverse, janitor, broom, coveR2, lme4, car, tools

Reproducing the Analysis

To run the analysis in R:

Clone the repository:
git clone https://github.com/nelson-mendels/capesparrow-nest-site-selection.git

Enter the project folder:
setwd("capesparrow-nest-site-selection")

Load libraries (if needed): tidyverse, janitor, broom, coveR2, lme4, car, tools

Run scripts in order:
source("scripts/01_clean_data.R")
source("scripts/02_exploratory_plots.R")
source("scripts/03_logistic_models.R")
source("scripts/04_figures.R")
