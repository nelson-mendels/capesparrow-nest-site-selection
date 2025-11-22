# 04_run_all.R
# End-to-end pipeline: data cleaning, descriptives, and modeling

# Assumes working directory is the project root: capesparrow-nest-site-selection/

# 1. Load scripts --------------------------------------------------------------

source("R/00_packages.R")
source("R/01_clean_data.R")
source("R/02_descriptives.R")
source("R/03_modeling.R")

# 2. Data cleaning -------------------------------------------------------------

tree_data_clean <- load_and_clean_tree_data("data/tree_data_raw.csv")
nest_data_clean <- load_and_clean_nest_data("data/nest_data_raw.csv")
transect_data_clean <- load_and_clean_transect_data("data/transect_data_raw.csv")

# 3. Descriptive data objects --------------------------------------------------

tree_data_descriptives <- build_tree_descriptives(tree_data_clean)
transect_summary <- summarise_transects(transect_data_clean)

# 4. Descriptive figures (used in paper) --------------------------------------

# Figure 5: correlation matrix of focal-tree variables
corr_mat <- make_corr_matrix(tree_data_descriptives)

# Figure 6: proportion of trees with nests by site
graph_transect_nests_per_tree(transect_summary)

# Figure 7: mean NN distance by site and species
nn_data <- prep_mean_nn(tree_data_descriptives)
plot_nn_species_by_site(nn_data)

# Figure 8: focal-tree species differences in structure and nearest neighbors
species_descriptives_plot(tree_data_descriptives)

# Figure 9: DBH vs canopy cover
dbh_canopy_results <- plot_dbh_vs_canopy(tree_data_descriptives)

# 5. Modeling data -------------------------------------------------------------

tree_regression_data <- build_tree_regression_data(tree_data_descriptives)

# 6. Fit models ---------------------------------------------------------------

nn_models <- fit_nn_models(tree_regression_data)
eco_models <- fit_ecological_models(tree_regression_data)
full_model <- fit_full_model(tree_regression_data)

# 7. Model summaries and comparison -------------------------------------------

nn1_summary <- summarise_logit_model(nn_models$nn1_model)
nn_full_summary <- summarise_logit_model(nn_models$nn_full_model)

eco1_summary <- summarise_logit_model(eco_models$eco1)
eco2_summary <- summarise_logit_model(eco_models$eco2)
eco3_summary <- summarise_logit_model(eco_models$eco3)

full_summary <- summarise_logit_model(full_model)

aic_table <- compare_models_aic(nn_models, eco_models, full_model)

print("AIC comparison:")
print(aic_table)

print("Full model summary:")
print(full_summary$coefficients)
print(paste("AIC:", full_summary$AIC))
print(paste("Brier:", full_summary$Brier))

# 8. Effect plot: distance to nearest occupied neighbor -----------------------

pred_grid_nn1 <- predict_nn1_distance_effect(full_model, tree_regression_data)
plot_nn1_distance_effect(pred_grid_nn1)
