# 03_modeling.R
# Logistic regression models for nest presence used in the final paper

# Helper to build regressions -------------

build_tree_regression_data <- function(tree_data_descriptives) {
  tree_data_descriptives %>%
    filter(tree_species %in% c("FA", "VE")) %>%
    mutate(
      dbh = as.numeric(dbh),
      tree_height = as.numeric(tree_height),
      canopy_cover = as.numeric(canopy_cover),
      prox_tree_one_dist = as.numeric(prox_tree_one_dist),
      prox_tree_two_dist = as.numeric(prox_tree_two_dist)
    ) %>%
    mutate(
      avg_nn_dist = rowMeans(
        select(., prox_tree_one_dist, prox_tree_two_dist),
        na.rm = TRUE
      )
    )
}


# Helper to compact model summary -----------------

summarise_logit_model <- function(model, ci_level = 0.95, digits = 3) {
  ci <- suppressMessages(confint(model, level = ci_level))
  coef_tab <- coef(summary(model))
  
  out <- tibble(
    term = rownames(coef_tab),
    estimate = coef_tab[, "Estimate"],
    std_error = coef_tab[, "Std. Error"],
    z_value = coef_tab[, "z value"],
    p_value = coef_tab[, "Pr(>|z|)"]
  ) %>%
    mutate(
      odds_ratio = exp(estimate),
      ci_lower = exp(ci[, 1]),
      ci_upper = exp(ci[, 2])
    )
  
  numeric_cols <- c("estimate", "std_error", "z_value",
                    "p_value", "odds_ratio", "ci_lower", "ci_upper")
  
  out <- out %>%
    mutate(across(all_of(numeric_cols), round, digits = digits))
  
  mf <- model.frame(model)
  y <- model.response(mf)
  
  if (is.factor(y) && nlevels(y) == 2L) {
    y <- as.numeric(y) - 1L
  }
  
  if (is.logical(y)) {
    y <- as.integer(y)
  }
  
  p_hat <- as.numeric(predict(model, type = "response"))
  w <- model.weights(mf)
  
  if (is.null(w)) {
    w <- rep(1, length(y))
  }
  
  brier <- sum(w * (y - p_hat)^2) / sum(w)
  brier <- round(brier, digits)
  model_aic <- round(AIC(model), 2)
  
  list(
    coefficients = out,
    AIC = model_aic,
    Brier = brier
  )
}


# Social-only models: nearest-neighbor effects ------------------------------
fit_nn_models <- function(tree_regression_data) {
  nn1_model <- glm(
    nest ~ prox_tree_one_nest * prox_tree_one_dist + prox_tree_one_species,
    data = tree_regression_data,
    family = binomial
  )
  
  nn_full_model <- glm(
    nest ~ prox_tree_one_nest * prox_tree_one_dist + prox_tree_one_species +
      prox_tree_two_nest * prox_tree_two_dist + prox_tree_two_species,
    data = tree_regression_data,
    family = binomial
  )
  
  list(
    nn1_model = nn1_model,
    nn_full_model = nn_full_model
  )
}


# Ecological-only models (DBH, species, canopy) -----------------------------

fit_ecological_models <- function(tree_regression_data) {
  eco1 <- glm(
    nest ~ dbh * tree_species,
    data = tree_regression_data,
    family = binomial
  )
  
  eco2 <- glm(
    nest ~ dbh * tree_species + canopy_cover,
    data = tree_regression_data,
    family = binomial
  )
  
  eco3 <- glm(
    nest ~ dbh * tree_species + canopy_cover +
      prox_tree_one_dist + prox_tree_two_dist,
    data = tree_regression_data,
    family = binomial
  )
  
  list(
    eco1 = eco1,
    eco2 = eco2,
    eco3 = eco3
  )
}


# Combined ecological + social model (main "full" model) --------------------

fit_full_model <- function(tree_regression_data) {
  glm(
    nest ~ dbh * tree_species + canopy_cover +
      prox_tree_one_nest * prox_tree_one_dist +
      prox_tree_two_nest * prox_tree_two_dist +
      prox_tree_one_species + prox_tree_two_species,
    data = tree_regression_data,
    family = binomial
  )
}


# 4) Model comparison table (AIC) ---------------------------------------------

compare_models_aic <- function(nn_models, eco_models, full_model) {
  models_named <- list(
    nn1 = nn_models$nn1_model,
    nn_full = nn_models$nn_full_model,
    eco1 = eco_models$eco1,
    eco2 = eco_models$eco2,
    eco3 = eco_models$eco3,
    full = full_model
  )
  
  tibble(
    model = names(models_named),
    AIC = sapply(models_named, AIC)
  ) %>%
    arrange(AIC)
}


# Prediction curve for NN1
predict_nn1_distance_effect <- function(full_model, tree_regression_data,
                                        n_points = 200) {
  mode_fun <- function(x) {
    x <- x[!is.na(x)]
    names(which.max(table(x)))
  }
  
  base_vals <- tree_regression_data %>%
    summarise(
      dbh = mean(dbh, na.rm = TRUE),
      canopy_cover = mean(canopy_cover, na.rm = TRUE),
      prox_tree_two_dist = mean(prox_tree_two_dist, na.rm = TRUE)
    )
  
  pred_grid <- base_vals %>%
    mutate(
      tree_species = factor(
        mode_fun(tree_regression_data$tree_species),
        levels = levels(tree_regression_data$tree_species)
      ),
      prox_tree_one_species = factor(
        mode_fun(tree_regression_data$prox_tree_one_species),
        levels = levels(tree_regression_data$prox_tree_one_species)
      ),
      prox_tree_two_species = factor(
        mode_fun(tree_regression_data$prox_tree_two_species),
        levels = levels(tree_regression_data$prox_tree_two_species)
      ),
      prox_tree_two_nest = factor(
        mode_fun(tree_regression_data$prox_tree_two_nest),
        levels = levels(tree_regression_data$prox_tree_two_nest)
      )
    ) %>%
    crossing(
      prox_tree_one_nest = factor(
        c("0", "1"),
        levels = levels(tree_regression_data$prox_tree_one_nest)
      ),
      prox_tree_one_dist = seq(
        min(tree_regression_data$prox_tree_one_dist, na.rm = TRUE),
        max(tree_regression_data$prox_tree_one_dist, na.rm = TRUE),
        length.out = n_points
      )
    )
  
  pred_grid <- pred_grid %>%
    mutate(
      pred_prob = predict(full_model, newdata = pred_grid, type = "response")
    )
  
  pred_grid
}


plot_nn1_distance_effect <- function(pred_grid,
                                     out_file = "figures/modeling/nn1_distance_effect.jpg") {
  if (!dir.exists(dirname(out_file))) {
    dir.create(dirname(out_file), recursive = TRUE)
  }
  
  df_plot <- pred_grid %>%
    filter(prox_tree_one_nest == "1")
  
  p <- ggplot(df_plot, aes(x = prox_tree_one_dist, y = pred_prob)) +
    geom_line(linewidth = 1.2, color = "#4575b4") +
    labs(
      x = "Distance to nearest occupied neighbor (m)",
      y = "Predicted probability of nest in focal tree"
    ) +
    theme_minimal(base_size = 14)
  
  ggsave(
    filename = out_file,
    plot = p,
    width = 6.5,
    height = 4.5,
    dpi = 300
  )
  
  p
}