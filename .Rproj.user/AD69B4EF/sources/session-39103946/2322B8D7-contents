# 02_descriptives.R  
# Descriptive statistics and figures used in the final paper

# TREE-LEVEL DESCRIPTIVE DATA ---------
build_tree_descriptives <- function(tree_data_clean) {
  tree_data_clean %>%
    filter(tree_species %in% c("FA", "VE")) %>%
    droplevels() %>%
    select(
      site, gps, nest, total_nests, tree_species, tree_height,
      avg_dbh, canopy_cover,
      prox_tree_one_species, prox_tree_one_dist,
      prox_tree_one_nest, prox_tree_two_species,
      prox_tree_two_dist, prox_tree_two_nest
    ) %>%
    rename(dbh = avg_dbh)
}

# FIGURE 5 — Correlation matrix of focal-tree variables
make_corr_matrix <- function(tree_data_descriptives,
                             vars = c(
                               "dbh",
                               "tree_height",
                               "prox_tree_one_dist",
                               "prox_tree_two_dist",
                               "canopy_cover"
                             ),
                             folder = "figures/descriptives") {
  
  if (!dir.exists(folder)) {
    dir.create(folder, recursive = TRUE)
  }
  
  # keep only FA / VE, numeric vars only
  df_num <- tree_data_descriptives %>%
    filter(tree_species %in% c("FA", "VE")) %>%
    mutate(across(all_of(vars), as.numeric)) %>%
    select(all_of(vars))
  
  corr_mat <- cor(df_num, use = "pairwise.complete.obs")
  
  # long format
  corr_df <- as.data.frame(as.table(corr_mat))
  names(corr_df) <- c("var1", "var2", "correlation")
  
  # keep only lower triangle (including diagonal)
  corr_df <- corr_df %>%
    filter(
      as.numeric(factor(var1, levels = rownames(corr_mat))) >=
        as.numeric(factor(var2, levels = colnames(corr_mat)))
    )
  
  # pretty axis labels to match the paper
  var_labels <- c(dbh = "DBH",
                  tree_height = "Tree Height",
                  prox_tree_one_dist = "NN1 Distance",
                  prox_tree_two_dist = "NN2 Distance",
                  canopy_cover= "Canopy Cover")
  
  corr_df <- corr_df %>%
    mutate(
      var1 = factor(var1,
                    levels = names(var_labels),
                    labels = var_labels),
      var2 = factor(var2,
                    levels = names(var_labels),
                    labels = var_labels)
    )
  
  p <- ggplot(corr_df, aes(x = var1, y = var2, fill = correlation)) +
    geom_tile(color = "white") +
    geom_text(aes(label = sprintf("%.2f", correlation)),
              size = 3, color = "black") +
    scale_fill_gradient2(
      low = "#d73027",
      mid = "white",
      high = "#4575b4",
      midpoint = 0,
      limits = c(-1, 1),
      name = "r"
    ) +
    coord_fixed() +
    labs(x = "", y = "") +
    theme_minimal(base_size = 13) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      axis.text.y = element_text(hjust = 1),
      panel.grid = element_blank(),
      panel.border = element_blank(),
      axis.ticks = element_blank()
    )
  
  ggsave(
    filename = file.path(folder, "correlation_matrix.jpg"),
    plot = p,
    width = 6,
    height = 5,
    dpi = 300
  )
  
  corr_mat
}

#  FIGURE 6 — Proportion of trees with nests by site
graph_transect_nests_per_tree <- function(transect_summary,
                                          folder = "figures/transects",
                                          filename = "nests_per_tree_by_site.jpg",
                                          site_labels = c(
                                            COA = "Rooibank",
                                            SWA = "Swartbank",
                                            MID = "Middle",
                                            GOB = "Gobabeb",
                                            INL = "Homeb"
                                          )) {
  if (!dir.exists(folder)) {
    dir.create(folder, recursive = TRUE)
  }
  
  transect_summary <- transect_summary %>%
    mutate(site = factor(site, levels = names(site_labels)))
  
  p <- ggplot(transect_summary,
              aes(x = site, y = proportion_trees_with_nest)) +
    geom_col(fill = "#73a2d1", alpha = 0.9, width = 0.7) +
    scale_x_discrete(labels = site_labels) +
    labs(
      x = "",
      y = "Proportion of trees with nests"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
  
  ggsave(
    filename = file.path(folder, filename),
    plot = p,
    width = 6,
    height = 4,
    dpi = 300
  )
  
  p
}

#  FIGURE 7 — Mean NN distance by site and species
prep_mean_nn <- function(tree_data_descriptives,
                         site_order = c("C", "S", "M", "G", "I")) {
  tree_data_descriptives %>%
    mutate(species = case_when(
      tree_species %in% c("FA", "F. albida", "Faidherbia albida", "Faidherbia") ~ "F. albida",
      tree_species %in% c("VE", "V. erioloba", "Vachellia erioloba", "Acacia erioloba") ~ "V. erioloba",
      TRUE ~ "Other"),
      site = factor(toupper(site), levels = site_order)) %>%
    rowwise() %>%
    mutate(
      mean_nn = mean(
        c_across(c(prox_tree_one_dist, prox_tree_two_dist)),
        na.rm = TRUE
      )
    ) %>%
    ungroup() %>%
    filter(species %in% c("F. albida", "V. erioloba"))
}

plot_nn_species_by_site <- function(dat,
                                    site_labels = c(
                                      C = "Rooibank",
                                      S = "Swartbank",
                                      M = "Middle",
                                      G = "Gobabeb",
                                      I = "Homeb"
                                    ),
                                    outfile = "figures/descriptives/NN_mean_by_site_species.jpg") {
  if (!dir.exists(dirname(outfile))) {
    dir.create(dirname(outfile), recursive = TRUE)
  }
  
  summ <- dat %>%
    group_by(site, species) %>%
    summarise(
      n = sum(!is.na(mean_nn)),
      mean = mean(mean_nn, na.rm = TRUE),
      se = sd(mean_nn, na.rm = TRUE) / sqrt(n),
      .groups = "drop"
    )
  
  p <- ggplot(summ, aes(x = site, y = mean, colour = species)) +
    geom_point(position = position_dodge(width = 0.25), size = 2.6) +
    geom_errorbar(
      aes(ymin = mean - se, ymax = mean + se),
      width = 0.18,
      position = position_dodge(width = 0.25)
    ) +
    scale_x_discrete(labels = site_labels) +
    scale_color_manual(
      values = c(
        "F. albida" = "#d73027",
        "V. erioloba" = "#4575b4"
      ),
      labels = c(
        "F. albida" = expression(italic("F. albida")),
        "V. erioloba" = expression(italic("V. erioloba"))
      )
    ) +
    labs(
      x = "Site",
      y = "Mean NN distance (m)"
    ) +
    theme_minimal(base_size = 12)
  
  ggsave(filename = outfile,  
         plot = p,
         width = 6.5,
         height = 4.5,
         dpi = 300)
  p
}

#  FIGURE 8 — Focal-tree species differences
species_descriptives_plot <- function(tree_data_descriptives,
                                      out_file = "figures/descriptives/tree_species_differences.jpg") {
  dat <- tree_data_descriptives %>%
    mutate(
      tree_species = case_when(
        tree_species == "FA" ~ "F. albida",
        tree_species == "VE" ~ "V. erioloba",
        TRUE ~ "Other"
      )
    ) %>%
    filter(tree_species %in% c("F. albida", "V. erioloba")) %>%
    mutate(tree_species = factor(tree_species)) %>%
    droplevels()
  
  vars <- c(`Tree height` = "tree_height",
            `DBH` = "dbh",
            `Canopy cover` = "canopy_cover",
            `NN1 distance` = "prox_tree_one_dist",
            `NN2 distance` = "prox_tree_two_dist")
  
  averages_df <- imap_dfr(
    vars,
    function(col, pretty) {
      dat %>%
        group_by(tree_species) %>%
        summarise(
          mean = mean(.data[[col]], na.rm = TRUE),
          se = sd(.data[[col]], na.rm = TRUE) /
            sqrt(sum(!is.na(.data[[col]]))),
          n = sum(!is.na(.data[[col]])),
          .groups = "drop"
        ) %>%
        mutate(variable = pretty) %>%
        relocate(variable)
    }
  )
  
  plot_df <- imap_dfr(
    vars,
    function(col, pretty) {
      dat %>%
        select(tree_species, !!col) %>%
        rename(value = !!col) %>%
        mutate(variable = pretty)
    }
  ) %>%
    left_join(averages_df, by = c("tree_species", "variable"))
  
  if (!dir.exists(dirname(out_file))) {
    dir.create(dirname(out_file), recursive = TRUE)
  }
  
  p <- ggplot(
    plot_df,
    aes(x = tree_species, y = value, color = tree_species, fill = tree_species)
  ) +
    geom_jitter(width = 0.12, alpha = 0.3, size = 1.8) +
    geom_point(
      data = plot_df %>% distinct(tree_species, variable, mean, se),
      aes(x = tree_species, y = mean, fill = tree_species),
      color = "black",
      size = 3,
      shape = 21,
      stroke = 0.7,
      inherit.aes = FALSE
    ) +
    geom_errorbar(
      data = plot_df %>% distinct(tree_species, variable, mean, se),
      aes(x = tree_species, ymin = mean - se, ymax = mean + se),
      width = 0.15,
      linewidth = 0.6,
      inherit.aes = FALSE
    ) +
    facet_wrap(~variable, scales = "free_y") +
    scale_color_manual(values = c("F. albida" = "#d73027", "V. erioloba" = "#4575b4")) +
    scale_fill_manual(values = c("F. albida" = "#d73027", "V. erioloba" = "#4575b4")) +
    scale_x_discrete(labels = function(x) parse(text = paste0("italic('", x, "')"))) +
    labs(x = "", y = "Value") +
    theme_minimal(base_size = 13) +
    theme(
      legend.position = "none",
      strip.text = element_text(face = "bold"),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
  
  ggsave(filename = out_file,
         plot = p,
         width = 7,
         height = 5,
         dpi = 300)
  
  invisible(list(raw = dat, summary = averages_df))
}

#  FIGURE 9 — DBH vs canopy cover regression

plot_dbh_vs_canopy <- function(tree_data_descriptives,
                               out_file = "figures/descriptives/dbh_vs_canopy.jpg") {
  if (!dir.exists(dirname(out_file))) {
    dir.create(dirname(out_file), recursive = TRUE)
  }
  
  df <- tree_data_descriptives %>%
    select(dbh, canopy_cover) %>%
    mutate(
      dbh = as.numeric(dbh),
      canopy_cover = as.numeric(canopy_cover)
    ) %>%
    filter(!is.na(dbh), !is.na(canopy_cover))
  
  fit <- lm(canopy_cover ~ dbh, data = df)
  
  p <- ggplot(df, aes(x = dbh, y = canopy_cover)) +
    geom_point(alpha = 0.6) +
    geom_smooth(method = "lm", se = FALSE, linewidth = 0.9, color = "#4575b4") +
    labs(
      x = "DBH (cm)",
      y = "Canopy cover"
    ) +
    theme_minimal(base_size = 13)
  
  ggsave( filename = out_file,
          plot = p,
          width = 6,
          height = 4,
          dpi = 300)
  
  list(model = fit,
       summary = tidy(fit)
  )
}