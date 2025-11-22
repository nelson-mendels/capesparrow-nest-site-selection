# 01_clean_data.R
# Read and clean tree, nest, and transect data from CSV

clean_species <- function(x) {
  x %>%
    str_to_upper() %>%
    str_replace("^([A-Za-z])[.]\\s*([A-Za-z]).*", "\\1\\2") %>%
    if_else(. %in% c("VE", "FA"), ., "OTHER")
}

# Canopy cover from hemispherical photos
get_canopy_data <- function(tree_data, images_dir = "canopy_images") {
  canopy_images <- list.files(
    images_dir,
    pattern = "\\.jpe?g$|\\.png$|\\.tif$",
    full.names = TRUE
  )
  
  if (length(canopy_images) == 0) {
    message("No canopy images found in ", images_dir)
  }
  
  image_lookup <- tibble(
    gps = file_path_sans_ext(basename(canopy_images)),
    file = canopy_images
  )
  
  tree_with_files <- tree_data %>%
    left_join(image_lookup, by = "gps")
  
  tree_with_canopy <- tree_with_files %>%
    mutate(
      cov_res = map(
        file,
        function(path) {
          if (is.na(path)) {
            return(NULL)
          } else {
            coveR2(file = path, thdmethod = "Huang", thd = 0.25 / 100)
          }
        }
      ),
      canopy_cover = map_dbl(
        cov_res,
        function(res) {
          if (is.null(res)) {
            return(NA_real_)
          } else {
            return(res$CC)
          }
        }
      )
    ) %>%
    select(-file, -cov_res)
  
  tree_with_canopy
}

# TREE DATA ----------------------
load_and_clean_tree_data <- function(path = "data/tree_data_raw.csv") {
  raw <- read_csv(path, show_col_types = FALSE) %>%
    row_to_names(1) %>%
    clean_names()
  
  n_dbh_cols <- max(str_count(raw$dbh, ",") + 1, na.rm = TRUE)
  
  clean <- raw %>%
    mutate(across(c(nest, total_nests, tree_height,
                    canopy_cover, prox_tree_one_dist,
                    prox_tree_one_nest, prox_tree_two_dist, prox_tree_two_nest
      ),
      function(x) as.numeric(x)
    )) %>%
    mutate(dbh = str_replace_all(dbh, " ", "")) %>%
    separate(dbh, into = paste0("dbh_", 1:n_dbh_cols), sep = ",", fill = "right") %>%
    mutate(across(starts_with("dbh_"), function(x) as.numeric(x) * 100)) %>%
    mutate(avg_dbh = rowMeans(across(starts_with("dbh_")), na.rm = TRUE)) %>%
    relocate(avg_dbh, .after = paste0("dbh_", n_dbh_cols)) %>%
    mutate(across(c(tree_species, prox_tree_one_species, prox_tree_two_species), 
                  clean_species)) %>%
    get_canopy_data() %>%
    mutate(nest = factor(nest),
           site = factor(site),
           tree_species = factor(tree_species),
           prox_tree_one_species = factor(prox_tree_one_species),
           prox_tree_two_species = factor(prox_tree_two_species),
           prox_tree_one_nest = factor(prox_tree_one_nest),
           prox_tree_two_nest = factor(prox_tree_two_nest)) %>%
    mutate(tree_species = relevel(tree_species, ref = "FA"))
  
  clean
}

# NEST DATA ---------
load_and_clean_nest_data <- function(path = "data/nest_data_raw.csv") {
  raw <- read_csv(path, show_col_types = FALSE) %>%
    row_to_names(1) %>%
    clean_names()
  
  clean <- raw %>%
    mutate(tree_species = str_to_upper(str_replace(tree_species, 
                                                   "^([A-Za-z])[.]\\s*([A-Za-z]).*",
                                                   "\\1\\2"))) %>%
    fill(gps, tree_species, .direction = "down") %>%
    mutate(across( c(nest_num, nest_height, nest_dist_tree),
      function(x) as.numeric(x))) %>%
    mutate(tree_species = factor(tree_species))
  
  clean
}

# TRANSECT DATA -------------
load_and_clean_transect_data <- function(path = "data/transect_data_raw.csv") {
  raw <- read_csv(path, show_col_types = FALSE) %>%
    clean_names()
  
  coast_order <- c("COA", "SWA", "MID", "GOB", "INL")
  
  clean <- raw %>%
    select(site, transect, species, nests) %>%
    mutate(
      species = str_to_upper(str_trim(species)),
      species = if_else(species %in% c("FA", "VE"), species, "OTHER"),
      site = factor(site, levels = coast_order, ordered = TRUE),
      species = factor(species))
  
  clean
}

# SUMMARY OF TRANSECT DATA ---------
summarise_transects <- function(transect_data_clean) {
  transect_data_clean %>%
    mutate(nests = as.numeric(nests), has_nest = nests > 0) %>%
    group_by(site) %>%
    summarise(n_trees = n(),
              trees_with_nest = sum(has_nest, na.rm = TRUE),
              total_nests = sum(nests, na.rm = TRUE),
              nests_per_tree = total_nests / n_trees,
              proportion_trees_with_nest = trees_with_nest / n_trees,
              avg_nests_per_nesting_tree = if_else(trees_with_nest > 0,
                                                   total_nests / trees_with_nest,
                                                   0),
              max_nests_in_tree = max(nests, na.rm = TRUE),
              prop_FA = mean(species == "FA", na.rm = TRUE),
              prop_VE = mean(species == "VE", na.rm = TRUE),
              prop_OTHER = mean(species == "OTHER", na.rm = TRUE),
              .groups = "drop")
}