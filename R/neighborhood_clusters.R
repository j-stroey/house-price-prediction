# Cluster neighborhoods ---------------------------------------------------
# Groups the 69 neighborhoods into a smaller number of groups with similar
# price levels.
#
# Steps:
# 1. Estimate each neighborhood's effect on UNITPRICE, controlling for
#    the characteristics of the flat (training data only)
# 2. Choose the number of groups with the elbow, silhouette and gap
#    statistic plots
# 3. Hierarchical clustering (Ward linkage) of the neighborhood effects
# 4. Add the groups to bcn as NEIGHBORHOOD_GROUP

pacman::p_load(tidyverse, idealista18, sf, rlang, factoextra)

source("R/config.r")
bcn <- import("data/barcelona_listings.csv")

bcn <-
  bcn |>
  mutate(
    FLOOR_TYPE = factor(
      FLOOR_TYPE,
      levels = c("above_ground", "basement", "ground", "top", "missing")
    ),
    AMENITYID = factor(
      AMENITYID,
      levels = c("kitchen_furniture", "none", "kitchen")
    ),
    FLATLOCATIONID = factor(
      FLATLOCATIONID,
      levels = c("exterior", "interior", "unknown")
    ),
    CONDITION = factor(
      CONDITION,
      levels = c("good", "to_restore", "new")
    ),
    NEIGHBORHOOD = factor(NEIGHBORHOOD)
  )

train <- bcn |>
  filter(is_train == 1)

# 1. Neighborhood effects -------------------------------------------------

# Location variables are left out of this model, so the neighborhood
# effect captures the full value of the location
location_vars <- c(
  "NEIGHBORHOOD", "LATITUDE", "LONGITUDE",
  "DISTANCE_TO_CITY_CENTER", "DISTANCE_TO_METRO", "DISTANCE_TO_DIAGONAL"
)
flat_vars <- setdiff(predictors, location_vars)

effect_model <- lm(
  reformulate(c(flat_vars, "NEIGHBORHOOD"), response = "UNITPRICE"),
  data = train
)

# The first level is the baseline (effect 0); the other effects are the
# NEIGHBORHOOD coefficients
neighborhood_levels <- levels(train$NEIGHBORHOOD)

nbh_effects <- tibble(
  NEIGHBORHOOD = neighborhood_levels,
  effect = c(
    0,
    coef(effect_model)[paste0("NEIGHBORHOOD", neighborhood_levels[-1])]
  ),
  n_train = as.integer(table(train$NEIGHBORHOOD))
)

# Neighborhoods with few listings have noisy effects
nbh_effects |>
  filter(n_train < 10) |>
  print()

# factoextra needs a matrix with the neighborhood names as row names
effect_matrix <- nbh_effects |>
  select(effect) |>
  as.matrix()
rownames(effect_matrix) <- nbh_effects$NEIGHBORHOOD

# 2. Number of groups -----------------------------------------------------

# hcut() is hierarchical clustering with Ward linkage (ward.D2) by default
fviz_nbclust(effect_matrix, FUNcluster = hcut, method = "wss", k.max = 20)
fviz_nbclust(effect_matrix, FUNcluster = hcut, method = "silhouette", k.max = 20)
fviz_nbclust(effect_matrix, FUNcluster = hcut, method = "gap_stat", k.max = 20,
             nboot = 100)

# 3. Hierarchical clustering ----------------------------------------------

n_groups <- 15 # set this after looking at the plots above

nbh_clusters <- hcut(effect_matrix, k = n_groups, hc_method = "ward.D2")

# Dendrogram, with one colour per group
fviz_dend(
  nbh_clusters,
  k = n_groups,
  rect = TRUE,
  cex = 0.5,
  horiz = TRUE,
  main = "Neighborhoods clustered by price effect"
)

# Silhouette of each neighborhood (values near 0 = between two groups)
fviz_silhouette(nbh_clusters)

# 4. Add the groups to the data -------------------------------------------

# Groups are numbered from lowest to highest average effect
nbh_groups <- nbh_effects |>
  mutate(cluster = nbh_clusters$cluster) |>
  group_by(cluster) |>
  mutate(mean_effect = mean(effect)) |>
  ungroup() |>
  mutate(NEIGHBORHOOD_GROUP = factor(dense_rank(mean_effect))) |>
  select(NEIGHBORHOOD, NEIGHBORHOOD_GROUP, effect, n_train)

# Overview of the groups
nbh_groups |>
  group_by(NEIGHBORHOOD_GROUP) |>
  summarise(
    neighborhoods = n(),
    listings = sum(n_train),
    mean_effect = mean(effect)
  ) |>
  print()

bcn <- bcn |>
  left_join(
    nbh_groups |> select(NEIGHBORHOOD, NEIGHBORHOOD_GROUP),
    by = "NEIGHBORHOOD"
  )


# Map of neighborhood groups ---------------------------------------------
# Adjacent neighborhoods in the same NEIGHBORHOOD_GROUP are merged into one
# region; the original neighborhood outlines are drawn on top.
# Run cluster_neighborhoods.R first (it creates nbh_groups).

# Neighborhood polygons from idealista18, in metres (EPSG:25831) so the
# polygons can be merged on a flat map
neighborhood_polygons <- idealista18::Barcelona_Polygons |>
  st_transform(crs = 25831) |>
  mutate(NEIGHBORHOOD = as.character(LOCATIONNAME)) |>
  select(NEIGHBORHOOD) |>
  left_join(nbh_groups, by = "NEIGHBORHOOD")

# Merge the neighborhoods of each group ----------------------------------

# Most neighboring polygons do not touch exactly: there are gaps of a few
# metres between them, so merging them directly leaves thin slivers. Each
# polygon is therefore expanded by 5 m before merging and shrunk by 5 m
# afterwards, which closes the gaps (the total area changes by ~0.01%).
gap_metres <- 5

# One multipolygon per group: summarise() on an sf object merges the
# polygons of each group (st_union)
group_polygons <- neighborhood_polygons |>
  st_buffer(gap_metres) |>
  group_by(NEIGHBORHOOD_GROUP) |>
  summarise(
    neighborhoods = n(),
    listings = sum(n_train),
    mean_effect = mean(effect)
  ) |>
  st_buffer(-gap_metres) |>
  st_cast("MULTIPOLYGON")

# One polygon per connected region: a group whose neighborhoods are in
# different parts of the city becomes several regions
group_regions <- group_polygons |>
  select(NEIGHBORHOOD_GROUP) |>
  st_cast("POLYGON", warn = FALSE) |>
  mutate(REGION = row_number())

# Number of separate regions per group
group_regions |>
  st_drop_geometry() |>
  count(NEIGHBORHOOD_GROUP, name = "regions")

# Map ---------------------------------------------------------------------

ggplot() +
  # merged regions, filled by group, with a black outline
  geom_sf(
    data = group_regions,
    aes(fill = NEIGHBORHOOD_GROUP),
    colour = "black",
    linewidth = 1.5 # thick, so it stays visible under the white outlines
  ) +
  # original neighborhood outlines on top, in white
  geom_sf(
    data = neighborhood_polygons,
    fill = NA,
    colour = "white",
    linewidth = 0.25,
    linetype = "55"
  ) +
  scale_fill_viridis_d(name = "Group\n(1 = cheapest)") +
  labs(
    title = "Barcelona neighborhoods grouped by price effect",
    subtitle = paste(
      " Black: merged regions of adjacent neighborhoods in the same group; \n",
      "White: original neighborhoods"
    )
  ) +
  theme_void()


# Out-of-bag error by number of neighborhood groups -----------------------
# Chooses the number of neighborhood groups without using the test set.
# Run cluster_neighborhoods.R first (it creates train and flat_vars).
#
# In each bootstrap sample of the training data:
# 1. draw a bootstrap sample; the training listings that are not drawn are
#    the out-of-bag (OOB) listings
# 2. estimate the neighborhood effects and cluster them, using the
#    bootstrap sample only
# 3. for each number of groups, fit the model on the bootstrap sample and
#    compute the RMSE on the OOB listings
# The OOB RMSEs are then averaged over all bootstrap samples.

n_bootstrap <- 100
k_values <- c(2, 3, 4, 5, 6, 8, 10, 12, 15, 20, 30)

# Fits UNITPRICE on the flat characteristics plus one location
# variable and returns the RMSE on eval_data.
# location_var = NULL fits the model without any location information.
fit_rmse <- function(fit_data, eval_data, location_var = NULL) {
  model <- lm(
    reformulate(c(flat_vars, location_var), response = "UNITPRICE"),
    data = fit_data
  )
  predictions <- predict(model, newdata = eval_data)
  sqrt(mean(((eval_data$UNITPRICE) - predictions)^2))
}

# Runs steps 1-3 for one bootstrap sample
one_bootstrap <- function(b) {
  # 1. Bootstrap sample and out-of-bag listings ----------------------------
  boot_rows <- sample(nrow(train), replace = TRUE)
  
  # droplevels(): neighborhoods that were not drawn are removed
  boot <- train[boot_rows, ] |>
    droplevels()
  
  # OOB listings from neighborhoods that are not in the bootstrap sample
  # cannot be predicted, so they are left out (all models use the same rows)
  oob <- train[-unique(boot_rows), ] |>
    filter(NEIGHBORHOOD %in% levels(boot$NEIGHBORHOOD))
  
  # 2. Neighborhood effects and clustering (bootstrap sample only) ---------
  effect_model <- lm(
    reformulate(c(flat_vars, "NEIGHBORHOOD"), response = "UNITPRICE"),
    data = boot
  )
  
  boot_neighborhoods <- levels(boot$NEIGHBORHOOD)
  effects <- c(
    0,
    coef(effect_model)[paste0("NEIGHBORHOOD", boot_neighborhoods[-1])]
  )
  
  tree <- hclust(dist(effects), method = "ward.D2")
  
  # 3. OOB RMSE for each number of groups ----------------------------------
  rmse_groups <- map_dbl(k_values, \(k) {
    groups <- tibble(
      NEIGHBORHOOD = boot_neighborhoods,
      GROUP_K = factor(cutree(tree, k = k))
    )
    
    fit_rmse(
      fit_data = boot |> left_join(groups, by = "NEIGHBORHOOD"),
      eval_data = oob |> left_join(groups, by = "NEIGHBORHOOD"),
      location_var = "GROUP_K"
    )
  })
  
  tibble(
    bootstrap = b,
    groups = c(1, k_values, 69), # 1 = no location information, 69 = all
    oob_rmse = c(
      fit_rmse(boot, oob),
      rmse_groups,
      fit_rmse(boot, oob, location_var = "NEIGHBORHOOD")
    )
  )
}

# Run all bootstrap samples (takes about a minute) ------------------------

set.seed(123)

oob_results <- map(1:n_bootstrap, one_bootstrap, .progress = TRUE) |>
  list_rbind()

# Summary -----------------------------------------------------------------

# loss_pct: how much higher the OOB RMSE is than with all 69
# neighborhoods, compared within the same bootstrap sample
oob_summary <- oob_results |>
  group_by(bootstrap) |>
  mutate(loss_pct = 100 * (oob_rmse / oob_rmse[groups == 69] - 1)) |>
  group_by(groups) |>
  summarise(
    mean_oob_rmse = mean(oob_rmse),
    mean_loss_pct = mean(loss_pct),
    loss_pct_p10 = quantile(loss_pct, 0.10),
    loss_pct_p90 = quantile(loss_pct, 0.90)
  )

oob_summary

# Plot: loss compared with all 69 neighborhoods ---------------------------

oob_summary |>
  filter(groups > 1) |> # without location the loss is too large to plot
  ggplot(aes(x = groups, y = mean_loss_pct)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(ymin = loss_pct_p10, ymax = loss_pct_p90), width = 0.05) +
  geom_line() +
  geom_point() +
  scale_x_log10(breaks = c(k_values, 69)) +
  labs(
    x = "Number of neighborhood groups (log scale)",
    y = "OOB RMSE above all 69 neighborhoods (%)",
    title = "Out-of-bag loss from merging neighborhoods",
    subtitle = paste(
      n_bootstrap, "bootstrap samples; bars show the 10th-90th percentile"
    )
  ) +
  theme_minimal()

