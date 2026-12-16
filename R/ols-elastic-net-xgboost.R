source("R/config.r")
devtools::install_github("paezha/idealista18")

pacman::p_load(
  readr, dplyr, ggplot2, idealista18, sf, skimr,
  glmnet, xgboost, here, kableExtra, DiagrammeR, Ckmeans.1d.dp
)

# Parameters
n_folds <- 5 # For LASSO/RIDGE
results <- list() # Will return list of results across models

# Using Viktor's cleaned data from the csv, making categoricals
df <- read_csv(here("data", "barcelona_listings.csv"))%>% 
  mutate(across(all_of(cat_predictors), as.factor))

train <- df |> filter(is_train==1)
test  <- df |> filter(is_train==0)

# Adding polynomial and interaction terms
# Means + Standard Deviations calculated only on training data
train <- train %>%
  mutate(
    LAT = LATITUDE,
    LON = LONGITUDE,
    LAT2 = LAT^2,
    LON2 = LON^2  )

test <- test %>%
  mutate(
    LAT = LATITUDE,
    LON = LONGITUDE,
    LAT2 = LAT^2,
    LON2 = LON^2)
# Dropping original latitude and LONgitude - redundant
train <- train |> select(-LATITUDE, -LONGITUDE)
test  <- test  |> select(-LATITUDE, -LONGITUDE)

# Quick skimr readout on the filtered data
df %>% skim() 

# Removing unnecessary variables
train <- train |> select(-any_of(exclude_from_models))
test  <- test  |> select(-any_of(exclude_from_models))

# Prepping X to be in matrices form
# Post split can we drop all the non-needed values?
x_train <- model.matrix(UNITPRICE~.,data=train)[,-1]
x_test <- model.matrix(UNITPRICE~.,data=test)[,-1]
y_train <- train$UNITPRICE
y_test <- test$UNITPRICE

#### LINEAR REGRESSIONS ####
# Running simple linear model on training and predicting on test
# Currently uses all columns

# Calculate means and standard deviations using training data only
# Resolves anomaly with geography of Barcelona leading to multicllinearity with square
lat_mean <- mean(train$LAT)
lat_sd   <- sd(train$LAT)
lon_mean <- mean(train$LON)
lon_sd   <- sd(train$LON)

# Standardise coordinates and recalculate polynomial and interaction terms
standardise_spatial <- function(data) {
  data |> mutate(
    LAT = (LAT - lat_mean) / lat_sd,
    LON = (LON - lon_mean) / lon_sd,
    LAT2 = LAT^2,
    LON2 = LON^2)
}

# Separate datasets for OLS only
train_lm <- standardise_spatial(train)
test_lm  <- standardise_spatial(test)

regression <- lm(UNITPRICE ~ ., data = train_lm)
summary(regression)

predict_lm <- predict(regression, newdata = test_lm)

results[["linear_base"]] <- data.frame(
  actual = y_test,
  predicted = as.numeric(predict_lm),
  residual = y_test - as.numeric(predict_lm),
  squared_error = (y_test - as.numeric(predict_lm))^2
)
#### LASSO/RIDGE ####  - FOR LASSO WE CAN INTRODUCE ALL INTERACTIONS
# Alpha = 0 is ridge, 1 LASSO

# Adding interactions for area and neighbourhoods
x_train_glm <- model.matrix(UNITPRICE ~ . + CONSTRUCTEDAREA:NEIGHBORHOOD +
                            NEIGHBORHOOD:CONDITION + CONSTRUCTEDAREA^2, data = train)[, -1]
x_test_glm  <- model.matrix(UNITPRICE ~ . + CONSTRUCTEDAREA:NEIGHBORHOOD +
                              NEIGHBORHOOD:CONDITION + CONSTRUCTEDAREA^2, data = test)[, -1]

alphas <- c(0, 0.25, 0.5, 0.75, 1)
fits    <- list()   

# So we get the same folds from every CV
foldid <- sample(rep(1:n_folds, length.out = nrow(x_train)))

for(i in alphas){
  # Storing in dictionary so we can pull
  key <- paste0("LASSO_RIDGE_Alpha:", i)
  fits[[key]] <- cv.glmnet(x_train_glm,y_train,alpha=i,foldid=foldid)
  
  #Using 1 SE away values
  pred <- as.numeric(predict(fits[[key]], newx = x_test_glm, s = "lambda.1se"))
  
  # Figuring out which variables were dropped
  coefs <- coef(fits[[key]], s = "lambda.1se")
  dropped_vars <- rownames(coefs)[
    as.vector(coefs) == 0
  ]
  dropped_vars <- setdiff(dropped_vars, "(Intercept)")
  
  cat("\n----------------------------------\n")
  cat("Regression:", key, "\n")
  cat("Number of variables dropped:", length(dropped_vars), "\n")
  cat("Dropped variables:\n")
  if (length(dropped_vars) > 0) {
    print(dropped_vars)
  } else {
    cat("None\n")
  }
  
  results[[key]] <- data.frame(
    actual    = y_test,
    predicted = as.numeric(pred),
    residual = y_test - as.numeric(pred),
    squared_error = (y_test - as.numeric(pred))^2
  )
}

#### XGboosting #### 

# Removing interaction/cubic terms
spatial_terms <- c("LAT2", "LON2", "LAT3", "LON3",
                   "LAT_LON", "LAT_LON2", "LAT_LON3")

train_xgb <- train |> select(-any_of(spatial_terms))
test_xgb  <- test  |> select(-any_of(spatial_terms))

dtrain <- xgb.DMatrix(
  data = train_xgb |> select(-UNITPRICE),
  label = train_xgb$UNITPRICE,
  enable_categorical = TRUE
)

dtest <- xgb.DMatrix(
  data = test_xgb |> select(-UNITPRICE),
  label = test_xgb$UNITPRICE,
  enable_categorical = TRUE
)

# Same folds as penalised regressions
folds <- split(seq_len(nrow(train_xgb)), foldid)

nthread <- max(1, parallel::detectCores() - 1)

# Hyperparameter grid
depths <- c(3, 6, 9, 12)
etas <- c(0.005, 0.01, 0.05, 0.10, 0.30)

results_xgb <- list()
cv_history <- list()

# Cross-validation over maximum depth and eta
for (depth in depths) {
  for (eta in etas) {
    cv <- xgb.cv(
      params = list(
        objective = "reg:squarederror",
        eval_metric = "rmse",
        eta = eta,
        max_depth = depth,
        min_child_weight = 5,
        subsample = 0.8,
        colsample_bytree = 0.8,
        lambda = 1,
        alpha = 0,
        tree_method = "hist",
        nthread = nthread
      ),
      data = dtrain,
      nrounds = 5000,
      folds = folds,
      early_stopping_rounds = 50,
      verbose = 0
    )
    
    ev <- as.data.frame(cv$evaluation_log)
    
    best_round <- which.min(ev$test_rmse_mean)
    
    key <- paste(depth, eta, sep = "_")
    
    results_xgb[[key]] <- data.frame(
      max_depth = depth,
      eta = eta,
      nrounds = best_round,
      cv_rmse = ev$test_rmse_mean[best_round]
    )
    
    # Retain full CV history for plotting
    cv_history[[key]] <- data.frame(
      max_depth = depth,
      eta = eta,
      nrounds = seq_len(nrow(ev)),
      cv_rmse = ev$test_rmse_mean
    )
    
    cat(
      "Depth:", depth,
      "| Eta:", eta,
      "| RMSE:", round(ev$test_rmse_mean[best_round], 4),
      "| Rounds:", best_round, "\n"
    )
  }
}

# Select best depth, eta and number of rounds
results_xgb <- bind_rows(results_xgb)
cv_history <- bind_rows(cv_history)

best <- results_xgb |> arrange(cv_rmse) |> slice(1)

print(results_xgb)
print(best)

#### Visualising hyperparameter selection ####
#### XGBoost hyperparameter selection ####

xgboost_tune <- ggplot(
  cv_history,
  aes(x = nrounds, y = cv_rmse, colour = factor(eta))
) +
  geom_line(linewidth = 0.6) +
  geom_point(
    data = results_xgb,
    size = 1.8
  ) +
  geom_point(
    data = best,
    colour = "black",
    shape = 1,
    size = 3.5,
    stroke = 0.8
  ) +
  facet_wrap(
    ~ max_depth,
    nrow = 1,
    labeller = labeller(
      max_depth = function(x) paste("Depth:", x)
    )
  ) +
  scale_x_log10(
    breaks = c(1, 10, 100, 1000),
    labels = c("1", "10", "100", "1000")
  ) +
  scale_colour_manual(
    values = c(
      "0.005" = jonas_purple,
      "0.01"  = jonas_blue,
      "0.05"  = jonas_teal,
      "0.1"   = jonas_green,
      "0.3"   = jonas_orange
    )
  ) +
  labs(
    x = "Number of boosting rounds (log scale)",
    y = "Cross-validated RMSE (€/m²)",
    colour = "Learning rate"
  )

print(xgboost_tune)

ggsave(
  filename = "output/xgboost_tune.png",
  plot = xgboost_tune,
  width = 8.3,
  height = 3
)
#### Refit on full training sample ####

xgb_fit <- xgb.train(
  params = list(
    objective = "reg:squarederror",
    eta = best$eta,
    max_depth = best$max_depth,
    min_child_weight = 5,
    subsample = 0.8,
    colsample_bytree = 0.8,
    lambda = 1,
    alpha = 0,
    tree_method = "hist",
    nthread = nthread
  ),
  data = dtrain,
  nrounds = best$nrounds
)

# Test predictions
pred <- predict(xgb_fit, dtest)

results[["xgb"]] <- data.frame(
  actual = y_test,
  predicted = pred,
  residual = y_test - pred,
  squared_error = (y_test - pred)^2
)

# Saving predictions:
write_csv(results[["linear_base"]], "output/ols_predictions.csv")
write_csv(results[["LASSO_RIDGE_Alpha:1"]], "output/lasso_predictions.csv")
write_csv(results[["xgb"]], "output/xgboost_predictions.csv")

#### XGBoost variable importance ####
importance <- xgb.importance(model = xgb_fit)

# Rename spatial predictors
importance <- importance |>
  mutate(Feature = recode(Feature,
                          "LAT" = "Latitude",
                          "LON" = "Longitude"))

# Display top 10 predictors
print(head(importance, 10))

# Plot variable importance
xgboost_importance <- xgb.ggplot.importance(
  importance_matrix = importance,
  top_n = 10,
  measure = "Gain",
  n_clusters = 1
) +
  labs(
    title = "XGBoost feature importance",
    x = "Relative gain",
    y = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(xgboost_importance)

ggsave(
  "output/xgboost_importance.png",
  plot = xgboost_importance,
  width = 8,
  height = 6,
  dpi = 300
)

write.csv(
  importance |> head(10) |> select(Feature, Gain),
  file = "output/xgb_imp.csv",
  row.names = FALSE
)


#### Comparing results ####

results_all <- bind_rows(results, .id = "key")

comparison_all <- results_all |>
  group_by(key) |>
  summarise(
    n      = n(),
    MSE    = mean(squared_error),
    RMSE   = sqrt(MSE),
    MAE    = mean(abs(residual)),
    MedAE  = median(abs(residual)),
    MedAPE = median(abs(residual) / actual)
  ) |>
  arrange(RMSE)

comparison_all

#### Exploratory data Analysis: Figure 1 - Table of Summary Statistics ###
vars <- c("UNITPRICE", "CONSTRUCTEDAREA", "ROOMNUMBER", "BATHNUMBER",
          "HASTERRACE", "LONGITUDE", "LATITUDE", "CADCONSTRUCTIONYEAR")

labels <- c(
  UNITPRICE           = "Unit price (\\texteuro/m$^2$)",
  CONSTRUCTEDAREA     = "Area (m$^2$)",
  ROOMNUMBER          = "Rooms",
  BATHNUMBER          = "Bathrooms",
  HASTERRACE          = "Terrace (0/1)",
  LONGITUDE           = "LONgitude",
  LATITUDE            = "Latitude",
  CADCONSTRUCTIONYEAR = "Construction year"
)

digits <- c(UNITPRICE = 0, CONSTRUCTEDAREA = 1, ROOMNUMBER = 2, BATHNUMBER = 2,
            HASTERRACE = 2, LONGITUDE = 4, LATITUDE = 4, CADCONSTRUCTIONYEAR = 0)

fmt <- function(x, d, sep = ",") formatC(x, format = "f", digits = d, big.mark = sep)

compact <- df |>
  select(all_of(vars)) |>
  pivot_longer(everything(), names_to = "var") |>
  group_by(var) |>
  summarise(Mean = mean(value), SD = sd(value), Median = median(value),
            .groups = "drop") |>
  arrange(match(var, vars)) |>
  rowwise() |>
  mutate(
    sep = if (var == "CADCONSTRUCTIONYEAR") "" else ",",
    across(c(Mean, SD, Median), ~ fmt(.x, digits[[var]], sep)),
    Variable = labels[[var]]
  ) |>
  ungroup() |>
  select(Variable, Mean, SD, Median)

tab <- kbl(compact, format = "latex", booktabs = TRUE, escape = FALSE,
           align = "lrrr", linesep = "") |>
  pack_rows("Outcome", 1, 1) |>
  pack_rows("Dwelling", 2, 5) |>
  pack_rows("Location and age", 6, 8)

writeLines(as.character(tab), "summary_stats_compact.tex")

### Helper function for Pen Regression Tuning ###
 cv_curves <- imap_dfr(fits, function(f, key) {
   tibble(
     alpha  = as.numeric(sub("LASSO_RIDGE_Alpha:", "", key)),
     lambda = f$lambda,
     cvm    = f$cvm
   )
 }) |>
mutate(Alpha = factor(alpha))

 chosen <- imap_dfr(fits, function(f, key) {
   tibble(
     alpha  = as.numeric(sub("LASSO_RIDGE_Alpha:", "", key)),
     rule   = c("Minimum CV error", "1 SE rule (used)"),
     lambda = c(f$lambda.min, f$lambda.1se),
     cvm    = c(f$cvm[f$lambda == f$lambda.min],
                f$cvm[f$lambda == f$lambda.1se])
   )
 }) |>
   mutate(Alpha = factor(alpha))

####### TABLE 1 OLS ##########
#### OLS regression table: Training sample only ####
#### Baseline OLS regression table ####

s <- summary(regression)
ct <- as.data.frame(s$coefficients)

labels <- c(
  CONSTRUCTEDAREA         = "Area (m$^2$)",
  ROOMNUMBER              = "Rooms",
  BATHNUMBER              = "Bathrooms",
  HASTERRACE              = "Terrace",
  HASLIFT                 = "Lift",
  HASAIRCONDITIONING      = "Air conditioning",
  HASPARKINGSPACE         = "Parking space",
  CADCONSTRUCTIONYEAR     = "Construction year",
  DISTANCE_TO_CITY_CENTER = "Distance to city centre",
  DISTANCE_TO_METRO       = "Distance to metro"
)

fmt <- function(x) formatC(x, format = "f", digits = 3)

stars <- function(p) {
  ifelse(p < 0.001, "$^{***}$",
         ifelse(p < 0.01, "$^{**}$",
                ifelse(p < 0.05, "$^{*}$", "")))
}

# Generate coefficient rows
body <- sapply(names(labels), function(v) {
  paste0(
    labels[v], " & ",
    fmt(ct[v, "Estimate"]),
    stars(ct[v, "Pr(>|t|)"]), " & ",
    fmt(ct[v, "Std. Error"]), "\\\\"
  )
})

# Construct LaTeX table
lines <- c(
  "\\begin{tabular}{lrr}",
  "\\toprule",
  "Variable & Estimate & Std. error \\\\",
  "\\midrule",
  body,
  "\\midrule",
  "Neighbourhood dummies & \\multicolumn{2}{c}{Yes} \\\\",
  "Latitude and longitude (and square terms) & \\multicolumn{2}{c}{Yes} \\\\",
  "\\midrule",
  paste0("Observations & \\multicolumn{2}{c}{",
         format(nobs(regression), big.mark = ","), "} \\\\"),
  paste0("$R^2$ & \\multicolumn{2}{c}{",
         fmt(s$r.squared), "} \\\\"),
  paste0("Adjusted $R^2$ & \\multicolumn{2}{c}{",
         fmt(s$adj.r.squared), "} \\\\"),
  "\\bottomrule",
  "\\end{tabular}"
)

writeLines(lines, "regression_table.tex")

cat(lines, sep = "\n")



#### Penalised regression: Lambda tuning ####

lambda_plot <- ggplot(
  cv_curves,
  aes(x = lambda, y = MSE, colour = factor(alpha))
) +
  geom_line(linewidth = 0.6) +
  geom_point(
    data = chosen,
    aes(shape = Rule),
    size = 2
  ) +
  scale_x_log10(
    labels = scales::label_number()
  ) +
  scale_y_continuous(
    labels = scales::label_comma()
  ) +
  scale_colour_manual(
    values = c(
      "0"    = jonas_purple,
      "0.25" = jonas_blue,
      "0.5"  = jonas_teal,
      "0.75" = jonas_green,
      "1"    = jonas_orange
    ),
    labels = c("0 (Ridge)", "0.25", "0.50", "0.75", "1 (LASSO)")
  ) +
  scale_shape_manual(
    values = c("Minimum CV MSE" = 1, "One-SE rule" = 16)
  ) +
  labs(
    x = expression(lambda ~ "(log scale)"),
    y = "Cross-validated MSE",
    colour = expression(alpha),
    shape = NULL
  ) +
  guides(
    colour = guide_legend(order = 1, nrow = 1),
    shape = guide_legend(order = 2, nrow = 1)
  ) +
  (theme_get() %+replace% theme(
    axis.title.x = element_text(family = "serif"),
    legend.title = element_text(family = "serif"),
    legend.text = element_text(family = "serif", size = 9),
    legend.position = "bottom",
    legend.box = "vertical",
    legend.spacing.y = grid::unit(0, "cm"),
    plot.margin = ggplot2::margin(t = 5, r = 15, b = 5, l = 5)
  ))

print(lambda_plot)

ggsave(
  filename = "output/lambda_tuning.png",
  plot = lambda_plot,
  width = 5.5,
  height = 5
)

# Export graph information
write.csv(cv_curves, "data/jonas_lambda_tuning.csv", row.names = FALSE)
write.csv(chosen, "data/jonas_lambda_selected.csv", row.names = FALSE)


### EXTRA GRAPHS BELOW  - NOT INCLUDED ###
# 
# #### Exploratory data Analysis: Figure 2 - Map of Unit Prices ####
# library(dplyr)
# library(ggplot2)
# library(sf)
# library(scales)
# library(idealista18)
# 
# # Same cleaning as before, keeping geometry
# sales_sf <- BarceLONa_Sale |>
#   filter(CONSTRUCTEDAREA > 20, CONSTRUCTEDAREA < 500) |>
#   filter(PERIOD == max(PERIOD))   # one period only, so repeat listings don't overplot
# 
# bcn_polys <- idealista18::BarceLONa_Polygons |>
#   st_transform(st_crs(sales_sf)) |>
#   select(NEIGHBOURHOOD = LOCATIONNAME)
# 
# # ---- Map 1: listing-level points ----
# p_points <- ggplot() +
#   geom_sf(data = bcn_polys, fill = "grey95", colour = "grey70", linewidth = 0.2) +
#   geom_sf(data = sales_sf, aes(colour = UNITPRICE), size = 0.7, alpha = 0.7) +
#   scale_colour_viridis_c(
#     option = "magma", direction = -1,
#     labels = label_comma(suffix = " €"),
#     limits = quantile(sales_sf$UNITPRICE, c(0.01, 0.99)),  # trim extremes
#     oob = squish,
#     name = "Unit price\n(€/m²)"
#   ) +
#   labs(
#     title = "Asking price per m² across BarceLONa",
#     caption = "Source: idealista18. Colour scale trimmed at the 1st and 99th percentiles."
#   ) +
#   theme_void() +
#   theme(plot.title = element_text(face = "bold"),
#         legend.position = "right")
# 
# p_points
# 
# # ---- Map 2: neighbourhood median ----
# hood_med <- sales_sf |>
#   st_join(bcn_polys) |>
#   st_drop_geometry() |>
#   group_by(NEIGHBOURHOOD) |>
#   summarise(median_price = median(UNITPRICE), n = n(), .groups = "drop")
# 
# p_hood <- bcn_polys |>
#   left_join(hood_med, by = "NEIGHBOURHOOD") |>
#   ggplot() +
#   geom_sf(aes(fill = median_price), colour = "white", linewidth = 0.2) +
#   scale_fill_viridis_c(
#     option = "magma", direction = -1,
#     labels = label_comma(suffix = " €"),
#     na.value = "grey90",
#     name = "Median\nunit price"
#   ) +
#   labs(
#     title = "Median asking price per m² by neighbourhood",
#     caption = "Source: idealista18."
#   ) +
#   theme_void() +
#   theme(plot.title = element_text(face = "bold"))
# 
# p_hood
# 
# ggsave("map_points.png", p_points, width = 8, height = 7, dpi = 300)
# ggsave("map_neighbourhood.png", p_hood, width = 8, height = 7, dpi = 300)
# 
# 
# #### Table 2: Baseline Linear Regression ####
# s  <- summary(regression)
# ct <- as.data.frame(s$coefficients)
# 
# groups <- list(
#   "Size and rooms" = c(
#     CONSTRUCTEDAREA = "Area (m$^2$)",
#     ROOMNUMBER      = "Rooms",
#     BATHNUMBER      = "Bathrooms",
#     ISSTUDIO        = "Studio"
#   ),
#   "Amenities" = c(
#     HASTERRACE         = "Terrace",
#     HASLIFT            = "Lift",
#     HASAIRCONDITIONING = "Air conditioning",
#     HASPARKINGSPACE    = "Parking space",
#     HASSWIMMINGPOOL    = "Swimming pool"
#   ),
#   "Building and location" = c(
#     CADCONSTRUCTIONYEAR     = "Construction year",
#     DISTANCE_TO_CITY_CENTER = "Distance to city centre",
#     DISTANCE_TO_METRO       = "Distance to metro"
#   )
# )
# 
# # ---- Formatting helpers ----
# fmt <- function(x) {
#   d   <- if (abs(x) >= 1000) 0 else if (abs(x) >= 100) 1 else if (abs(x) >= 1) 2 else 3
#   out <- formatC(abs(x), format = "f", digits = d, big.mark = ",")
#   if (x < 0) paste0("$-$", out) else out
# }
# stars <- function(p) if (p < 0.001) "$^{***}$" else if (p < 0.01) "$^{**}$" else if (p < 0.05) "$^{*}$" else ""
# fmt_int <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")
# 
# # ---- Cell builders (each returns one panel's 3 columns) ----
# coef_cell <- function(var, label) {
#   if (!var %in% rownames(ct)) stop("Coefficient not found in model: ", var)
#   r <- ct[var, ]
#   paste0("\\hspace{1em}", label, " & ",
#          fmt(r[["Estimate"]]), stars(r[["Pr(>|t|)"]]), " & ",
#          fmt(r[["Std. Error"]]))
# }
# hdr_cell  <- function(g) paste0("\\multicolumn{3}{l}{\\textbf{", g, "}}")
# stat_cell <- function(label, value) paste0(label, " & \\multicolumn{2}{r}{", value, "}")
# 
# group_cells <- function(g) mapply(coef_cell, names(groups[[g]]), groups[[g]], USE.NAMES = FALSE)
# 
# # ---- Model statistics ----
# mse_test <- mean(results[["linear_base"]]$squared_error)
# n_test   <- nrow(results[["linear_base"]])
# 
# # ---- Left panel: size and building; right panel: amenities and model details ----
# left <- c(hdr_cell("Size and rooms"),          group_cells("Size and rooms"),
#           hdr_cell("Building and location"),   group_cells("Building and location"))
# 
# right <- c(hdr_cell("Amenities"), group_cells("Amenities"),
#            stat_cell("Neighbourhood FE", "Yes"),
#            stat_cell("Period FE", "Yes"),
#            stat_cell("Observations (train)", fmt_int(nobs(regression))),
#            stat_cell("$R^2$ (train)", formatC(s$r.squared, format = "f", digits = 3)))
# 
# rows <- paste0(left, " & ", right, "\\\\")
# 
# # Spacing and rule positions
# i1 <- length(groups[["Size and rooms"]]) + 1        # last row of the first left block
# stopifnot(i1 + 1 == length(groups[["Amenities"]]) + 1)  # right block ends where left header sits
# 
# body <- c(rows[1:i1],
#           "\\addlinespace[0.3em]",
#           rows[i1 + 1],
#           "\\cmidrule(l){4-6}",
#           rows[(i1 + 2):length(rows)])
# 
# lines <- c(
#   "\\begin{tabular}[t]{lrr@{\\hspace{2em}}lrr}",
#   "\\toprule",
#   "Variable & Estimate & Std. error & Variable & Estimate & Std. error\\\\",
#   "\\midrule",
#   body,
#   "\\midrule",
#   paste0(stat_cell("Observations (test)", fmt_int(n_test)), " & ",
#          stat_cell("Out-of-sample MSE",   fmt_int(mse_test)), "\\\\"),
#   "\\bottomrule",
#   "\\end{tabular}"
# )
# 
# writeLines(lines, "regression_table.tex")
# 
# ### Calculating the impact of neighbourhood FE in our linear model ###
# # With neighbourhood FE: the model you already fitted
# fit_fe   <- lm(UNITPRICE ~ ., data = train)
# 
# # Without neighbourhood FE: same variables, neighbourhood dropped
# fit_nofe <- lm(UNITPRICE ~ . - NEIGHBOURHOOD, data = train)
# 
# perf <- function(fit, label) {
#   pred <- predict(fit, newdata = test)
#   sse  <- sum((test$UNITPRICE - pred)^2)
#   sst  <- sum((test$UNITPRICE - mean(train$UNITPRICE))^2)
#   data.frame(
#     Model         = label,
#     R2_train      = summary(fit)$r.squared,
#     AdjR2_train   = summary(fit)$adj.r.squared,
#     R2_test       = 1 - sse / sst,
#     MSE_test      = sse / nrow(test),
#     RMSE_test     = sqrt(sse / nrow(test))
#   )
# }
# 
# comparison_fe <- bind_rows(
#   perf(fit_fe,   "With neighbourhood FE"),
#   perf(fit_nofe, "Without neighbourhood FE")
# )
# 
# comparison_fe |>
#   mutate(across(starts_with("R2") | starts_with("AdjR2"), ~ round(.x, 3)),
#          across(c(MSE_test, RMSE_test), ~ round(.x, 0)))
# 
# ### Figure 2 - Selecting Lambda from our Error ###
# library(dplyr)
# library(ggplot2)
# library(purrr)
# 
# cv_curves <- imap_dfr(fits, function(f, key) {
#   tibble(
#     alpha  = as.numeric(sub("LASSO_RIDGE_Alpha:", "", key)),
#     lambda = f$lambda,
#     cvm    = f$cvm
#   )
# }) |>
#   mutate(Alpha = factor(alpha))
# 
# # Points at the chosen lambdas, with their CV error read off each curve
# chosen <- imap_dfr(fits, function(f, key) {
#   tibble(
#     alpha  = as.numeric(sub("LASSO_RIDGE_Alpha:", "", key)),
#     rule   = c("Minimum CV error", "1 SE rule (used)"),
#     lambda = c(f$lambda.min, f$lambda.1se),
#     cvm    = c(f$cvm[f$lambda == f$lambda.min],
#                f$cvm[f$lambda == f$lambda.1se])
#   )
# }) |>
#   mutate(Alpha = factor(alpha))
# 
# p_lambda <- ggplot(cv_curves, aes(x = lambda, y = cvm, colour = Alpha)) +
#   geom_line(linewidth = 0.7) +
#   geom_point(data = chosen, aes(shape = rule), size = 2.8, stroke = 0.9,
#              fill = "white") +
#   scale_x_log10() +
#   scale_colour_viridis_d(option = "viridis", end = 0.9,
#                          labels = c("0 (ridge)", "0.25", "0.5", "0.75", "1 (LASSO)"),
#                          name = expression(alpha)) +
#   scale_shape_manual(values = c("Minimum CV error" = 21, "1 SE rule (used)" = 19),
#                      name = NULL) +
#   labs(
#     x = expression(lambda ~ "(log scale)"),
#     y = "Cross-validated MSE",
#     title = "Selecting lambda for penalised regressions",
#     caption = paste0(n_folds, "-fold CV. Markers show the selected lambda for each alpha.")
#   ) +
#   theme_minimal() +
#   theme(plot.title = element_text(face = "bold"),
#         legend.position = "right")
# 
# p_lambda
# ggsave("lambda_selection.png", p_lambda, width = 8, height = 5.5, dpi = 300)
# 
# ### Table 2 - Comparing Results of Penalised Linear Regressions to baseline ###
# keys <- c("linear_base", paste0("LASSO_RIDGE_Alpha:", alphas,"xgb"))
# 
# model_labels <- c(
#   "OLS (baseline)",
#   "Ridge ($\\alpha = 0$)",
#   "Elastic net ($\\alpha = 0.25$)",
#   "Elastic net ($\\alpha = 0.5$)",
#   "Elastic net ($\\alpha = 0.75$)",
#   "LASSO ($\\alpha = 1$)",
#   "XGBoosting"
# )
# 
# sst <- sum((y_test - mean(y_train))^2)   # for R^2 calculation
# 
# rows <- lapply(seq_aLONg(keys), function(i) {
#   r <- results[[keys[i]]]
#   if (keys[i] == "linear_base") {
#     lam <- NA_real_
#     k   <- sum(!is.na(coef(regression))) - 1   # excl. intercept
#   } else {
#     f   <- fits[[keys[i]]]
#     lam <- f$lambda.1se
#     k   <- sum(as.matrix(coef(f, s = "lambda.1se"))[-1, ] != 0)
#   }
#   data.frame(Model  = model_labels[i],          # <- was labels[i]
#              MSE    = mean(r$squared_error),
#              R2     = 1 - sum(r$squared_error) / sst,
#              Lambda = lam,
#              K      = k)
# })
# comp <- bind_rows(rows)
# 
# fmt_int <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")
# 
# body <- paste0(
#   comp$Model, " & ",
#   fmt_int(comp$MSE), " & ",
#   formatC(comp$R2, format = "f", digits = 3), " & ",
#   ifelse(is.na(comp$Lambda), "--",
#          formatC(comp$Lambda, format = "f", digits = 2)), " & ",
#   comp$K, "\\\\"
# )
# 
# lines <- c(
#   "\\begin{tabular}[t]{lrrrr}",
#   "\\toprule",
#   "Model & MSE & $R^2$ & $\\lambda_{1se}$ & Non-zero\\\\",
#   "\\midrule",
#   body,
#   "\\bottomrule",
#   "\\end{tabular}"
# )
# writeLines(lines, "penalised_comparison.tex")
# comp
# 
# ## Xgboosting
# 
# library(rpart)
# library(rpart.plot)
# 
# #### Single decision tree ####
# 
# # Train one regression tree
# tree_model <- rpart(
#   UNITPRICE ~ .,
#   data = train_xgb,
#   method = "anova",
#   control = rpart.control(
#     maxdepth = 4,
#     minsplit = 30,
#     minbucket = 10,
#     cp = 0,
#     xval = 0
#   )
# )
# 
# # Plot tree with simplified neighbourhood labels
# rpart.plot(
#   tree_model,
#   type = 2,
#   extra = 101,
#   fallen.leaves = TRUE,
#   box.palette = "Blues",
#   tweak = 1.1,
#   cex = 0.8,
#   split.fun = function(x, labs, digits, varlen, faclen) {
#     labs <- ifelse(
#       grepl("NEIGHBORHOOD", labs, ignore.case = TRUE),
#       "Neighbourhood group",
#       labs
#     )
#     labs
#   }
# )
