#source("R/config.r")
set.seed(123)
devtools::install_github("paezha/idealista18")

library(dplyr) 
library(ggplot2) 
library(idealista18) 
library(sf) 
library(skimr) 
library(glmnet)
library(xgboost)

# Parameters
training_split <- 0.8 #Share of data to be used on training
n_folds <- 10 # For LASSO/RIDGE
results <- list() # Will return list

# Getting polygons to support identifying neighbourhood fixed effects
bcn_polys <- idealista18::Barcelona_Polygons |>
  st_transform(st_crs(Barcelona_Sale)) |>      # match the CRS of the sales points
  select(NEIGHBOURHOOD = LOCATIONNAME) 

# Using Viktor's cleaned data

df <- read.csv("/Users/thomaswalker/Downloads/house-price-prediction-main/data/barcelona_listings.csv")

# Splitting and leakage control
df <- df %>% mutate(row_id = row_number()) %>%  #Adding row id for sample select
  select(-PRICE,-CONSTRUCTIONYEAR, -FLOORCLEAN) %>% 
  filter(CONSTRUCTEDAREA<500, CONSTRUCTEDAREA>20) #CONSTRAINING SIZES

ids      <- unique(df$ASSETID)
test_ids <- sample(ids, round((1 - training_split) * length(ids)))
test     <- df |> filter(ASSETID %in% test_ids)
train    <- df |> filter(!ASSETID %in% test_ids)

df <- df |>
  st_as_sf(coords = c("LONGITUDE", "LATITUDE"), crs = 4326, remove = FALSE) |>
  st_transform(st_crs(bcn_polys)) |>
  st_join(bcn_polys, join = st_within) |>
  st_drop_geometry() 

n_unmatched <- sum(is.na(df$NEIGHBOURHOOD))
cat("Listings not matched to a neighbourhood:", n_unmatched,
    sprintf("(%.2f%% of %s)\n", 100 * n_unmatched / nrow(df),
            format(nrow(df), big.mark = ",")))

df <- df |> filter(!is.na(NEIGHBOURHOOD)) |> select(-ASSETID)   # drop unmatched listings
# Quick skimr readout on the filtered data
df %>% skim()

# Splitting the data into testing and training
train <- df |> slice_sample(prop = training_split)
test  <- anti_join(df, train, by = "row_id")
train <- select(train, -row_id)
test  <- select(test, -row_id)

# Prepping X to be in matrices form
x_train <- model.matrix(UNITPRICE~.,data=train)[,-1]
x_test <- model.matrix(UNITPRICE~.,data=test)[,-1]
y_train <- train$UNITPRICE
y_test <- test$UNITPRICE

# Showing dimensions of the test data
cat("x_train:", dim(x_train), "\n")
cat("x_test: ", dim(x_test), "\n")
cat("y_train:", length(y_train), "\n")
cat("y_test: ", length(y_test), "\n")

#### LINEAR REGRESSIONS ####
# Running simple linear model on training and predicting on test
# Currently uses all columns

regression <- lm(UNITPRICE~., data=train)
predict_lm <- predict(regression,test)

results[["linear_base"]] <- data.frame(
  actual    = y_test,
  predicted = as.numeric(predict_lm),
  residual = y_test - as.numeric(predict_lm),
  squared_error = (y_test - as.numeric(predict_lm))^2
)

## Using a log transformation of price ##
regression_log <- lm(log(UNITPRICE) ~ . , data = train)
# Transforming back to euros so we can compare
predict_lm_log <- exp(predict(regression_log,test))

results[["log"]] <- data.frame(
  actual    = y_test,
  predicted = as.numeric(predict_lm_log),
  residual = y_test - as.numeric(predict_lm_log),
  squared_error = (y_test - as.numeric(predict_lm_log))^2
)

#### LASSO/RIDGE ####  - FOR LASSO WE CAN INTRODUCE ALL INTERACTIONS
# Alpha = 0 is ridge, 1 LASSO
alphas <- c(0, 0.25, 0.5, 0.75, 1)
fits    <- list()   
for(i in alphas){
  # Storing in dictionary so we can pull
  key <- paste0("LASSO_RIDGE_Alpha:", i)
  fits[[key]] <- cv.glmnet(x_train,y_train,alpha=i,nfolds=n_folds)
  
  #Using 1 SE away values
  pred <- as.numeric(predict(fits[[key]], newx = x_test, s = "lambda.1se"))
  
  results[[key]] <- data.frame(
    actual    = y_test,
    predicted = as.numeric(pred),
    residual = y_test - as.numeric(pred),
    squared_error = (y_test - as.numeric(pred))^2
  )
}

# Trying gboosting on raw price
library(xgboost)
library(dplyr)

dtrain  <- xgb.DMatrix(as.matrix(x_train), label = y_train)
folds   <- split(sample(nrow(x_train)), rep(1:n_folds, length.out = nrow(x_train)))
nthread <- max(1, parallel::detectCores() - 1)

# ---- 1. Random search (fixed eta for speed) ---------------------------------
n_iter <- 40
search <- tibble(
  max_depth        = sample(3:9, n_iter, replace = TRUE),
  min_child_weight = round(2^runif(n_iter, 0, 6)),       # 1 to 64
  subsample        = runif(n_iter, 0.5, 1),
  colsample_bytree = runif(n_iter, 0.4, 1),
  lambda           = 10^runif(n_iter, -1, 2),            # 0.1 to 100
  alpha            = 10^runif(n_iter, -3, 1),            # 0.001 to 10
  gamma            = 10^runif(n_iter, -3, 1)
)

run_cv <- function(p, eta = 0.1, nrounds = 3000) {
  params <- c(as.list(p), list(
    objective = "reg:squarederror", eval_metric = "rmse",
    eta = eta, tree_method = "hist", nthread = nthread
  ))
  cv <- xgb.cv(params = params, data = dtrain, nrounds = nrounds, folds = folds,
               early_stopping_rounds = 50, verbose = 0)
  ev  <- as.data.frame(cv$evaluation_log)
  col <- grep("^test_.*_mean$", names(ev), value = TRUE)[1]
  i   <- which.min(ev[[col]])
  list(rmse = ev[[col]][i], nrounds = i, sd = ev[[sub("_mean", "_std", col)]][i])
}

res <- lapply(seq_len(n_iter), function(i) {
  r <- run_cv(search[i, ])
  message(sprintf("%2d/%d  RMSE %.4f  rounds %d", i, n_iter, r$rmse, r$nrounds))
  r
})
search$cv_rmse <- sapply(res, `[[`, "rmse")
search$cv_sd   <- sapply(res, `[[`, "sd")
search$nrounds <- sapply(res, `[[`, "nrounds")

best <- search |> arrange(cv_rmse) |> slice(1)
print(search |> arrange(cv_rmse) |> head(5))

# ---- 2. Re-tune nrounds with a lower eta ------------------------------------
final_eta <- 0.02
r_final   <- run_cv(best[, names(search)[1:7]], eta = final_eta, nrounds = 10000)
cat("Final CV RMSE:", r_final$rmse, " nrounds:", r_final$nrounds, "\n")

# ---- 3. Refit on full training set and predict ------------------------------
final_params <- c(as.list(best[, names(search)[1:7]]), list(
  objective = "reg:squarederror", eval_metric = "rmse",
  eta = final_eta, tree_method = "hist", nthread = nthread
))
# small bump since the final model sees ~1/(k-1) more data than each CV fit
final_n <- round(r_final$nrounds * (1 + 1 / (n_folds - 1)))
xgb_fit <- xgb.train(params = final_params, data = dtrain, nrounds = final_n)

results[["xgb"]] <- data.frame(
  actual    = y_test,
  predicted = predict(xgb_fit, as.matrix(x_test))
) |> mutate(residual = actual - predicted, squared_error = residual^2)


# Comparing results
results_all <- bind_rows(results, .id = "key")

comparison_all <- results_all |>
  group_by(key) |>
  summarise(
    n     = n(),
    MSE   = mean(squared_error),
    RMSE  = sqrt(MSE),
    MAE   = mean(abs(residual)),
    MedAE = median(abs(residual)),
    MedAPE = median(abs(residual) / actual)
  ) |>
  arrange(MAE)
comparison_all

#### Exploratory data Analysis: Figure 1 - Table of Summary Statistics ###
library(dplyr)
library(tidyr)
library(kableExtra)

vars <- c("UNITPRICE", "CONSTRUCTEDAREA", "ROOMNUMBER", "BATHNUMBER",
          "HASTERRACE", "LONGITUDE", "LATITUDE", "CADCONSTRUCTIONYEAR")

labels <- c(
  UNITPRICE           = "Unit price (\\texteuro/m$^2$)",
  CONSTRUCTEDAREA     = "Area (m$^2$)",
  ROOMNUMBER          = "Rooms",
  BATHNUMBER          = "Bathrooms",
  HASTERRACE          = "Terrace (0/1)",
  LONGITUDE           = "Longitude",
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

#### Exploratory data Analysis: Figure 2 - Map of Unit Prices ####
library(dplyr)
library(ggplot2)
library(sf)
library(scales)
library(idealista18)

# Same cleaning as before, keeping geometry
sales_sf <- Barcelona_Sale |>
  filter(CONSTRUCTEDAREA > 20, CONSTRUCTEDAREA < 500) |>
  filter(PERIOD == max(PERIOD))   # one period only, so repeat listings don't overplot

bcn_polys <- idealista18::Barcelona_Polygons |>
  st_transform(st_crs(sales_sf)) |>
  select(NEIGHBOURHOOD = LOCATIONNAME)

# ---- Map 1: listing-level points ----
p_points <- ggplot() +
  geom_sf(data = bcn_polys, fill = "grey95", colour = "grey70", linewidth = 0.2) +
  geom_sf(data = sales_sf, aes(colour = UNITPRICE), size = 0.7, alpha = 0.7) +
  scale_colour_viridis_c(
    option = "magma", direction = -1,
    labels = label_comma(suffix = " €"),
    limits = quantile(sales_sf$UNITPRICE, c(0.01, 0.99)),  # trim extremes
    oob = squish,
    name = "Unit price\n(€/m²)"
  ) +
  labs(
    title = "Asking price per m² across Barcelona",
    caption = "Source: idealista18. Colour scale trimmed at the 1st and 99th percentiles."
  ) +
  theme_void() +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "right")

p_points

# ---- Map 2: neighbourhood median ----
hood_med <- sales_sf |>
  st_join(bcn_polys) |>
  st_drop_geometry() |>
  group_by(NEIGHBOURHOOD) |>
  summarise(median_price = median(UNITPRICE), n = n(), .groups = "drop")

p_hood <- bcn_polys |>
  left_join(hood_med, by = "NEIGHBOURHOOD") |>
  ggplot() +
  geom_sf(aes(fill = median_price), colour = "white", linewidth = 0.2) +
  scale_fill_viridis_c(
    option = "magma", direction = -1,
    labels = label_comma(suffix = " €"),
    na.value = "grey90",
    name = "Median\nunit price"
  ) +
  labs(
    title = "Median asking price per m² by neighbourhood",
    caption = "Source: idealista18."
  ) +
  theme_void() +
  theme(plot.title = element_text(face = "bold"))

p_hood

ggsave("map_points.png", p_points, width = 8, height = 7, dpi = 300)
ggsave("map_neighbourhood.png", p_hood, width = 8, height = 7, dpi = 300)


#### Table 2: Baseline Linear Regression ####
s  <- summary(regression)
ct <- as.data.frame(s$coefficients)

groups <- list(
  "Size and rooms" = c(
    CONSTRUCTEDAREA = "Area (m$^2$)",
    ROOMNUMBER      = "Rooms",
    BATHNUMBER      = "Bathrooms",
    ISSTUDIO        = "Studio"
  ),
  "Amenities" = c(
    HASTERRACE         = "Terrace",
    HASLIFT            = "Lift",
    HASAIRCONDITIONING = "Air conditioning",
    HASPARKINGSPACE    = "Parking space",
    HASSWIMMINGPOOL    = "Swimming pool"
  ),
  "Building and location" = c(
    CADCONSTRUCTIONYEAR     = "Construction year",
    DISTANCE_TO_CITY_CENTER = "Distance to city centre",
    DISTANCE_TO_METRO       = "Distance to metro"
  )
)

# ---- Formatting helpers ----
fmt <- function(x) {
  d   <- if (abs(x) >= 1000) 0 else if (abs(x) >= 100) 1 else if (abs(x) >= 1) 2 else 3
  out <- formatC(abs(x), format = "f", digits = d, big.mark = ",")
  if (x < 0) paste0("$-$", out) else out
}
stars <- function(p) if (p < 0.001) "$^{***}$" else if (p < 0.01) "$^{**}$" else if (p < 0.05) "$^{*}$" else ""
fmt_int <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")

# ---- Cell builders (each returns one panel's 3 columns) ----
coef_cell <- function(var, label) {
  if (!var %in% rownames(ct)) stop("Coefficient not found in model: ", var)
  r <- ct[var, ]
  paste0("\\hspace{1em}", label, " & ",
         fmt(r[["Estimate"]]), stars(r[["Pr(>|t|)"]]), " & ",
         fmt(r[["Std. Error"]]))
}
hdr_cell  <- function(g) paste0("\\multicolumn{3}{l}{\\textbf{", g, "}}")
stat_cell <- function(label, value) paste0(label, " & \\multicolumn{2}{r}{", value, "}")

group_cells <- function(g) mapply(coef_cell, names(groups[[g]]), groups[[g]], USE.NAMES = FALSE)

# ---- Model statistics ----
mse_test <- mean(results[["linear_base"]]$squared_error)
n_test   <- nrow(results[["linear_base"]])

# ---- Left panel: size and building; right panel: amenities and model details ----
left <- c(hdr_cell("Size and rooms"),          group_cells("Size and rooms"),
          hdr_cell("Building and location"),   group_cells("Building and location"))

right <- c(hdr_cell("Amenities"), group_cells("Amenities"),
           stat_cell("Neighbourhood FE", "Yes"),
           stat_cell("Period FE", "Yes"),
           stat_cell("Observations (train)", fmt_int(nobs(regression))),
           stat_cell("$R^2$ (train)", formatC(s$r.squared, format = "f", digits = 3)))

rows <- paste0(left, " & ", right, "\\\\")

# Spacing and rule positions
i1 <- length(groups[["Size and rooms"]]) + 1        # last row of the first left block
stopifnot(i1 + 1 == length(groups[["Amenities"]]) + 1)  # right block ends where left header sits

body <- c(rows[1:i1],
          "\\addlinespace[0.3em]",
          rows[i1 + 1],
          "\\cmidrule(l){4-6}",
          rows[(i1 + 2):length(rows)])

lines <- c(
  "\\begin{tabular}[t]{lrr@{\\hspace{2em}}lrr}",
  "\\toprule",
  "Variable & Estimate & Std. error & Variable & Estimate & Std. error\\\\",
  "\\midrule",
  body,
  "\\midrule",
  paste0(stat_cell("Observations (test)", fmt_int(n_test)), " & ",
         stat_cell("Out-of-sample MSE",   fmt_int(mse_test)), "\\\\"),
  "\\bottomrule",
  "\\end{tabular}"
)

writeLines(lines, "regression_table.tex")

### Calculating the impact of neighbourhood FE in our linear model ###
# With neighbourhood FE: the model you already fitted
fit_fe   <- lm(UNITPRICE ~ ., data = train)

# Without neighbourhood FE: same variables, neighbourhood dropped
fit_nofe <- lm(UNITPRICE ~ . - NEIGHBOURHOOD, data = train)

perf <- function(fit, label) {
  pred <- predict(fit, newdata = test)
  sse  <- sum((test$UNITPRICE - pred)^2)
  sst  <- sum((test$UNITPRICE - mean(train$UNITPRICE))^2)
  data.frame(
    Model         = label,
    R2_train      = summary(fit)$r.squared,
    AdjR2_train   = summary(fit)$adj.r.squared,
    R2_test       = 1 - sse / sst,
    MSE_test      = sse / nrow(test),
    RMSE_test     = sqrt(sse / nrow(test))
  )
}

comparison_fe <- bind_rows(
  perf(fit_fe,   "With neighbourhood FE"),
  perf(fit_nofe, "Without neighbourhood FE")
)

comparison_fe |>
  mutate(across(starts_with("R2") | starts_with("AdjR2"), ~ round(.x, 3)),
         across(c(MSE_test, RMSE_test), ~ round(.x, 0)))

### Figure 2 - Selecting Lambda from our Error ###
library(dplyr)
library(ggplot2)
library(purrr)

cv_curves <- imap_dfr(fits, function(f, key) {
  tibble(
    alpha  = as.numeric(sub("LASSO_RIDGE_Alpha:", "", key)),
    lambda = f$lambda,
    cvm    = f$cvm
  )
}) |>
  mutate(Alpha = factor(alpha))

# Points at the chosen lambdas, with their CV error read off each curve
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

p_lambda <- ggplot(cv_curves, aes(x = lambda, y = cvm, colour = Alpha)) +
  geom_line(linewidth = 0.7) +
  geom_point(data = chosen, aes(shape = rule), size = 2.8, stroke = 0.9,
             fill = "white") +
  scale_x_log10() +
  scale_colour_viridis_d(option = "viridis", end = 0.9,
                         labels = c("0 (ridge)", "0.25", "0.5", "0.75", "1 (LASSO)"),
                         name = expression(alpha)) +
  scale_shape_manual(values = c("Minimum CV error" = 21, "1 SE rule (used)" = 19),
                     name = NULL) +
  labs(
    x = expression(lambda ~ "(log scale)"),
    y = "Cross-validated MSE",
    title = "Selecting lambda for penalised regressions",
    caption = paste0(n_folds, "-fold CV. Markers show the selected lambda for each alpha.")
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "right")

p_lambda
ggsave("lambda_selection.png", p_lambda, width = 8, height = 5.5, dpi = 300)

### Table 2 - Comparing Results of Penalised Linear Regressions to baseline ###
keys <- c("linear_base", paste0("LASSO_RIDGE_Alpha:", alphas))

model_labels <- c(
  "OLS (baseline)",
  "Ridge ($\\alpha = 0$)",
  "Elastic net ($\\alpha = 0.25$)",
  "Elastic net ($\\alpha = 0.5$)",
  "Elastic net ($\\alpha = 0.75$)",
  "LASSO ($\\alpha = 1$)"
)

sst <- sum((y_test - mean(y_train))^2)   # for R^2 calculation

rows <- lapply(seq_along(keys), function(i) {
  r <- results[[keys[i]]]
  if (keys[i] == "linear_base") {
    lam <- NA_real_
    k   <- sum(!is.na(coef(regression))) - 1   # excl. intercept
  } else {
    f   <- fits[[keys[i]]]
    lam <- f$lambda.1se
    k   <- sum(as.matrix(coef(f, s = "lambda.1se"))[-1, ] != 0)
  }
  data.frame(Model  = model_labels[i],          # <- was labels[i]
             MSE    = mean(r$squared_error),
             R2     = 1 - sum(r$squared_error) / sst,
             Lambda = lam,
             K      = k)
})
comp <- bind_rows(rows)

fmt_int <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")

body <- paste0(
  comp$Model, " & ",
  fmt_int(comp$MSE), " & ",
  formatC(comp$R2, format = "f", digits = 3), " & ",
  ifelse(is.na(comp$Lambda), "--",
         formatC(comp$Lambda, format = "f", digits = 2)), " & ",
  comp$K, "\\\\"
)

lines <- c(
  "\\begin{tabular}[t]{lrrrr}",
  "\\toprule",
  "Model & MSE & $R^2$ & $\\lambda_{1se}$ & Non-zero\\\\",
  "\\midrule",
  body,
  "\\bottomrule",
  "\\end{tabular}"
)
writeLines(lines, "penalised_comparison.tex")
comp

### Figure 3 - Tuning XGBOOST ###
library(xgboost)
library(dplyr)
library(purrr)
library(ggplot2)

### Figure - Selecting the XGBoost learning rate (eta) ###
etas        <- c(0.01, 0.025, 0.05, 0.1, 0.2, 0.3)
current_eta <- 0.05
n_rounds    <- 2000                      # your current budget
dtrain      <- xgb.DMatrix(data = x_train, label = y_train)

cv_results <- map(etas, function(e) {
  set.seed(123)                         # same folds for every eta
  xgb.cv(
    params = list(
      objective        = "reg:squarederror",
      eval_metric      = "rmse",
      eta              = e,
      max_depth        = 6,              # as in your fit
      subsample        = 0.8,
      colsample_bytree = 0.8
    ),
    data    = dtrain,
    nrounds = n_rounds,
    nfold   = 10,
    verbose = 0
  )
})
names(cv_results) <- etas

cv_curves <- imap_dfr(cv_results, function(res, e) {
  as.data.frame(res$evaluation_log) |>
    transmute(eta = as.numeric(e), iter, rmse = test_rmse_mean, se = test_rmse_std)
}) |>
  mutate(Eta = factor(eta),
         is_current = eta == current_eta)

best <- cv_curves |>
  group_by(Eta, eta) |>
  slice_min(rmse, n = 1, with_ties = FALSE) |>
  ungroup() |>
  mutate(converged = iter < n_rounds)   # FALSE = still improving at round 500

print(best |> select(eta, best_iter = iter, cv_rmse = rmse, cv_se = se, converged))

p_eta <- ggplot(cv_curves, aes(x = iter, y = rmse, colour = Eta)) +
  geom_line(aes(linewidth = is_current)) +
  geom_point(data = best, aes(shape = converged), size = 3, fill = "white") +
  scale_linewidth_manual(values = c(`FALSE` = 0.6, `TRUE` = 1.4), guide = "none") +
  scale_shape_manual(values = c(`TRUE` = 19, `FALSE` = 21),
                     labels = c(`TRUE` = "Minimum reached", `FALSE` = "Still improving at 500"),
                     name = NULL) +
  scale_colour_viridis_d(option = "viridis", end = 0.9, name = "Learning rate") +
  coord_cartesian(ylim = c(min(best$rmse), min(best$rmse) * 1.5)) +
  labs(
    x = "Boosting rounds",
    y = "Cross-validated RMSE (€/m²)",
    title = "Selecting the XGBoost learning rate",
    caption = "5-fold CV on the training set. Thick line is the current setting (eta = 0.05)."
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"), legend.position = "right")

p_eta
ggsave("xgb_learning_rate.png", p_eta, width = 8, height = 5.5, dpi = 300)
