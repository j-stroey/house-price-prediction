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

# Temporary data cleaning
df <- Barcelona_Sale |>
  st_join(bcn_polys, left = TRUE) %>% #Adding neighbour
  sf::st_drop_geometry() %>% 
  mutate(PERIOD=factor(PERIOD),
         row_id = row_number()) %>%  #Adding log area, sampling handle
  select(-ASSETID, -PRICE, -PARKINGSPACEPRICE,
         -ISPARKINGSPACEINCLUDEDINPRICE,
         -CONSTRUCTIONYEAR) %>% #Removing assetid, parking variables, construction year
  na.omit() %>% 
    filter(CONSTRUCTEDAREA<500, CONSTRUCTEDAREA>20) #CONSTRAINING SIZES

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
xgb_fit <- xgboost(data = x_train, label = y_train, nrounds = 500, eta = 0.05, max_depth = 6, subsample = 0.8, colsample_bytree = 0.8, verbose = 0)
results[["xgb"]] <- data.frame(
  actual = y_test, predicted = predict(xgb_fit, x_test)) |> mutate(residual = actual - predicted, squared_error = residual^2)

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
    FLOORCLEAN              = "Floor",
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

stopifnot(length(left) == length(right))   # panels must line up row by row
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

### Table 2 - Comparing Results of Penalised Linear Regressions to baseline ###
rows <- lapply(seq_along(keys), function(i) {
  r <- results[[keys[i]]]
  if (keys[i] == "linear_base") {
    lam <- NA
    k   <- sum(!is.na(coef(regression))) - 1            # excl. intercept
  } else {
    f   <- fits[[keys[i]]]
    lam <- f$lambda.1se
    k   <- sum(as.matrix(coef(f, s = "lambda.1se"))[-1, ] != 0)
  }
  data.frame(Model = labels[i],
             MSE  = mean(r$squared_error),
             R2   = 1 - sum(r$squared_error) / sst,
             Lambda = lam, K = k)
})
comp <- bind_rows(rows)

fmt_int <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")

body <- vapply(seq_len(nrow(comp)), function(i) {
  with(comp[i, ], paste0(
    Model, " & ", fmt_int(MSE), " & ",
    formatC(R2, format = "f", digits = 3), " & ",
    ifelse(is.na(Lambda), "--", formatC(Lambda, format = "f", digits = 2)), " & ",
    K, "\\\\"))
}, character(1))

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

