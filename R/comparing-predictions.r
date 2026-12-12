source("R/config.r")

# Prediction error plots:
ols_predictions <- read_csv("output/ols_predictions.csv")
lasso_predictions <- read_csv("output/lasso_predictions.csv")
knn_predictions <- read_csv("output/knn_predictions.csv")
rf_predictions <- read_csv("output/random-forest-predictions.csv")
xg_predictions <- read_csv("output/xgboost_predictions.csv")


pred_ols <- ols_predictions$predicted
pred_lasso <- lasso_predictions$predicted
pred_knn <- knn_predictions$predicted
pred_rf <- rf_predictions$predicted
pred_xgb <- xg_predictions$predicted

comparison <- tibble(
  actual = y_test,
  OLS = pred_ols,
  `Elastic net` = pred_lasso,
  KNN = pred_knn,
  `Random forest` = pred_rf,
  XGBoost = pred_xgb
  
) |>
  tidyr::pivot_longer(
    cols = -actual,
    names_to = "model",
    values_to = "predicted"
  ) |>
  mutate(model = factor(model, levels = c("OLS", "Elastic net", "KNN", "Random forest", "XGBoost")))

price_range <- range(comparison$actual, comparison$predicted)

p_comparison <- ggplot(comparison, aes(x = actual, y = predicted)) +
  geom_point(colour = bse_blue, alpha = 0.2, size = 1) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
  geom_smooth(se=F, linewidth=.6, color="black")+
  facet_wrap(~ model, nrow = 1) +
  coord_equal(xlim = price_range, ylim = price_range) +
  labs(
    x = "Actual asking price (€/m²)",
    y = "Predicted asking price (€/m²)"
  )

p_comparison |> ggsave(filename="output/pred-comparison.pdf", width=8.3, height=4)

# Comparing variable importance:

