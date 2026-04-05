#================================================
# AQI Modeling
#================================================

rm(list=ls())

if (!requireNamespace("slider")) install.packages("slider")
if (!requireNamespace("caret")) install.packages("caret")
if (!requireNamespace("rpart")) install.packages("rpart")
if (!requireNamespace("ranger")) install.packages("slider")
if (!requireNamespace("xgboost")) install.packages("slider")

library(tidyverse)
library(slider)
library(caret)
library(rpart)
library(ranger)
library(xgboost)



get_model_metrics <- function(fit_obj, model_name, holdout_pred, holdout_obs) {
  tibble(
    model = model_name,
    rmse_cv = min(fit_obj$results$RMSE, na.rm = TRUE),
    mae_cv  = min(fit_obj$results$MAE,  na.rm = TRUE),
    r2_cv   = fit_obj$results %>%
      filter(RMSE == min(RMSE, na.rm = TRUE)) %>%
      slice(1) %>%
      pull(Rsquared),
    rmse_test = postResample(holdout_pred, holdout_obs)[["RMSE"]],
    mae_test  = postResample(holdout_pred, holdout_obs)[["MAE"]],
    r2_test   = postResample(holdout_pred, holdout_obs)[["Rsquared"]]
  )
}

#=========================================================
# Data Preparation

df = read.csv("Air_Quality_Data_with_state.csv")
str(df)
colnames(df)

summary(df)
summary(as.Date(df$date))

unique(df$state)

state_pick = "California"

df_ca <- subset(df, state == "California")
df_ca$date <- as.Date(df_ca$date)   # jeśli jeszcze nie jest typu Date
plot(x = df_ca$date, y = df_ca$aqi)

ggplot(data=df_ca,aes(x=date,y=aqi)) +
  geom_point(color = '#FC6F35', size = 2, alpha = 0.7) +
  theme_bw() +                                                     # theme_bw() +
  labs(
    #title = 'AQI na przestrzeni czasu', 
    x = '', 
    y= 'AQI') +
  theme(plot.title = element_text(hjust=0.5, face = 'bold'))

model_df <- df %>%
  filter(state == state_pick) %>%
  mutate(
    date        = as.Date(date),
    city        = as.factor(city),
    month       = as.factor(month),
    day_of_week = as.factor(day_of_week),
    is_weekend  = as.factor(is_weekend),
    season      = as.factor(season)
  ) %>%
  #filter(date >= as.Date("2019-01-01")) %>%
  arrange(city, date) %>%
  group_by(city) %>%
  mutate(
    y = lead(aqi, 1),
    aqi_lag1   = lag(aqi, 1),
    aqi_lag7   = lag(aqi, 7),
    aqi_lag14  = lag(aqi, 14),
    aqi_roll7  = slide_dbl(aqi, mean, .before = 6,  .complete = TRUE),
    aqi_roll14 = slide_dbl(aqi, mean, .before = 13, .complete = TRUE)
  ) %>%
  ungroup() %>%
  filter(!is.na(y)) %>%
  transmute(
    date, latitude, longitude,   # IDs / static features
    month, day_of_week, is_weekend, season,  # calendar
    y, aqi_lag1, aqi_lag7, aqi_lag14, aqi_roll7, aqi_roll14
  ) %>%
  filter(date >= as.Date("2019-02-01"))

#unique(model_df$city)

#===================================================================
# Train Test Split

split_date = as.Date("2025-01-01")
train_df   = filter(model_df, date < split_date)
test_df    = filter(model_df, date >= split_date)

#==================================================================
# Regression Tree - base model

# --- 0) folders / naming ---
model_id <- "rpart_aqi_tomorrow_grid_2023plus"
dir.create("models", showWarnings = FALSE)
out_dir <- file.path("models", model_id)
dir.create(out_dir, showWarnings = FALSE)

# --- 1) resampling + grid search ---
grid_cp <- expand.grid(cp = seq(0.0005, 0.03, length.out = 10))

ctrl <- trainControl(
  method          = "timeslice",
  initialWindow   = 365,   # 1 year train window
  horizon         = 30,    # predict next 30 days each slice
  fixedWindow     = FALSE, # expanding window
  skip            = 14,
  savePredictions = "final",
)

t_train1 <- system.time({
  set.seed(42)
  fit_tree_grid <- train(
    y ~ . - date,
    data      = train_df,
    method    = "rpart",
    trControl = ctrl,
    tuneGrid  = grid_cp,
    metric    = "RMSE"
  )
})
t_train1

# --- 2) holdout evaluation ---
pred_tree_grid <- predict(fit_tree_grid, newdata = test_df)
metrics_tree_grid <- postResample(pred = pred_tree_grid, obs = test_df$y)

pred_tbl_tree_grid <- test_df %>%
  transmute(date, y_true = y, y_pred = pred_tree_grid)

m_tree <- get_model_metrics(fit_tree_grid, "rpart",  pred_tree_grid, test_df$y)


# --- 3) objects for plotting (Shiny) ---
varimp_tree_grid <- varImp(fit_tree_grid, scale = TRUE)$importance %>%
  tibble::rownames_to_column("feature") %>%
  arrange(desc(Overall))

tuning_results_tree_grid <- fit_tree_grid$results
best_tune_tree_grid <- fit_tree_grid$bestTune

# --- 4) save artifacts (no plot files) ---
saveRDS(fit_tree_grid,             file.path(out_dir, "model.rds"))
saveRDS(tuning_results_tree_grid,  file.path(out_dir, "tuning_results.rds"))
saveRDS(best_tune_tree_grid,       file.path(out_dir, "best_tune.rds"))
saveRDS(varimp_tree_grid,          file.path(out_dir, "varimp_importance.rds"))
saveRDS(metrics_tree_grid,         file.path(out_dir, "holdout_metrics.rds"))
saveRDS(pred_tbl_tree_grid,        file.path(out_dir, "holdout_predictions.rds"))
saveRDS(t_train1,                  file.path(out_dir, "train_time.rds"))

#--- 5) Plots

theme_pl <- theme_bw() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14))

# 5.1 Hyperparameter tuning: RMSE vs cp (with best cp marked)
best_cp <- best_tune_tree_grid$cp

p_tune_tree <- tuning_results_tree_grid %>%
  ggplot(aes(x = cp, y = RMSE)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue4", size = 2) +
  geom_vline(xintercept = best_cp, linetype = "dashed", color = "firebrick", linewidth = 1) +
  labs(
    #title = "Strojenie drzewa (rpart): RMSE vs cp",
    subtitle = paste0("Najlepsze cp = ", signif(best_cp, 4)),
    x = "cp",
    y = "RMSE (walidacja krocząca)"
  ) +
  theme_pl

p_tune_tree

#---------------------------------------------------------
# 5.2 Feature importance (Top 20)

p_imp_tree <- varimp_tree_grid %>%
  slice_head(n = 20) %>%
  ggplot(aes(x = reorder(feature, Overall), y = Overall)) +
  geom_col(fill = "darkseagreen3", color = "darkseagreen4") +
  coord_flip() +
  labs(
    #title = "Drzewo (rpart): ważność cech (Top 20)",
    x = NULL,
    y = "Ważność (skalowana)"
  ) +
  theme_pl

p_imp_tree

#------------------------------------------------------------
# 5.3 Predicted vs actual over time (overall + example city)

# Overall daily average (helps readability when you have many cities)
p_time_overall_tree <- pred_tbl_tree_grid %>%
  group_by(date) %>%
  summarise(y_true = mean(y_true), y_pred = mean(y_pred), .groups = "drop") %>%
  pivot_longer(cols = c(y_true, y_pred), names_to = "series", values_to = "value") %>%
  mutate(
    series = recode(series, y_true = "Rzeczywiste", y_pred = "Prognoza")
  ) %>%
  ggplot(aes(x = date, y = value, color = series)) +
  geom_line(linewidth = 1) +
  labs(
    title = "Zbiór testowy: prognoza vs rzeczywiste (średnia dzienna po miastach)",
    x = "Data",
    y = "AQI",
    color = "Seria"
  ) +
  theme_pl


p_time_overall_tree


#-----------------------------------------------------------
# 5.4 Predicted vs real values

p_scatter_tree <- pred_tbl_tree_grid %>%
  ggplot(aes(x = y_true, y = y_pred)) +
  geom_point(alpha = 0.25, color = "royalblue3") +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "firebrick", linewidth = 1) +
  labs(
    title = "Zbiór testowy: prognoza vs rzeczywiste (wszystkie obserwacje)",
    x = "Wartość rzeczywista (y)",
    y = "Wartość prognozowana (ŷ)"
  ) +
  theme_pl

p_scatter_tree


#------------------------------------------------------------------
# 5.5 Residuals diagnostics

pred_tbl_tree_grid <- pred_tbl_tree_grid %>%
  mutate(resid = y_true - y_pred)

p_resid_hist_tree <- pred_tbl_tree_grid %>%
  ggplot(aes(x = resid)) +
  geom_histogram(bins = 40, fill = "goldenrod2", color = "goldenrod4") +
  labs(
    title = "Zbiór testowy: rozkład reszt",
    x = "Reszta (y - ŷ)",
    y = "Liczba obserwacji"
  ) +
  theme_pl

p_resid_hist_tree

p_resid_time_tree <- pred_tbl_tree_grid %>%
  group_by(date) %>%
  summarise(resid = mean(resid), .groups = "drop") %>%
  ggplot(aes(x = date, y = resid)) +
  geom_line(color = "purple4", linewidth = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "firebrick", linewidth = 1) +
  labs(
    title = "Zbiór testowy: średnia reszta w czasie (po miastach)",
    x = "Data",
    y = "Średnia reszta (y - ŷ)"
  ) +
  theme_pl

p_resid_time_tree

#===================================================================
# Random Forest

# --- 0) folders / naming ---
model_id <- "ranger_aqi_tomorrow_grid_2023plus"
dir.create("models", showWarnings = FALSE)
out_dir <- file.path("models", model_id)
dir.create(out_dir, showWarnings = FALSE)

# --- 1) resampling + grid search ---
# Tune: mtry (how many predictors tried at each split)
# fewer slices + smaller forest + compact mtry grid
p <- ncol(train_df %>% dplyr::select(-y, -date))

grid_ranger <- expand.grid(
  mtry = unique(pmax(1, round(c(sqrt(p), p/3, p/2)))),
  splitrule = "variance",
  min.node.size = c(5, 10)
)

ctrl <- trainControl(
  method          = "timeslice",
  initialWindow   = 365,
  horizon         = 30,
  fixedWindow     = FALSE,
  skip            = 14,    
  savePredictions = "final"
)

t_train2 <- system.time({
  set.seed(42)
  fit_rf_grid <- train(
    y ~ . - date,
    data = train_df,
    method = "ranger",
    trControl = ctrl,
    tuneGrid = grid_ranger,
    metric = "RMSE",
    num.trees = 200,
    importance = "none"
  )
})
t_train2

best_params <- fit_rf_grid$bestTune

set.seed(42)
fit_rf_final <- train(
  y ~ . - date,
  data       = train_df,
  method     = "ranger",
  trControl  = trainControl(method = "none"),
  tuneGrid   = best_params,
  num.trees  = 500,
  importance = "permutation"
)

# --- 2) holdout evaluation ---
pred_rf_grid <- predict(fit_rf_grid, newdata = test_df)
metrics_rf_grid <- postResample(pred = pred_rf_grid, obs = test_df$y)

pred_tbl_rf_grid <- test_df %>%
  transmute(date, y_true = y, y_pred = pred_rf_grid)

m_rf   <- get_model_metrics(fit_rf_grid,   "ranger", pred_rf_grid,   test_df$y)

# --- 3) objects for plotting (Shiny) ---
varimp_rf_final <- varImp(fit_rf_final, scale = TRUE)$importance %>%
  tibble::rownames_to_column("feature") %>%
  arrange(desc(Overall))

tuning_results_rf_grid <- fit_rf_grid$results
best_tune_rf_grid <- fit_rf_grid$bestTune

# --- 4) save artifacts (no plot files) ---
saveRDS(fit_rf_grid,            file.path(out_dir, "model.rds"))
saveRDS(tuning_results_rf_grid, file.path(out_dir, "tuning_results.rds"))
saveRDS(best_tune_rf_grid,      file.path(out_dir, "best_tune.rds"))
saveRDS(varimp_rf_final,         file.path(out_dir, "varimp_importance.rds"))
saveRDS(metrics_rf_grid,        file.path(out_dir, "holdout_metrics.rds"))
saveRDS(pred_tbl_rf_grid,       file.path(out_dir, "holdout_predictions.rds"))
saveRDS(t_train2,               file.path(out_dir, "train_time.rds"))


#--- 5) Plots (Random Forest)


# 5.1 Hyperparameter tuning: RMSE vs mtry (with best mtry marked)
best_mtry <- fit_rf_grid$bestTune$mtry

p_tune_rf <- tuning_results_rf_grid %>%
  ggplot(aes(x = mtry, y = RMSE)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue4", size = 2) +
  geom_vline(xintercept = best_mtry, linetype = "dashed", color = "firebrick", linewidth = 1) +
  labs(
    title = "Strojenie lasu losowego (ranger): RMSE vs mtry",
    subtitle = paste0("Najlepsze mtry = ", best_mtry),
    x = "mtry",
    y = "RMSE (walidacja krocząca)"
  ) +
  theme_pl

p_tune_rf

#---------------------------------------------------------
# 5.2 Feature importance (Top 20)
# Note: use importance from the final refit with permutation importance
p_imp_rf <- varimp_rf_final %>%
  slice_head(n = 20) %>%
  ggplot(aes(x = reorder(feature, Overall), y = Overall)) +
  geom_col(fill = "darkseagreen3", color = "darkseagreen4") +
  coord_flip() +
  labs(
    #title = "Las losowy (ranger): ważność cech (Top 20)",
    x = NULL,
    y = "Ważność (skalowana)"
  ) +
  theme_pl

p_imp_rf

#------------------------------------------------------------
# 5.3 Predicted vs actual over time (overall + example city)

# Overall daily average (helps readability when you have many cities)
p_time_overall_rf <- pred_tbl_rf_grid %>%
  group_by(date) %>%
  summarise(y_true = mean(y_true), y_pred = mean(y_pred), .groups = "drop") %>%
  pivot_longer(cols = c(y_true, y_pred), names_to = "series", values_to = "value") %>%
  mutate(series = recode(series, y_true = "Rzeczywiste", y_pred = "Prognoza")) %>%
  ggplot(aes(x = date, y = value, color = series)) +
  geom_line(linewidth = 1) +
  labs(
    #title = "Zbiór testowy: prognoza vs rzeczywiste wartości",
    x = "Data",
    y = "AQI",
    color = "Seria"
  ) +
  theme_pl

p_time_overall_rf



#-----------------------------------------------------------
# 5.4 Predicted vs real values (scatter)

p_scatter_rf <- pred_tbl_rf_grid %>%
  ggplot(aes(x = y_true, y = y_pred)) +
  geom_point(alpha = 0.25, color = "royalblue3") +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "firebrick", linewidth = 1) +
  labs(
    title = "Zbiór testowy: prognoza vs rzeczywiste (wszystkie obserwacje)",
    x = "Wartość rzeczywista (y)",
    y = "Wartość prognozowana (ŷ)"
  ) +
  theme_pl

p_scatter_rf

#------------------------------------------------------------------
# 5.5 Residuals diagnostics

pred_tbl_rf_grid <- pred_tbl_rf_grid %>%
  mutate(resid = y_true - y_pred)

p_resid_hist_rf <- pred_tbl_rf_grid %>%
  ggplot(aes(x = resid)) +
  geom_histogram(bins = 40, fill = "goldenrod2", color = "goldenrod4") +
  labs(
    title = "Zbiór testowy: rozkład reszt",
    x = "Reszta (y - ŷ)",
    y = "Liczba obserwacji"
  ) +
  theme_pl

p_resid_hist_rf

p_resid_time_rf <- pred_tbl_rf_grid %>%
  group_by(date) %>%
  summarise(resid = mean(resid), .groups = "drop") %>%
  ggplot(aes(x = date, y = resid)) +
  geom_line(color = "purple4", linewidth = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "firebrick", linewidth = 1) +
  labs(
    title = "Zbiór testowy: średnia reszta w czasie (po miastach)",
    x = "Data",
    y = "Średnia reszta (y - ŷ)"
  ) +
  theme_pl

p_resid_time_rf



#====================================================================
# XGBoost

# --- 0) folders / naming ---
model_id <- "xgb_aqi_tomorrowplus"
dir.create("models", showWarnings = FALSE)
out_dir <- file.path("models", model_id)
dir.create(out_dir, showWarnings = FALSE)

# --- 1) resampling + fast grid ---
# Small grid (12 combos) for a quick first pass
grid_xgb <- expand.grid(
  nrounds          = c(150, 300),
  max_depth        = c(3, 6),
  eta              = c(0.05, 0.1),
  gamma            = 0,
  colsample_bytree = 0.8,
  min_child_weight = 1,
  subsample        = 0.8
)

ctrl <- trainControl(
  method          = "timeslice",
  initialWindow   = 365,
  horizon         = 30,
  fixedWindow     = FALSE,
  skip            = 14,
  savePredictions = "final"
)

t_train3 <- system.time({
  set.seed(42)
  fit_xgb_fast <- train(
    y ~ . - date,
    data      = train_df,
    method    = "xgbTree",
    trControl = ctrl,
    tuneGrid  = grid_xgb,
    metric    = "RMSE",
    verbose   = 0
  )
})
t_train3

m_xgb  <- get_model_metrics(fit_xgb_fast,  "xgb",    pred_xgb_fast,  test_df$y)

# --- 2) holdout evaluation ---
pred_xgb_fast <- predict(fit_xgb_fast, newdata = test_df)
metrics_xgb_fast <- postResample(pred = pred_xgb_fast, obs = test_df$y)

pred_tbl_xgb_fast <- test_df %>%
  transmute(date, city, y_true = y, y_pred = pred_xgb_fast)

m_xgb  <- get_model_metrics(fit_xgb_fast,  "xgb",    pred_xgb_fast,  test_df$y)

# --- 3) objects for plotting (Shiny) ---
varimp_xgb_fast <- varImp(fit_xgb_fast, scale = TRUE)$importance %>%
  tibble::rownames_to_column("feature") %>%
  arrange(desc(Overall))

tuning_results_xgb_fast <- fit_xgb_fast$results
best_tune_xgb_fast <- fit_xgb_fast$bestTune

# --- 4) save artifacts (no plot files) ---
saveRDS(fit_xgb_fast,            file.path(out_dir, "model.rds"))
saveRDS(tuning_results_xgb_fast, file.path(out_dir, "tuning_results.rds"))
saveRDS(best_tune_xgb_fast,      file.path(out_dir, "best_tune.rds"))
saveRDS(varimp_xgb_fast,         file.path(out_dir, "varimp_importance.rds"))
saveRDS(metrics_xgb_fast,        file.path(out_dir, "holdout_metrics.rds"))
saveRDS(pred_tbl_xgb_fast,       file.path(out_dir, "holdout_predictions.rds"))
saveRDS(t_train3,                file.path(out_dir, "train_time.rds"))




metrics_all <- bind_rows(m_tree, m_rf, m_xgb) %>%
  arrange(rmse_test)
  