library(readxl)
library(dplyr)

stats_2023 <- read_excel("Fantasy Football Stats.xlsm", sheet = 1)
stats_2024 <- read_excel("Fantasy Football Stats.xlsm", sheet = 2)

sos_2024 <- read_excel("Fantasy Football Stats.xlsm", sheet = 3)
sos_2025 <- read_excel("Fantasy Football Stats.xlsm", sheet = 4)

stats_2023 <- na.omit(stats_2023)
stats_2024 <- na.omit(stats_2024)

common_players <- intersect(stats_2023$player_name, stats_2024$player_name)


stats_2023_new <- (stats_2023[stats_2023$player_name %in% common_players, ])
stats_2024_new <- (stats_2024[stats_2024$player_name %in% common_players, ])

stats_2023_final <- stats_2023_new[order(stats_2023_new$player_name), ]
stats_2024_final <- stats_2024_new[order(stats_2024_new$player_name), ]

# Run up to hear for best model

# Add SOS

stats_2023_final <- left_join(stats_2023_final, sos_2024, by = c("team" = "Abbrev"))
stats_2024_final <- left_join(stats_2024_final, sos_2025, by = c("team" = "Abbrev"))

# For old modeling

stats_2023_final <- rename(stats_2023_final, ppr_points_2023 = ppr_points)
stats_2023_final$ppr_points_2024 <- stats_2024_final$ppr_points

# Model Baseline by predicting 2024's ppr same as last year's
# Relative Error: 0.5073461
# MAE: 50.35238

mean_error <- mean(abs(stats_2023_final$ppr_points_2023 - stats_2024_final$ppr_points))
relative_error <- mean_error / mean(stats_2024_final$ppr_points)
relative_error

# Basic lm model, predicting next years ppr fantasy points off last years

lm_model <- lm(ppr_points_2024 ~ ppr_points_2023 ,stats_2023_final)

summary(lm_model)

prediction <- predict(lm_model)

sum(prediction - stats_2023_final$ppr_points_2024)

df <- data.frame(player_name = stats_2023_final$player_name, ppr_2024_prediction = prediction, ppr_2024_actual = stats_2023_final$ppr_points_2024)
df$ppr_difference <- df$ppr_2024_prediction - df$ppr_2024_actual
df$position <- stats_2023_final$fantasy_position

mean(abs(df$ppr_difference)) # MAE: 48.3767

# More factors lm model, using all stats from last year
# Not much better

lm_model_all <- lm(ppr_points_2024 ~ passing_yards + passing_tds + interceptions + rushing_yards + 
                     rushing_tds + receptions + receiving_yards + receiving_tds + fumbles_lost + 
                     two_point_conversions, stats_2023_final)

summary(lm_model_all)

prediction <- predict(lm_model_all)

mean(abs(prediction - stats_2023_final$ppr_points_2024)) # MAE: 47.39553

# XGBoost, not that good right now

library(xgboost)

predictors <- c("passing_yards", "passing_tds", "interceptions",
                "rushing_yards", "rushing_tds",
                "receptions", "receiving_yards", "receiving_tds",
                "fumbles_lost", "two_point_conversions")

set.seed(123)
train_idx <- sample(seq_len(nrow(stats_2023_final)), size = 0.8 * nrow(stats_2023_final))

X_train <- as.matrix(stats_2023_final[train_idx, predictors])
y_train <- stats_2023_final$ppr_points_2024[train_idx]

X_test  <- as.matrix(stats_2023_final[-train_idx, predictors])
y_test  <- stats_2023_final$ppr_points_2024[-train_idx]

xgb_model <- xgboost(
  data = X_train,
  label = y_train,
  objective = "reg:squarederror",
  nrounds = 100
)

xgb_pred <- predict(xgb_model, newdata = X_test)
mean(abs(xgb_pred - y_test))


xgb_ppr_pred <- data.frame(prediction = xgb_pred,
                           actual = y_test,
                           difference = xgb_pred - y_test
)


# Gam model with same predictors, without smoothing it's same as linear model

library(mgcv)

gam_model <- gam(ppr_points_2024 ~ passing_yards + passing_tds + interceptions + rushing_yards + 
                   rushing_tds + receptions + receiving_yards + receiving_tds + fumbles_lost + 
                   two_point_conversions, data = stats_2023_final)

summary(gam_model)

prediction <- predict(gam_model)

sum(abs(prediction - stats_2023_final$ppr_points_2024)) / nrow(stats_2023_final)

# Plot predictors to look more non-linearity

library(ggplot2)

for (x in factors) {
  
  p <- stats_2023_final |>
    ggplot(aes(x = !!sym(x), y = ppr_points_2024)) +
    geom_point()
  
  print(p)
  
}

# Best model so far, Using stats to predict each of 10 fantasy stats the next year, then evaluating points as prediction


col_to_keep <- c("player_name", "fantasy_position", "age", "gs", "passes_completed", "passes_attempted", 
                 "passing_yards", "passing_tds", "interceptions", "rushing_yards", "rushing_tds", "pass_targets",
                 "receptions", "receiving_yards", "receiving_tds", "fumbles", "fumbles_lost", "two_point_conversions", 
                 "ppr_points", "position_rank")

stats_2023_clean <- stats_2023_final |>
  select(all_of(col_to_keep))

stats_2024_clean <- stats_2024_final |>
  select(all_of(col_to_keep))


stats_2023_renamed <- stats_2023_clean |>
  rename_with(~ paste0(., "_2023"), -player_name)

stats_2024_renamed <- stats_2024_clean |>
  rename_with(~ paste0(., "_2024"), -player_name)

combined_stats <- stats_2023_renamed |>
  inner_join(stats_2024_renamed, by = "player_name")


remove_col <- c("player_name", "ppr_points_2023")

predictors <- setdiff(colnames(stats_2023_renamed), remove_col)

output <- c("passing_yards_2024", "passing_tds_2024", "interceptions_2024", "rushing_yards_2024", 
            "rushing_tds_2024", "receptions_2024", "receiving_yards_2024", "receiving_tds_2024", 
            "fumbles_lost_2024", "two_point_conversions_2024")


for (x in output) {
  formula <- as.formula(paste(x, "~", paste(predictors, collapse = " + ")))
  
  assign(paste0(x, "_model"), lm(formula, data = combined_stats))
  
  print(x)
  print(summary(get(paste0(x, "_model"))))
}

df_predictions <- combined_stats[, c("player_name", "ppr_points_2024")]

for (x in output) {
  model <- get(paste0(x, "_model"))
  df_predictions[[paste0(x, "_prediction")]] <- predict(model)
}

df_predictions$ppr_points_prediction <- (
  (df_predictions$passing_yards_2024_prediction / 25) + 
    (df_predictions$passing_tds_2024_prediction * 4) + 
    (df_predictions$interceptions_2024_prediction * -2) + 
    (df_predictions$rushing_yards_2024_prediction / 10) + 
    (df_predictions$rushing_tds_2024_prediction * 6) + 
    (df_predictions$receptions_2024_prediction * 1) + 
    (df_predictions$receiving_yards_2024_prediction / 10) + 
    (df_predictions$receiving_tds_2024_prediction * 6) + 
    (df_predictions$fumbles_lost_2024_prediction * -2) + 
    (df_predictions$two_point_conversions_2024_prediction * 2)
)

(mean_error <- mean(abs(df_predictions$ppr_points_prediction - df_predictions$ppr_points_2024)))
mean <- mean(df_predictions$ppr_points_2024)
(relative_error <- mean_error / mean)

# Original 10, MAE: 47.34619
# Adding fantasy_position, MAE: 47.22187
# Adding age, MAE: 46.84892
# Adding gs, MAE: 46.68554
# Adding passes_completed, MAE: 46.57629
# Instead passes_attempted, MAE: 46.62066
# Both, MAE: 46.5588
# Adding pass_targets, MAE: 46.32643
# Adding fumbles, MAE: 46.18699
# Adding position_rank, MAE: 46.06955
# Adding SOS, MAE: 46.53222. Seems to be weak.