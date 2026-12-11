# Can current season player statistics predict next season player efficiency rating

library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(car)
library(caret)
library(corrplot)
library(robustbase)

nba <- read_csv("data/nba_final.csv", show_col_types = FALSE)

next_season <- nba %>%
  filter(total_minutes >= 250) %>% 
  select(player_id, season, pts, per) %>%
  rename(
    next_pts = pts,
    next_per = per
  ) %>%
  mutate(
    season = season - 1,
    returns_next_season = 1
  )


final <- nba %>%
  left_join(
    next_season,
    by = c("player_id", "season")
  ) %>% 
  mutate(
    starter_pct = games_started / games,
    position = as.factor(position)
  ) %>% 
  # predictors to include in model
  select(age, position, per, next_per, ts_pct, trb_pct, ast_pct, stl_pct, blk_pct, tov_pct, usg_pct, starter_pct, season)


cor_matrix <- final %>%
  select(where(is.numeric)) %>%
  cor(use = "pairwise.complete.obs")

corrplot(
  cor_matrix,
  method = "color",
  type = "upper",
  order = "hclust",
  tl.col = "black",
  tl.cex = 0.6,
  addCoef.col = NULL,
  col = colorRampPalette(c("blue", "white", "red"))(200)
)

train = final %>% 
  filter(season <= 2022) %>% 
  drop_na() %>% 
  select(-season)

test = final %>% 
  filter(season %in% c(2023, 2024)) %>% 
  drop_na() %>% 
  select(-season)


full_mod = lm(next_per ~ ., data = train)
summary(full_mod)

full_pred <- predict(full_mod, newdata = test)

# step wise selection
selected_mod <- MASS::stepAIC(
  full_mod,
  direction = "both",
  trace = TRUE
)

summary(selected_mod)
formula(selected_mod)

selected_pred <- predict(selected_mod, newdata = test)

# diagnostics
viftab = vif(selected_mod)

student_resid <- rstudent(selected_mod)
fitted_vals <- fitted(selected_mod)

diagnostics <- data.frame(
  Fitted = fitted_vals,
  Studentized_Residuals = student_resid
)

qqplot = ggplot(diagnostics, aes(sample = Studentized_Residuals)) +
  stat_qq() +
  stat_qq_line(color = "red3") +
  labs(
    title = "Normal Q-Q Plot of Studentized Residuals for Selected Model",
    x = "Theoretical Quantiles",
    y = "Studentized Residuals"
  ) +
  theme_minimal()

resplot = ggplot(diagnostics, aes(x = Fitted, y = Studentized_Residuals)) +
  geom_point(alpha = 0.5, color = "steelblue") +
  geom_hline(yintercept = 0, color = "grey") +
  geom_hline(yintercept = -2, color = "red3") +
  geom_hline(yintercept = 2, color = "red3") +
  labs(
    title = "Studentized Residuals vs. Fitted Values for Selected Model",
    x = "Fitted Values",
    y = "Studentized Residuals"
  ) +
  theme_minimal()

# calculate leverages
leverage <- hatvalues(selected_mod)
leverage_threshold <- 2 * (length(coef(selected_mod)) / nrow(train))

sum(leverage > leverage_threshold)

levplot = ggplot(data.frame(
  Observation = seq_along(leverage),
  Leverage = leverage
), aes(x = Observation, y = Leverage)) +
  geom_point(color = "steelblue", alpha = 0.5) +
  geom_hline(
    yintercept = leverage_threshold,
    color = "red3"
  ) +
  labs(
    title = "Leverage Values for Selected Model",
    x = "Observation",
    y = "Leverage"
  ) +
  theme_minimal()


# robust regression to reduce influence of outliers
robust_mod <- lmrob(formula(selected_mod), data = train, maxit = 100)

summary(robust_mod)

robust_pred <- predict(robust_mod, newdata = test)


# null mod
null_mod <- lm(next_per ~ 1, data = train)

null_pred <- predict(null_mod, newdata = test)


# get metrics
evaluate <- function(actual, predicted) {
  data.frame(
    RMSE = RMSE(predicted, actual),
    MAE = MAE(predicted, actual),
    R_squared = 1 - sum((actual - predicted)^2) /sum((actual - mean(actual))^2)
  )
}

# Compare models
results <- bind_rows(
  evaluate(test$next_per, null_pred),
  evaluate(test$next_per, full_pred),
  evaluate(test$next_per, selected_pred),
  evaluate(test$next_per, robust_pred),
) %>%
  mutate(
    Model = c("Null Model", "Full Model", "Selected Model", "Robust Regression")
  ) %>%
  select(Model, everything())

kable(results, digits = 4)



