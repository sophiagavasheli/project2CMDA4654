# Can current season player statistics predict next season player efficiency rating

library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(car)
#library(MASS)
library(caret)

nba <- read_csv("data/nba_final.csv", show_col_types = FALSE)

next_season <- nba %>%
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
  select(age, position, minutes_per_game, efg_pct, ft_pct, per, next_per, ts_pct, trb_pct, ast_pct, stl_pct, blk_pct, tov_pct, usg_pct, ws, starter_pct, season)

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

# step wise selection
selected_mod <- MASS::stepAIC(
  full_mod,
  direction = "both",
  trace = TRUE
)

summary(selected_mod)
formula(selected_mod)

# diagnostics
vif(selected_mod)

student_resid <- rstudent(selected_mod)
fitted_vals <- fitted(selected_mod)

diagnostics <- data.frame(
  Fitted = fitted_vals,
  Studentized_Residuals = student_resid
)

ggplot(diagnostics, aes(sample = Studentized_Residuals)) +
  stat_qq() +
  stat_qq_line(color = "red3") +
  labs(
    title = "Normal Q-Q Plot of Studentized Residuals",
    x = "Theoretical Quantiles",
    y = "Studentized Residuals"
  ) +
  theme_minimal()

ggplot(diagnostics, aes(x = Fitted, y = Studentized_Residuals)) +
  geom_point(alpha = 0.5, color = "steelblue") +
  geom_hline(yintercept = 0, color = "red3", linetype = "dashed") +
  labs(
    title = "Studentized Residuals vs. Fitted Values",
    x = "Fitted Values",
    y = "Studentized Residuals"
  ) +
  theme_minimal()

cooks_d <- cooks.distance(selected_mod)
sum(cooks_d > 4 / nrow(train))

plot(cooks_d, type = "h", main = "Cook's Distance",
  ylab = "Cook's Distance",
  xlab = "Observation")

abline(h = 4 / nrow(train), col = "red3", lty = 2)

#ggplot(as.data.frame(cooks_d), aes())



# predictions
null_mod <- lm(next_per ~ 1, data = train)

null_pred3 <- predict(null_mod, newdata = test)
full_pred3 <- predict(full_mod, newdata = test)
selected_pred3 <- predict(selected_mod, newdata = test)

# get metrics
evaluate <- function(actual, predicted) {
  data.frame(
    RMSE = RMSE(predicted, actual),
    MAE = MAE(predicted, actual),
    R_squared3 = R2(predicted, actual)
  )
}

# Compare models
results <- bind_rows(
  evaluate(test$next_per, null_pred3),
  evaluate(test$next_per, full_pred3),
  evaluate(test$next_per, selected_pred3)
) %>%
  mutate(
    Model = c("Null Model", "Full Model", "Selected Model")
  ) %>%
  select(Model, everything())

results

predictions <- data.frame(
  Actual = test$next_per,
  predicted = selected_pred3
)

ggplot(predictions, aes(x = Actual, y = predicted)) +
  geom_point(alpha = 0.5, color = "steelblue") +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "red3",
    linetype = "dashed"
  ) +
  labs(
    title = "Actual vs. predicted Next-Season PER",
    x = "Actual PER",
    y = "predicted PER"
  ) +
  theme_minimal()


