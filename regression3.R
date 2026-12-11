library(tidyverse)
library(splines)

# This r script fits a natural cubic spline to see how player efficiency (PER)
# changes with age. We split the data by season, fit a simple linear model to
# compare against, and tune the spline degrees of freedom with cross validation.
# We compare the spline to the null model and the linear model on test RMSE, MAE,
# and R squared, and we find the age where efficiency peaks. From this script, we
# are going to keep

# 1. The spline cross validation tuning plot (q3_cv_plot)
# 2. The fitted spline curve over the scatterplot (q3_fit_plot)
# 3. The model comparison table (q3_comp_table)
# 4. The predicted peak age (q3_peak_age) and chosen df (q3_best_df)
# 5. Our interpretation and conclusion


nba <- read.csv("data/nba_final.csv")

# Keep rotation players so PER is stable
nba_eff <- nba %>%
  filter(
    total_minutes >= 250,
    !is.na(per),
    !is.na(age)
  ) %>%
  select(player_id, season, age, per)

# Check dimensions
dim(nba_eff)

# Check observations by season
table(nba_eff$season)

# Check the response
summary(nba_eff$per)


# Create training and testing datasets
train <- nba_eff %>%
  filter(season <= 2022)

test <- nba_eff %>%
  filter(season >= 2023)

# Check dimensions
dim(train)
dim(test)


set.seed(4654)

# Tune the spline degrees of freedom with 10 fold cross validation
df_values <- 2:10
k <- 10
folds <- sample(rep(1:k, length.out = nrow(train)))
cv_rmse <- numeric(length(df_values))

for (i in seq_along(df_values)) {
  
  d <- df_values[i]
  fold_rmse <- numeric(k)
  
  for (f in 1:k) {
    tr <- train[folds != f, ]
    va <- train[folds == f, ]
    
    fit <- lm(per ~ ns(age, df = d), data = tr)
    pred <- predict(fit, newdata = va)
    
    fold_rmse[f] <- sqrt(mean((va$per - pred)^2))
  }
  
  cv_rmse[i] <- mean(fold_rmse)
}

# Pick the best df
cv_tbl <- data.frame(df = df_values, cv_rmse = cv_rmse)
best_df <- cv_tbl$df[which.min(cv_tbl$cv_rmse)]
q3_best_df <- best_df

# Save the tuning plot
q3_cv_plot <- ggplot(cv_tbl, aes(x = df, y = cv_rmse)) +
  geom_line(color = "steelblue") +
  geom_point(color = "steelblue", size = 2) +
  geom_point(
    data = subset(cv_tbl, df == best_df),
    color = "red3",
    size = 3
  ) +
  labs(
    title = "Natural Cubic Spline Degrees of Freedom Tuning",
    x = "Degrees of Freedom (Natural Cubic Spline)",
    y = "Cross-Validation RMSE"
  ) +
  theme_minimal()


# Fit the simple linear model
lin_fit <- lm(
  per ~ age,
  data = train
)

# Fit the final spline
spline_fit <- lm(
  per ~ ns(age, df = best_df),
  data = train
)


# Generate predictions on the test set
ybar <- mean(train$per)

null_pred   <- rep(ybar, nrow(test))
lin_pred    <- predict(lin_fit,    newdata = test)
spline_pred <- predict(spline_fit, newdata = test)


# Create model comparison table
q3_comp_table <- data.frame(
  Model = c(
    "Null (Mean PER)",
    "Simple Linear",
    "Natural Cubic Spline"
  ),
  RMSE = c(
    sqrt(mean((test$per - null_pred)^2)),
    sqrt(mean((test$per - lin_pred)^2)),
    sqrt(mean((test$per - spline_pred)^2))
  ),
  MAE = c(
    mean(abs(test$per - null_pred)),
    mean(abs(test$per - lin_pred)),
    mean(abs(test$per - spline_pred))
  ),
  R2 = c(
    1 - sum((test$per - null_pred)^2)   / sum((test$per - ybar)^2),
    1 - sum((test$per - lin_pred)^2)    / sum((test$per - ybar)^2),
    1 - sum((test$per - spline_pred)^2) / sum((test$per - ybar)^2)
  )
)

q3_comp_table[, 2:4] <- round(q3_comp_table[, 2:4], 4)


# Find the peak age
age_grid <- data.frame(
  age = seq(min(train$age), max(train$age), by = 0.1)
)

age_grid$pred <- predict(spline_fit, newdata = age_grid)

peak_age <- age_grid$age[which.max(age_grid$pred)]
q3_peak_age <- round(peak_age, 1)


# Save the fitted spline curve over the data
q3_fit_plot <- ggplot(nba_eff, aes(x = age, y = per)) +
  geom_point(
    alpha = 0.12,
    color = "gray40"
  ) +
  geom_line(
    data = age_grid,
    aes(x = age, y = pred),
    color = "steelblue",
    linewidth = 1.2
  ) +
  geom_vline(
    xintercept = peak_age,
    linetype = "dashed",
    color = "gray"
  ) +
  labs(
    title = "Player Efficiency (PER) vs Age",
    subtitle = paste0(
      "Natural cubic spline with df ", best_df,
      ", peak at age ", round(peak_age, 1)
    ),
    x = "Age",
    y = "Player Efficiency Rating (PER)"
  ) +
  theme_minimal()


# Interpretation and conclusion
# Efficiency is not constant across a player's career and increases throughout his
# early and mid 20s, hits its peak at 28 years old, and then declines during his 30s.
# Linear regression would not work well in this case, because it allows only one slope
# for a line, while a spline function matches the data significantly better. On the
# testing dataset the spline model scored an RMSE of 4.35, beating not only the null
# model (4.41), but also the linear fit (4.39). Nevertheless, age itself accounts for a
# rather small proportion of variation in PER because players of the same age may
# differ from each other substantially. One caveat should be mentioned here. Since only
# the best players survive in the league till the age of 35, there is a selection bias
# in the older ages.
