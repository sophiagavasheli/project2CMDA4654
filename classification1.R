library(tidyverse)
library(tree)
library(randomForest)
library(caret)

# This r script includes a bunch of code that originally fits a tree, prunes it based on an 
# optimal size that we find, and then fits a pruned tree. We also predict the no information
# baseline as our baseline we compare against. We also fit a random forest, that we tune based on
# the optimal mtry value. We then compare metrics across the final classification tree, random 
# forest, and no information baseline. From this script, we are going to keep

# 1. The final six terminal node classification tree
# 2. Random forest variable importance plot
# 3. Model comparison table
# 4. Random forest confusion matrix
# 5. Our interpretation and conclusion


nba <- read_csv("data/nba_final.csv")

nba <- nba %>%
  group_by(player_id) %>%
  arrange(season, .by_group = TRUE) %>%
  mutate(
    next_season = lead(season),
    next_pts = ifelse(next_season == season + 1,
                      lead(pts), NA),
    pts_change = next_pts - pts,
    breakout = ifelse(pts_change >= 2, 1, 0),
    starter_pct = games_started / games
  ) %>%
  ungroup()

nba_breakout <- nba %>%
  filter(
    total_minutes >= 250,
    !is.na(breakout)
  ) %>%
  mutate(
    breakout = factor(breakout),
    position = factor(position)
  )

nba_breakout <- nba_breakout %>%
  select(player_id,
    season,
    breakout,
    age,
    position,
    games,
    minutes_per_game,
    starter_pct,
    pts,
    trb,
    ast,
    per,
    ts_pct,
    usg_pct,
    ws
  ) %>%
  drop_na()


# Check class distribution
table(nba_breakout$breakout)

# Check class proportions
prop.table(table(nba_breakout$breakout))

# Check observations by season
table(nba_breakout$season)

# Create training and testing datasets
train <- nba_breakout %>%
  filter(season <= 2022)

test <- nba_breakout %>%
  filter(season >= 2023)

# Check dimensions
dim(train)
dim(test)

# Check class proportions
prop.table(table(train$breakout))
prop.table(table(test$breakout))

# Remove player_id and season from the training and testing datasets
train <- train %>%
  select(-player_id, -season) %>%
  as.data.frame()

test <- test %>%
  select(-player_id, -season) %>%
  as.data.frame()

dim(train)
dim(test)

# Determine the majority class
majority_class <- names(which.max(table(train$breakout)))
majority_class

# Our baseline predictions and confusion matrix
baseline_pred <- factor(
  rep(majority_class, nrow(test)),
  levels = levels(train$breakout)
)

# Confusion matrix
baseline_cm <- caret::confusionMatrix(
  baseline_pred,
  test$breakout,
  positive = "1"
)

baseline_cm

# Fit the initial classification tree, summarize, and plot it
breakout_tree <- tree(
  breakout ~ .,
  data = train,
  model = TRUE
)

summary(breakout_tree)

breakout_tree

plot(breakout_tree, lwd = 2)
text(breakout_tree, pretty = 0, cex = 0.8)

# Grow a larger classification tree
breakout_tree_large <- tree(
  breakout ~ .,
  data = train,
  model = TRUE,
  control = tree.control(
    nobs = nrow(train),
    mincut = 20,
    minsize = 40,
    mindev = 0.005
  )
)

summary(breakout_tree_large)

plot(breakout_tree_large, lwd = 2)
text(breakout_tree_large, pretty = 0, cex = 0.8)

set.seed(4654)

# Perform 10 fold cross validation
cv_breakout <- cv.tree(
  breakout_tree_large,
  K = 10
)

cv_breakout

plot(
  cv_breakout$size,
  cv_breakout$dev,
  type = "b",
  pch = 19,
  col = "steelblue",
  xlab = "Number of Terminal Nodes",
  ylab = "Cross-Validation Deviance",
  main = "Classification Tree Cross-Validation"
)


# Prune the classification tree
breakout_tree_final <- prune.tree(
  breakout_tree_large,
  best = 6
)

summary(breakout_tree_final)

breakout_tree_final

plot(breakout_tree_final, lwd = 2)
text(breakout_tree_final, pretty = 0, cex = 0.8)


# Generate predictions on the test set
tree_pred <- predict(
  breakout_tree_final,
  newdata = test,
  type = "class"
)

# Generate confusion matrix
tree_cm <- confusionMatrix(
  tree_pred,
  test$breakout,
  positive = "1"
)

tree_cm


# Fit the random forest
set.seed(4654)

breakout_rf <- randomForest(
  breakout ~ .,
  data = train,
  ntree = 500,
  mtry = 3,
  importance = TRUE
)

breakout_rf

plot(breakout_rf)

# Plot out-of-bag classification error
plot(
  breakout_rf,
  main = "Random Forest Out-of-Bag Error",
  lwd = 2
)

legend(
  "topright",
  legend = c("OOB Error", "Class 0", "Class 1"),
  col = 1:3,
  lty = 1:3,
  lwd = 2
)

# Tune mtry using out-of-bag error
set.seed(4654)

mtry_values <- 1:12
oob_error <- numeric(12)

for (i in mtry_values) {
  
  rf_temp <- randomForest(
    breakout ~ .,
    data = train,
    ntree = 500,
    mtry = i
  )
  
  oob_error[i] <- rf_temp$err.rate[500, "OOB"]
}

# Display results
data.frame(
  mtry = mtry_values,
  OOB_Error = oob_error
)

plot(
  mtry_values,
  oob_error,
  type = "b",
  pch = 19,
  col = "steelblue",
  xaxt = "n",
  xlab = "Number of Variables Considered at Each Split",
  ylab = "Out-of-Bag Error",
  main = "Random Forest mtry Tuning"
)

axis(1, at = mtry_values)

best_mtry <- mtry_values[which.min(oob_error)]

best_mtry

# Fit the final random forest using the optimal mtry
set.seed(4654)

breakout_rf_final <- randomForest(
  breakout ~ .,
  data = train,
  ntree = 500,
  mtry = best_mtry,
  importance = TRUE
)

breakout_rf_final

# Display variable importance
importance(breakout_rf_final)

# Plot variable importance
varImpPlot(
  breakout_rf_final,
  main = "Random Forest Variable Importance"
)

# Generate random forest predictions
rf_pred <- predict(
  breakout_rf_final,
  newdata = test,
  type = "class"
)

# Generate confusion matrix
rf_cm <- confusionMatrix(
  rf_pred,
  test$breakout,
  positive = "1"
)

rf_cm

# Create model comparison table
breakout_results <- data.frame(
  Model = c(
    "No-Information Baseline",
    "Classification Tree",
    "Random Forest"
  ),
  Accuracy = c(
    baseline_cm$overall["Accuracy"],
    tree_cm$overall["Accuracy"],
    rf_cm$overall["Accuracy"]
  ),
  Sensitivity = c(
    baseline_cm$byClass["Sensitivity"],
    tree_cm$byClass["Sensitivity"],
    rf_cm$byClass["Sensitivity"]
  ),
  Specificity = c(
    baseline_cm$byClass["Specificity"],
    tree_cm$byClass["Specificity"],
    rf_cm$byClass["Specificity"]
  ),
  Balanced_Accuracy = c(
    baseline_cm$byClass["Balanced Accuracy"],
    tree_cm$byClass["Balanced Accuracy"],
    rf_cm$byClass["Balanced Accuracy"]
  )
)

breakout_results[, 2:5] <- round(
  breakout_results[, 2:5], 4
)

breakout_results















