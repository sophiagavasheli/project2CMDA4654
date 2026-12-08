library(tidyverse)
library(caret)
library(pROC)
library(ggplot2)

# This r script includes code that fits a logistic regression model which has two predictors, 
# age, and minutes per game. We then fit the full logistic regression model, which has the quadratic
# terms and the interaction term. We compared the two and found that the full model is better, as 
# it has lower AIC and BIC. We also made a table to compare the model with the no information
# baseline. We compare on accuracy, sensitivity, specificity, balanced accuracy, and AUC. 
# We also plotted a predicted probability of returning to the NBA curve. From this script, the 
# information that we will include in our dashboard will be: 

# 1. The final model performance comparison table
# 2. The logistic regression confusion matrix
# 3. The ROC curve with AUC
# 4. The predicted probability plot by age and minutes per game

nba <- read.csv("data/nba_final.csv")

# Create next season return indicator
nba$returned_next_season <- as.integer(
  paste(nba$player_id, nba$season + 1) %in%
    paste(nba$player_id, nba$season)
)

# Remove the most recent season
nba_return <- subset(
  nba,
  season < max(nba$season)
)

# Select relevant variables
nba_return <- nba_return[, c(
  "player_id",
  "season",
  "returned_next_season",
  "age",
  "minutes_per_game"
)]

# Remove missing observations
nba_return <- na.omit(nba_return)

# Convert response to a factor
nba_return$returned_next_season <- factor(
  nba_return$returned_next_season,
  levels = c(0, 1)
)

# Check dimensions
dim(nba_return)

# Check missing values
colSums(is.na(nba_return))

# Check data types
str(nba_return)

# Check class distribution
table(nba_return$returned_next_season)

# Check class proportions
prop.table(table(nba_return$returned_next_season))

# Check observations by season
table(nba_return$season)


# Create training and test sets
train_return <- subset(nba_return, season <= 2022)
test_return <- subset(nba_return, season >= 2023)

# Remove player ID and season from modeling datasets
train_return <- train_return[, c(
  "returned_next_season",
  "age",
  "minutes_per_game"
)]

test_return <- test_return[, c(
  "returned_next_season",
  "age",
  "minutes_per_game"
)]

# Identify the majority class in the training set
majority_class_return <- names(
  which.max(table(train_return$returned_next_season))
)

majority_class_return

# Generate baseline predictions
baseline_pred_return <- factor(
  rep(majority_class_return, nrow(test_return)),
  levels = c(0, 1)
)

# Generate baseline confusion matrix
baseline_cm_return <- confusionMatrix(
  baseline_pred_return,
  test_return$returned_next_season,
  positive = "1"
)

baseline_cm_return

# Fit initial logistic regression model
return_logit <- glm(
  returned_next_season ~ age + minutes_per_game,
  data = train_return,
  family = binomial
)

# Summarize the model
summary(return_logit)

# Fit full logistic regression model
return_logit_full <- glm(
  returned_next_season ~ age + minutes_per_game +
    I(age^2) + I(minutes_per_game^2) +
    age:minutes_per_game,
  data = train_return,
  family = binomial
)

summary(return_logit_full)

# Compare models using a likelihood ratio test
anova(
  return_logit,
  return_logit_full,
  test = "Chisq"
)

# Compare AIC
AIC(return_logit, return_logit_full)

# Compare BIC
BIC(return_logit, return_logit_full)

# Select final logistic regression model
return_logit_final <- return_logit_full

summary(return_logit_final)

# Generate predicted probabilities
return_prob <- predict(
  return_logit_final,
  newdata = test_return,
  type = "response"
)

# Convert probabilities to predicted classes
return_pred <- factor(
  ifelse(return_prob >= 0.5, 1, 0),
  levels = c(0, 1)
)

# Check distribution of predicted classes
table(return_pred)


# Generate logistic regression confusion matrix
logit_cm_return <- confusionMatrix(
  return_pred,
  test_return$returned_next_season,
  positive = "1"
)

logit_cm_return

# Compare model performance
return_results <- data.frame(
  Model = c(
    "No-Information Baseline",
    "Logistic Regression"
  ),
  Accuracy = c(
    baseline_cm_return$overall["Accuracy"],
    logit_cm_return$overall["Accuracy"]
  ),
  Sensitivity = c(
    baseline_cm_return$byClass["Sensitivity"],
    logit_cm_return$byClass["Sensitivity"]
  ),
  Specificity = c(
    baseline_cm_return$byClass["Specificity"],
    logit_cm_return$byClass["Specificity"]
  ),
  Balanced_Accuracy = c(
    baseline_cm_return$byClass["Balanced Accuracy"],
    logit_cm_return$byClass["Balanced Accuracy"]
  )
)

return_results[, 2:5] <- round(
  return_results[, 2:5],
  4
)

return_results

# Generate ROC curve
return_roc <- roc(
  test_return$returned_next_season,
  return_prob,
  levels = c("0", "1"),
  direction = "<"
)

# Calculate AUC
auc(return_roc)

# Plot ROC curve
plot(
  return_roc,
  col = "steelblue",
  lwd = 2,
  legacy.axes = TRUE,
  print.auc = TRUE,
  xlim = c(1, 0),
  ylim = c(0, 1),
  xaxt = "n",
  main = "Logistic Regression ROC Curve"
)

# Round the values on the x axis
axis(
  1,
  at = seq(1, 0, by = -0.2),
  labels = round(seq(0, 1, by = 0.2), 1)
)



# Create grid of predictor values
return_grid <- expand.grid(
  age = c(20, 25, 30, 35),
  minutes_per_game = seq(0, 40, by = 0.5)
)

# Calculate predicted probabilities
return_grid$probability <- predict(
  return_logit_final,
  newdata = return_grid,
  type = "response"
)

# Plot predicted probabilities
ggplot(
  return_grid,
  aes(
    x = minutes_per_game,
    y = probability,
    color = factor(age)
  )
) +
  geom_line(linewidth = 1.2) +
  geom_hline(
    yintercept = 0.5,
    linetype = "dashed",
    color = "gray"
  ) +
  scale_y_continuous(
    labels = scales::percent,
    limits = c(0, 1)
  ) +
  labs(
    title = "Predicted Probability of Returning to the NBA",
    x = "Minutes per Game",
    y = "Predicted Probability of Returning",
    color = "Age"
  ) +
  theme_minimal()

# Add AUC to the model comparison table
return_results$AUC <- c(
  0.5,
  as.numeric(auc(return_roc))
)

return_results$AUC <- round(
  return_results$AUC,
  4
)

return_results



















