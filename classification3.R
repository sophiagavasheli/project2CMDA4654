library(class)
library(caret)
library(ggplot2)
library(FNN)

# This R script answers oue 3rd classification question. We compare the no information baseline
# with 5 neighbors at first, and then performed 10 fold cross validation, which determined that 
# 18 neighbors was the optimal amount. We then generated predictions using our optimal k, and 
# compared the the precision, accuracy, sensitivity, and specificity of all 5 positions for 
# the no information baseline, k = 5, and k = 18. Additionally, we generated 3 graphs to show 
# the kNN cross validation error, the knn position classification confusion matrix, and the 
# knn classificaiton sensitivity by position. The things we will include in the dashboard from
# this script are: 

# 1. Summary of the final model's performance
# 2. Cross validation error plot
# 3. Model performance comparison table
# 4. Confusion matrix heatmap
# 5. Sensitivity by Position bar chart

# Load dataset
nba <- read.csv("data/nba_final.csv")

# Select relevant variables
nba_position <- nba[, c(
  "player_id",
  "season",
  "position",
  "ast_pct",
  "orb_pct",
  "drb_pct",
  "blk_pct",
  "stl_pct",
  "three_par",
  "ftr",
  "usg_pct"
)]

# Keep only the five standard positions
nba_position <- nba_position[
  nba_position$position %in% c("PG", "SG", "SF", "PF", "C"),
]

# Convert response variable to a factor
nba_position$position <- factor(
  nba_position$position,
  levels = c("PG", "SG", "SF", "PF", "C")
)

# Remove missing observations
nba_position <- na.omit(nba_position)

# Check dimensions
dim(nba_position)

# Check missing values
colSums(is.na(nba_position))

# Check data types
str(nba_position)

# Check class distribution
table(nba_position$position)

# Check class proportions
prop.table(table(nba_position$position))

# Check observations by season
table(nba_position$season)

# Create training and testing datasets
train_position <- nba_position[
  nba_position$season <= 2023,
]

test_position <- nba_position[
  nba_position$season >= 2024,
]

# Remove identification variables
train_position <- train_position[, 
                                 !names(train_position) %in% c("player_id", "season")
]

test_position <- test_position[, 
                               !names(test_position) %in% c("player_id", "season")
]

# Check dimensions
dim(train_position)
dim(test_position)

# Check class proportions
prop.table(table(train_position$position))
prop.table(table(test_position$position))

# Identify the majority class
majority_class_position <- names(
  which.max(table(train_position$position))
)

majority_class_position

# Generate baseline predictions
baseline_pred_position <- factor(
  rep(majority_class_position, nrow(test_position)),
  levels = levels(train_position$position)
)

# Generate baseline confusion matrix
baseline_cm_position <- confusionMatrix(
  baseline_pred_position,
  test_position$position
)

baseline_cm_position

# Separate predictors and response variables
train_position_x <- train_position[, -1]
test_position_x <- test_position[, -1]

train_position_y <- train_position$position
test_position_y <- test_position$position

# Standardize training predictors
train_position_scaled <- scale(train_position_x)

# Standardize testing predictors using training statistics
test_position_scaled <- scale(
  test_position_x,
  center = attr(train_position_scaled, "scaled:center"),
  scale = attr(train_position_scaled, "scaled:scale")
)

# Check standardized training means
round(colMeans(train_position_scaled), 4)

# Check standardized training standard deviations
apply(train_position_scaled, 2, sd)


set.seed(4654)

# Fit initial KNN classifier
position_knn_initial <- FNN::knn(
  train = train_position_scaled,
  test = test_position_scaled,
  cl = train_position_y,
  k = 5
)

# Display first 20 predictions
head(position_knn_initial, 20)

# Calculate accuracy
mean(position_knn_initial == test_position_y)

# Calculate error rate
mean(position_knn_initial != test_position_y)

# Generate confusion matrix
confusionMatrix(
  data = position_knn_initial,
  reference = test_position_y
)


# Create 10 cross-validation folds
set.seed(4654)

folds_position <- sample(
  rep(1:10, length.out = nrow(train_position))
)

# Define cross-validation error function
cv_error_position <- function(k) {
  
  errors <- unlist(lapply(1:10, function(f) {
    
    # Create training and validation folds
    tr <- train_position[folds_position != f, ]
    te <- train_position[folds_position == f, ]
    
    # Standardize predictors within each fold
    tr_scaled <- scale(tr[, -1])
    
    te_scaled <- scale(
      te[, -1],
      center = attr(tr_scaled, "scaled:center"),
      scale = attr(tr_scaled, "scaled:scale")
    )
    
    # Generate KNN predictions
    pred <- FNN::knn(
      train = tr_scaled,
      test = te_scaled,
      cl = tr$position,
      k = k
    )
    
    # Return incorrect predictions
    pred != te$position
  }))
  
  mean(errors)
}


# Define candidate values of k
k_cv_position <- 1:100

# Calculate cross-validation error for each k
cv_results_position <- data.frame(
  k = k_cv_position,
  Error = sapply(k_cv_position, cv_error_position)
)

# Display results
cv_results_position

# Identify optimal k
best_k_position <- cv_results_position$k[
  which.min(cv_results_position$Error)
]

best_k_position

# Display minimum cross-validation error
min(cv_results_position$Error)

# Display maximum cross-validation accuracy
1 - min(cv_results_position$Error)

# Plot cross-validation error
plot(
  cv_results_position$k,
  cv_results_position$Error,
  type = "b",
  pch = 19,
  col = "steelblue",
  xlab = "Number of Neighbors (k)",
  ylab = "Cross-Validation Error Rate",
  main = "KNN Cross-Validation Error"
)

# Highlight optimal k
abline(
  v = best_k_position,
  col = "red",
  lty = 2
)


# Generate predictions using optimal k
set.seed(4654)

position_knn_final <- FNN::knn(
  train = train_position_scaled,
  test = test_position_scaled,
  cl = train_position_y,
  k = best_k_position
)

# Calculate test accuracy
mean(position_knn_final == test_position_y)

# Calculate test error rate
mean(position_knn_final != test_position_y)

# Generate final confusion matrix
knn_cm_position <- confusionMatrix(
  data = position_knn_final,
  reference = test_position_y
)

knn_cm_position

# Generate initial KNN confusion matrix
knn_initial_cm_position <- confusionMatrix(
  data = position_knn_initial,
  reference = test_position_y
)

# Create model comparison table
position_results <- data.frame(
  Model = c(
    "No-Information Baseline",
    "Initial KNN (k = 5)",
    paste0("Tuned KNN (k = ", best_k_position, ")")
  ),
  Accuracy = c(
    baseline_cm_position$overall["Accuracy"],
    knn_initial_cm_position$overall["Accuracy"],
    knn_cm_position$overall["Accuracy"]
  ),
  Sensitivity = c(
    mean(baseline_cm_position$byClass[, "Sensitivity"]),
    mean(knn_initial_cm_position$byClass[, "Sensitivity"]),
    mean(knn_cm_position$byClass[, "Sensitivity"])
  ),
  Specificity = c(
    mean(baseline_cm_position$byClass[, "Specificity"]),
    mean(knn_initial_cm_position$byClass[, "Specificity"]),
    mean(knn_cm_position$byClass[, "Specificity"])
  ),
  Balanced_Accuracy = c(
    mean(baseline_cm_position$byClass[, "Balanced Accuracy"]),
    mean(knn_initial_cm_position$byClass[, "Balanced Accuracy"]),
    mean(knn_cm_position$byClass[, "Balanced Accuracy"])
  ),
  Kappa = c(
    baseline_cm_position$overall["Kappa"],
    knn_initial_cm_position$overall["Kappa"],
    knn_cm_position$overall["Kappa"]
  )
)

# Round numerical results
position_results[, 2:6] <- round(
  position_results[, 2:6],
  4
)

position_results

# Extract position-specific performance metrics
position_class_results <- data.frame(
  Position = levels(test_position_y),
  Sensitivity = knn_cm_position$byClass[, "Sensitivity"],
  Specificity = knn_cm_position$byClass[, "Specificity"],
  Precision = knn_cm_position$byClass[, "Pos Pred Value"],
  Balanced_Accuracy = knn_cm_position$byClass[, "Balanced Accuracy"],
  row.names = NULL
)

# Round numerical results
position_class_results[, 2:5] <- round(
  position_class_results[, 2:5],
  4
)

position_class_results

# Convert confusion matrix to a data frame
position_heatmap <- as.data.frame(
  knn_cm_position$table
)

# Normalize by actual position
position_heatmap$Proportion <- position_heatmap$Freq /
  ave(
    position_heatmap$Freq,
    position_heatmap$Reference,
    FUN = sum
  )

# Create confusion matrix heatmap
ggplot(
  position_heatmap,
  aes(
    x = Reference,
    y = Prediction,
    fill = Proportion
  )
) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = scales::percent(Proportion, accuracy = 0.1)),
    size = 4
  ) +
  scale_fill_gradient(
    low = "white",
    high = "steelblue",
    labels = scales::percent
  ) +
  scale_y_discrete(
    limits = rev(levels(test_position_y))
  ) +
  labs(
    title = "KNN Position Classification Confusion Matrix",
    x = "Actual Position",
    y = "Predicted Position",
    fill = "Proportion"
  ) +
  theme_minimal() +
  theme(
    panel.grid = element_blank()
  ) +
  coord_equal()


# Plot classification sensitivity by position
ggplot(
  position_class_results,
  aes(x = Position, y = Sensitivity)
) +
  geom_col(
    fill = "steelblue",
    width = 0.65
  ) +
  geom_text(
    aes(label = scales::percent(Sensitivity, accuracy = 0.1)),
    vjust = -0.5,
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::percent,
    limits = c(0, 1)
  ) +
  labs(
    title = "KNN Classification Sensitivity by Position",
    x = "Player Position",
    y = "Sensitivity"
  ) +
  theme_minimal()


























