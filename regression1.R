# Can current season player statistics predict next season points per game?

library(dplyr)
library(tidyr)
library(rpart)
library(rpart.plot)
library(caret)
library(randomForest)
library(readr)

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
  select(age, position, minutes_per_game, efg_pct, ft_pct, pts, next_pts, ts_pct, trb_pct, ast_pct, stl_pct, blk_pct, tov_pct, usg_pct, ws, starter_pct, season)

train = final %>% 
  filter(season <= 2022) %>% 
  drop_na() %>% 
  select(-season)

test = final %>% 
  filter(season %in% c(2023, 2024)) %>% 
  drop_na() %>% 
  select(-season)


set.seed(4654)

## single regression tree
big_tree = rpart(next_pts ~ ., data = train, method = "anova", control = rpart.control(minsplit = 5, cp = 0.0005))

cpt <- as_tibble(big_tree$cptable)
iibest <- which.min(cpt$xerror) # which has the lowest CV error
bestcp <- cpt$CP[iibest] # its cp value
cp_1se <- cpt |> filter(xerror <= cpt$xerror[iibest] + cpt$xstd[iibest]) |> slice(1) |> pull(CP) # 1-SE rule
c(bestcp = bestcp, cp_1se = cp_1se)

q1_cv_plot = ggplot(cpt, aes(x = nsplit + 1, y = xerror)) +
  geom_errorbar(aes(ymin = xerror - xstd, ymax = xerror + xstd), width = 0.04, color = "darkgrey") + 
  geom_line(color = "steelblue") + geom_point(color = "steelblue", size = 2.5) + 
  geom_hline(yintercept = cpt$xerror[iibest] + cpt$xstd[iibest], linetype = 2, color = "red3") +
  scale_x_log10() + 
  labs(x = "Tree size (number of leaves, log scale)", 
       y = "CV relative error", 
       title = "Cross Validated Relative Error vs Tree Size",
       subtitle = "Dashed line: minimum error + 1 SE") +
  theme_minimal()

best_tree = prune(big_tree, cp = cp_1se)
pred_tree = predict(best_tree, newdata = test)

rpart.plot(best_tree, extra = 101, roundint = FALSE)

## random forest
rftree = randomForest(next_pts ~ ., ntree = 500, data = train, importance = TRUE)

plot(rftree)

x = train %>% 
  select(-next_pts)

y = train$next_pts

#get best mtry
tune = tuneRF(x, y, ntreeTry = 500) 
best_mtry = tune[which.min(tune[, 2]), 1]

tuned_tree = randomForest(next_pts ~ ., ntree = 500, mtry = best_mtry, data = train, importance = TRUE)

imp = importance(tuned_tree, type = 1, scale = FALSE) %>% 
  as.data.frame() |> 
  rownames_to_column("variable") %>% 
  rename(IncMSE = `%IncMSE`)

ggplot(imp, aes(x = IncMSE, y = fct_reorder(variable, IncMSE))) + 
  geom_col(fill = "steelblue") + 
  labs(
    title = "Variable Importance Plot",
    x = "Increase in OOB MSE when the variable is shuffled",
    y = NULL)

pred_rf = predict(tuned_tree, newdata = test)

## null model
null_pred <- rep(mean(train$next_pts), nrow(test))

## metrics
null_rmse <- sqrt(mean((test$next_pts - null_pred)^2))
null_mae <- mean(abs(test$next_pts - null_pred))
null_rsq <- 0

tree_rmse <- sqrt(mean((test$next_pts - pred_tree)^2))
tree_mae <- mean(abs(test$next_pts - pred_tree))
tree_rsq <- 1 - sum((test$next_pts - pred_tree)^2) / sum((test$next_pts - mean(pred_tree))^2)

rf_rmse <- sqrt(mean((test$next_pts - pred_rf)^2))
rf_mae <- mean(abs(test$next_pts - pred_rf))
rf_rsq <- 1 - sum((test$next_pts - pred_rf)^2) / sum((test$next_pts - mean(pred_rf))^2)

# compare the three
q1_comp_table = data.frame(
  Model = c("Regression Tree", "Random Forest", "Null Model"),
  RMSE = c(tree_rmse, rf_rmse, null_rmse),
  MAE = c(tree_mae, rf_mae, null_mae),
  R2 = c(tree_rsq, rf_rsq, null_rsq)
)

q1_comp_table

cat("final mtry", best_mtry)
cat("final oob", tail(tuned_tree$mse, 1))
