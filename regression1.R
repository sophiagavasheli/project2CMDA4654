# Can current season player statistics predict next season points per game?

library(dplyr)
library(rpart)
library(rpart.plot)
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
  select(age, position, minutes_per_game, fg_pct, three_p_pct, two_p_pct, efg_pct, ft_pct, 
         efg_pct, pts, next_pts, ts_pct, orb_pct, drb_pct, trb_pct, ast_pct, stl_pct, blk_pct, tov_pct, usg_pct, ws, bpm, vorp, starter_pct, season)

train = final %>% 
  filter(season <= 2022) %>% 
  drop_na(next_pts) %>% 
  select(-season)

test = final %>% 
  filter(season %in% c(2023, 2024)) %>% 
  drop_na(next_pts) %>% 
  select(-season)


set.seed(67)

big.tree = rpart(next_pts ~ ., data = train, method = "anova", control = rpart.control(minsplit = 5, cp = 0.0005))

cpt <- as_tibble(big.tree$cptable)
iibest <- which.min(cpt$xerror) # which has the lowest CV error
bestcp <- cpt$CP[iibest] # its cp value
cp_1se <- cpt |> filter(xerror <= cpt$xerror[iibest] + cpt$xstd[iibest]) |> slice(1) |> pull(CP) # 1-SE rule
c(bestcp = bestcp, cp_1se = cp_1se)

ggplot(cpt, aes(x = nsplit + 1, y = xerror)) +
  geom_errorbar(aes(ymin = xerror - xstd, ymax = xerror + xstd), width = 0.04, color = "darkgrey") + 
  geom_line(color = "steelblue") + geom_point(color = "steelblue", size = 2.5) + 
  geom_hline(yintercept = cpt$xerror[iibest] + cpt$xstd[iibest], linetype = 2, color = "red3") +
  scale_x_log10() + 
  labs(x = "Tree size (number of leaves, log scale)", 
       y = "CV relative error (xerror)", 
       title = "Cross Validated Relative Error vs Tree Size",
       subtitle = "Dashed line: minimum xerror + 1 SE") +
  theme_minimal()

best.tree <- prune(big.tree, cp = cp_1se)

rpart.plot(best.tree, extra = 101, roundint = FALSE)

pred =  predict(best.tree, newdata = test)
