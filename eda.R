library(tidyverse)
library(patchwork)
library(ggplot2)

nba_final <- read_csv(
  "data/nba_final.csv",
  show_col_types = FALSE
)


next_season <- nba_final %>%
  select(player_id, season, pts, per) %>%
  rename(
    next_pts = pts,
    next_per = per
  ) %>%
  mutate(
    season = season - 1,
    returns_next_season = 1
  )


nba_eda <- nba_final %>%
  left_join(
    next_season,
    by = c("player_id", "season")
  )


nba_eda <- nba_eda %>%
  mutate(
    # Changes in player performance
    pts_change = next_pts - pts,
    per_change = next_per - per,
    
    # Whether the player returns next season or not
    returns_next_season = case_when(
      season == max(nba_final$season) ~ NA_real_,
      is.na(returns_next_season) ~ 0,
      TRUE ~ 1
    ),
    
    # A preliminary breakout season definition
    breakout = case_when(
      is.na(pts_change) ~ NA_real_,
      pts_change >= 2 ~ 1,
      TRUE ~ 0
    ),
    
    # Age categories
    age_group = cut(
      age,
      breaks = c(-Inf, 22, 26, 30, 34, Inf),
      labels = c("22 and under",
                 "23-26",
                 "27-30",
                 "31-34",
                 "35 and over")
    ),
    
    # Proportion of games started
    starter_pct = games_started / games
  )

nba_eda %>%
  filter(player == "LeBron James") %>%
  arrange(season) %>%
  select(
    player,
    season,
    age,
    pts,
    next_pts,
    pts_change,
    per,
    next_per,
    per_change,
    returns_next_season,
    breakout
  ) %>%
  print(n = Inf, width = Inf)

nba_eda %>%
  count(returns_next_season) %>%
  mutate(percentage = round(n / sum(n) * 100, 2))

nba_eda %>%
  filter(!is.na(breakout)) %>%
  count(breakout) %>%
  mutate(percentage = round(n / sum(n) * 100, 2))

nba_eda %>%
  select(
    next_pts,
    next_per,
    pts_change,
    per_change,
    returns_next_season,
    breakout,
    age_group,
    starter_pct
  ) %>%
  summarise(across(everything(), ~ sum(is.na(.))))


nba_eda %>%
  group_by(season) %>%
  summarise(
    total_players = n(),
    returned = sum(returns_next_season == 1, na.rm = TRUE),
    did_not_return = sum(returns_next_season == 0, na.rm = TRUE),
    unknown = sum(is.na(returns_next_season)),
    return_rate = mean(returns_next_season, na.rm = TRUE) * 100
  )

nba_eda <- nba_eda %>%
  mutate(
    pts_change = round(next_pts - pts, 1),
    per_change = round(next_per - per, 1),
    breakout = case_when(
      is.na(pts_change) ~ NA_real_,
      pts_change >= 2 ~ 1,
      TRUE ~ 0
    )
  )


nba_explore <- nba_eda %>%
  filter(season <= 2022)

nba_test_future <- nba_eda %>%
  filter(season %in% c(2023, 2024))


theme_nba <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    plot.subtitle = element_text(
      color = "gray40"
    ),
    panel.grid.minor = element_blank(),
    axis.title = element_text(face = "bold"),
    legend.position = "bottom"
  )

nba_blue <- "#17408B"
nba_red <- "#C9082A"

performance_summary <- nba_explore %>%
  select(
    pts,
    per,
    minutes_per_game,
    ws
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "value"
  ) %>%
  group_by(variable) %>%
  summarise(
    n = sum(!is.na(value)),
    mean = mean(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE),
    min = min(value, na.rm = TRUE),
    q1 = quantile(value, 0.25, na.rm = TRUE),
    median = median(value, na.rm = TRUE),
    q3 = quantile(value, 0.75, na.rm = TRUE),
    max = max(value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    across(where(is.numeric), ~ round(.x, 2))
  )

print(performance_summary, width = Inf)

p1 <- ggplot(nba_explore, aes(x = pts)) +
  geom_histogram(
    binwidth = 1,
    fill = nba_blue,
    color = "white"
  ) +
  geom_vline(
    xintercept = mean(nba_explore$pts, na.rm = TRUE),
    color = nba_red,
    linetype = "dashed",
    linewidth = 1
  ) +
  labs(
    title = "Distribution of Points per Game",
    x = "Points per Game",
    y = "Player-Season Count"
  ) +
  theme_nba

p1


p2 <- ggplot(nba_explore, aes(x = per)) +
  geom_histogram(
    binwidth = 1,
    fill = nba_blue,
    color = "white"
  ) +
  geom_vline(
    xintercept = 15,
    color = nba_red,
    linetype = "dashed",
    linewidth = 1
  ) +
  labs(
    title = "Distribution of Player Efficiency Rating",
    subtitle = "Dashed line: league PER benchmark of 15",
    x = "Player Efficiency Rating (PER)",
    y = "Player-Season Count"
  ) +
  theme_nba

p2

p3 <- ggplot(nba_explore, aes(x = minutes_per_game)) +
  geom_histogram(
    binwidth = 2,
    fill = nba_blue,
    color = "white"
  ) +
  labs(
    title = "Distribution of Playing Time",
    x = "Minutes per Game",
    y = "Player-Season Count"
  ) +
  theme_nba

p3

p4 <- ggplot(nba_explore, aes(x = ws)) +
  geom_histogram(
    binwidth = 0.5,
    fill = nba_blue,
    color = "white"
  ) +
  labs(
    title = "Distribution of Win Shares",
    x = "Win Shares",
    y = "Player-Season Count"
  ) +
  theme_nba

p4

performance_plots <- (p1 | p2) / (p3 | p4)

performance_plots

nba_explore %>%
  arrange(desc(per)) %>%
  select(
    player,
    season,
    age,
    games,
    minutes_per_game,
    total_minutes,
    pts,
    per
  ) %>%
  head(10) %>%
  print(width = Inf)

nba_explore %>%
  arrange(per) %>%
  select(
    player,
    season,
    age,
    games,
    minutes_per_game,
    total_minutes,
    pts,
    per
  ) %>%
  head(10) %>%
  print(width = Inf)


p5 <- ggplot(
  nba_explore,
  aes(x = total_minutes, y = per)
) +
  geom_point(
    color = nba_blue,
    alpha = 0.35,
    size = 1.5
  ) +
  geom_hline(
    yintercept = 15,
    color = nba_red,
    linetype = "dashed"
  ) +
  labs(
    title = "Player Efficiency vs. Total Minutes Played",
    x = "Total Minutes Played",
    y = "Player Efficiency Rating (PER)"
  ) +
  theme_nba

p5

nba_qualified <- nba_explore %>%
  filter(total_minutes >= 250)


p2_qualified <- ggplot(nba_qualified, aes(x = per)) +
  geom_histogram(
    binwidth = 1,
    fill = nba_blue,
    color = "white"
  ) +
  geom_vline(
    xintercept = 15,
    color = nba_red,
    linetype = "dashed",
    linewidth = 1
  ) +
  labs(
    title = "Distribution of Player Efficiency Rating",
    subtitle = "Players with at least 250 total minutes",
    x = "Player Efficiency Rating (PER)",
    y = "Player-Season Count"
  ) +
  theme_nba

p2_qualified


ggplot(nba_qualified, aes(x = age, y = per)) +
  geom_point(alpha = 0.2, color = "steelblue") +
  geom_smooth(method = "loess", color = "red") +
  labs(
    title = "Player Efficiency vs. Age",
    x = "Age",
    y = "Player Efficiency Rating (PER)"
  ) +
  theme_minimal()

ggplot(nba_explore, aes(x = pts, y = next_pts)) +
  geom_point(alpha = 0.3, color = "steelblue") +
  geom_smooth(method = "lm", color = "red") +
  labs(
    title = "Current vs. Next-Season Points per Game",
    x = "Current Season PPG",
    y = "Next Season PPG"
  ) +
  theme_minimal()

ggplot(nba_qualified, aes(x = per, y = next_per)) +
  geom_point(alpha = 0.3, color = "steelblue") +
  geom_smooth(method = "lm", color = "red") +
  labs(
    title = "Current vs. Next-Season PER",
    x = "Current Season PER",
    y = "Next Season PER"
  ) +
  theme_minimal()

ggplot(nba_explore, aes(x = factor(breakout), y = age)) +
  geom_boxplot(fill = "steelblue") +
  labs(
    title = "Age by Breakout Status",
    x = "Breakout Status (0 = No, 1 = Yes)",
    y = "Age"
  ) +
  scale_x_discrete(na.translate = FALSE) +
  theme_minimal()

ggplot(nba_explore,
       aes(x = factor(breakout), y = minutes_per_game)) +
  geom_boxplot(fill = "steelblue") +
  labs(
    title = "Playing Time by Breakout Status",
    x = "Breakout Status (0 = No, 1 = Yes)",
    y = "Minutes per Game"
  ) +
  scale_x_discrete(na.translate = FALSE) +
  theme_minimal()

ggplot(nba_explore,
       aes(x = factor(returns_next_season),
           y = minutes_per_game)) +
  geom_boxplot(fill = "steelblue") +
  labs(
    title = "Playing Time by Next-Season Return Status",
    x = "Returned Next Season (0 = No, 1 = Yes)",
    y = "Minutes per Game"
  ) +
  theme_minimal()

ggplot(nba_explore,
       aes(x = factor(returns_next_season), y = age)) +
  geom_boxplot(fill = "steelblue") +
  labs(
    title = "Age by Next-Season Return Status",
    x = "Returned Next Season (0 = No, 1 = Yes)",
    y = "Age"
  ) +
  theme_minimal()

ggplot(nba_qualified, aes(x = position, y = trb)) +
  geom_boxplot(fill = "steelblue") +
  labs(
    title = "Rebounds per Game by Position",
    x = "Position",
    y = "Rebounds per Game"
  ) +
  theme_minimal()

ggplot(nba_qualified, aes(x = position, y = ast)) +
  geom_boxplot(fill = "steelblue") +
  labs(
    title = "Assists per Game by Position",
    x = "Position",
    y = "Assists per Game"
  ) +
  theme_minimal()




























