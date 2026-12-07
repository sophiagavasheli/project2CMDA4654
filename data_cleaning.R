library(tidyverse)

per_game_2025 <- read_csv("data/per_game/per_game_2025.csv")

advanced_2025 <- read_csv("data/advanced/advanced_2025.csv")


keep_season_totals <- function(df) {
  
  df %>%
    filter(
      !is.na(player_id),
      player_id != "-9999",
      player != "League Average"
    ) %>%
    group_by(player_id) %>%
    filter(
      n() == 1 |
        str_detect(team, "^(TOT|[0-9]+TM)$")
    ) %>%
    ungroup()
}

clean_per_game <- function(year) {
  
  df <- read_csv(
    paste0("data/per_game/per_game_", year, ".csv"),
    show_col_types = FALSE
  )
  
  df <- df %>%
    rename(
      player_id = `Player-additional`,
      player = Player,
      age = Age,
      team = Team,
      position = Pos,
      games = G,
      games_started = GS,
      minutes_per_game = MP,
      fg_pct = `FG%`,
      three_p = `3P`,
      three_pa = `3PA`,
      three_p_pct = `3P%`,
      two_p = `2P`,
      two_pa = `2PA`,
      two_p_pct = `2P%`,
      efg_pct = `eFG%`,
      ft_pct = `FT%`
    ) %>%
    select(-Rk) %>%
    rename_with(tolower) %>%
    mutate(season = year) %>%
    keep_season_totals()
  
  return(df)
}

clean_advanced <- function(year) {
  
  df <- read_csv(
    paste0("data/advanced/advanced_", year, ".csv"),
    show_col_types = FALSE
  )
  
  df <- df %>%
    rename(
      player_id = `Player-additional`,
      player = Player,
      age = Age,
      team = Team,
      position = Pos,
      games = G,
      games_started = GS,
      total_minutes = MP,
      ts_pct = `TS%`,
      three_par = `3PAr`,
      ftr = FTr,
      orb_pct = `ORB%`,
      drb_pct = `DRB%`,
      trb_pct = `TRB%`,
      ast_pct = `AST%`,
      stl_pct = `STL%`,
      blk_pct = `BLK%`,
      tov_pct = `TOV%`,
      usg_pct = `USG%`,
      ws_per_48 = `WS/48`
    ) %>%
    select(-Rk) %>%
    rename_with(tolower) %>%
    mutate(season = year) %>%
    keep_season_totals()
  
  return(df)
}

merge_season <- function(year) {
  
  per_game <- clean_per_game(year)
  advanced <- clean_advanced(year)
  
  # Check that each player appears exactly once
  stopifnot(!anyDuplicated(per_game$player_id))
  stopifnot(!anyDuplicated(advanced$player_id))
  
  # Check that both datasets contain the same players
  stopifnot(
    setequal(per_game$player_id, advanced$player_id)
  )
  
  # Remove overlapping columns from advanced data
  advanced <- advanced %>%
    select(
      -player,
      -age,
      -team,
      -position,
      -games,
      -games_started,
      -any_of("awards")
    )
  
  # Merge datasets
  merged <- per_game %>%
    left_join(
      advanced,
      by = c("player_id", "season")
    )
  
  return(merged)
}

years <- 2016:2025

nba_final <- map_dfr(years, merge_season)

write_csv(nba_final, "data/nba_final.csv")









