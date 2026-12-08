rm(list=ls())
library(tidyverse)
library(nflreadr)
library(nflplotR)
library(nnet)

##Vals
current_season <- most_recent_season()
seasons        <- 1999:current_season
test_season    <- current_season - 1   # held out, used only for the final grade
val_season     <- current_season - 2   # used to choose hidden units and decay
n_nets         <- 15                   # networks averaged together

##Load schedules
schedules  <- load_schedules(seasons) |>
  mutate(across(c(home_team, away_team), clean_team_abbrs))

team_stats <- load_team_stats(seasons, summary_level = "week") |>
  mutate(across(c(team, opponent_team), clean_team_abbrs))

##Cleaning data for Neural Network
offense <- team_stats |>
  transmute(
    game_id, team, opponent_team,
    plays        = attempts + sacks_suffered + carries,
    comp_per     = completions / attempts,
    rushing_yards, passing_yards,
    tds          = passing_tds + rushing_tds + special_teams_tds,
    turnovers    = passing_interceptions + sack_fumbles_lost + rushing_fumbles_lost + receiving_fumbles_lost,
    sacks_suffered,
    penalty_yds  = penalty_yards
  )

defense <- offense |>
  transmute(
    game_id, team = opponent_team,
    def_yards_play = (passing_yards + rushing_yards) / plays,
    takeaways      = turnovers,
  )

margins <- schedules |>
  filter(!is.na(result)) |>
  transmute(game_id, home = home_team, away = away_team, result) |>
  pivot_longer(c(home, away), names_to = "side", values_to = "team") |>
  transmute(game_id, team,
            point_diff = if_else(side == "home", result, -result))

team_games <- offense |>
  select(-opponent_team, -plays) |>
  left_join(defense, by = c("game_id", "team")) |>
  left_join(margins, by = c("game_id", "team"))

stat_cols <- setdiff(names(team_games), c("game_id", "team"))

pregame_average <- function(x, new_season, alpha = 0.15, carryover = 0.5,
                            prior = 0) {
  out   <- numeric(length(x))
  state <- prior
  for (i in seq_along(x)) {
    # Pull ratings back toward league average between seasons
    if (i > 1 && new_season[i]) state <- prior + carryover * (state - prior)
    out[i] <- state
    if (!is.na(x[i])) state <- (1 - alpha) * state + alpha * x[i]
  }
  out
}

league_avg <- team_games |>
  semi_join(filter(schedules, season < val_season), by = "game_id") |>
  summarise(across(all_of(stat_cols), \(x) mean(x, na.rm = TRUE)))

timeline <- schedules |>
  select(game_id, season, gameday, home_team, away_team) |>
  pivot_longer(c(home_team, away_team), values_to = "team", names_to = NULL) |>
  left_join(team_games, by = c("game_id", "team")) |>
  arrange(team, gameday) |>
  group_by(team) |>
  mutate(new_season = season != lag(season, default = first(season))) |>
  mutate(across(
    all_of(stat_cols),
    \(x) pregame_average(x, new_season, prior = league_avg[[cur_column()]])
  )) |>
  ungroup() |>
  select(game_id, team, all_of(stat_cols))
