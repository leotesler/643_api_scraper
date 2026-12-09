# Get PBP data with game_id

# load libraries ----
library(tidyverse)
library(here)
library(rvest)
library(httr)
library(jsonlite)

# load game list ----
load(here("games/games.rds"))

# functions ----
get_players <- function(team_id, season_id) {
  response <- api_call("GET", paste0("/players/", team_id, "/", season_id))
  as_tbl(response$result) |> 
    mutate(full_name = str_c(last_name, first_name, sep = ", ")) |> 
    select(player_id, full_name)
}

get_pbp <- function(game) {
  stopifnot(nrow(game) == 1)
  
  response <- api_call(
    "POST",
    "/data/general/events",
    body = list(
      batter_id = NULL,
      game_id = as.numeric(game$game_id),
      pitcher_id = NULL
    )
  )
  
  pbp_data_raw <- as_tbl(response$result)
  if (nrow(pbp_data_raw) == 0) stop("No play-by-play data is available for this game.")
  
  players <- bind_rows(
    get_players(game$home_team, game$season_id),
    get_players(game$visitor_team, game$season_id)
  ) |> 
    distinct()
  
  pbp_joined <- pbp_data_raw |> 
    left_join(players, by = join_by(batter_id == player_id)) |> 
    rename(batter_name = full_name) |> 
    left_join(players, by = join_by(pitcher_id == player_id)) |> 
    rename(pitcher_name = full_name)
  
  pbp_joined |> 
    group_by(inning, inning_top) |> 
    mutate(outs = cumsum(outs_recorded) - outs_recorded) |> 
    ungroup() |> 
    unnest(pitches) |> 
    janitor::clean_names() |> 
    mutate(
      call = case_when(
        hbp ~ "HitByPitch",
        ball ~ "BallCalled",
        strike ~ "StrikeCalled",
        swinging_strike ~ "StrikeSwinging",
        foul ~ "FoulBallNotFieldable",
        ball_in_play ~ "InPlay"
      ),
      `pitch no` = row_number(),
      date = game$game_date,
      time = NA_character_,
      `call type` = NA_character_,
      `pitch type` = NA_character_,
      `type confidence` = NA_character_,
      `release speed` = NA_integer_,
      `spin rate` = NA_integer_,
      `spin dir` = NA_integer_,
      `location height` = NA_integer_,
      `location side` = NA_character_,
      `location speed` = NA_integer_,
      `zone top` = NA_integer_,
      `zone bottom` = NA_integer_,
      pfx_x = NA_integer_,
      pfx_z = NA_integer_,
      x0 = NA_integer_,
      y0 = NA_integer_,
      z0 = NA_integer_,
      vx0 = NA_integer_,
      vy0 = NA_integer_,
      vz0 = NA_integer_,
      ax = NA_integer_,
      ay = NA_integer_,
      az = NA_integer_,
      break_y = NA_integer_,
      break_angle = NA_integer_,
      break_length = NA_integer_,
      description = case_when(
        hit & single ~ "Single",
        hit & double ~ "Double",
        hit & triple ~ "Triple",
        hit & hr ~ "Home Run",
        rch_ci ~ "Catcher's Interference",
        rch_err ~ "Error",
        rch_fc ~ "Fielder's Choice",
        strikeout & strikeout_looking ~ "Strikeout Looking",
        strikeout & !strikeout_looking ~ "Strikeout Swinging",
        out & !(strikeout | strikeout_looking | double_play | triple_play | sacrifice_fly | sacrifice_hit) ~ "Out",
        out & double_play ~ "Double Play",
        out & triple_play ~ "Triple Play",
        sacrifice_fly | sacrifice_hit ~ "Sacrifice",
        base_on_balls & !intentional_bb ~ "Walk",
        base_on_balls & intentional_bb ~ "Intentional Walk"
      ),
      home_team_id = game$home_team,
      away_team_id = game$visitor_team
    ) |> 
    rename(
      `pitcher name` = pitcher_name,
      `pitcher id` = pitcher_id,
      `pitcher throws` = pitcher_throws,
      `batter name` = batter_name,
      `batter id` = batter_id,
      `batter stands` = batter_side,
      balls = cnt_balls,
      strikes = cnt_strikes,
      game_pk = game_id
    ) |> 
    select(
      `pitch no`, date, time, `pitcher name`, `pitcher id`, `pitcher throws`,
      `batter name`, `batter id`, `batter stands`, balls, strikes, outs,
      `call type`, `pitch type`, `type confidence`, `release speed`,
      `spin rate`, `spin dir`, `location height`, `location side`, `location speed`,
      `zone top`, `zone bottom`, pfx_x, pfx_z, x0, y0, z0, vx0, vy0, vz0, ax, ay, az,
      break_y, break_angle, break_length, description, home_team_id, away_team_id, game_pk
    )
}
