# Get PBP data with game_id

# load libraries ----
library(tidyverse)
library(here)
library(rvest)
library(httr)
library(jsonlite)

# load game list ----
load(here("games/games.rds"))

# load token ----
source("0_connect.R")

# get specific game ----
game_selected <- games |> 
  filter(
    game_date == "2026-05-16",
    home_name == "Northwestern"
  )

# load pbp data ----
pbp_url <- "https://api.643charts.com/data/general/events"
pbp_response <- POST(
  pbp_url,
  add_headers(
    Authorization = paste("Bearer", token)
  ),
  content_type_json(),
  body = toJSON(
    list(batter_id = NULL, game_id = as.numeric(game_selected$game_id), pitcher_id = NULL),
    auto_unbox = TRUE,
    null = "null"
  ),
  encode = "raw"
)
pbp_raw <- content(pbp_response, as = "text", encoding = "UTF-8")
pbp_json <- fromJSON(pbp_raw)

pbp_data_raw <- pbp_json$result |> 
  tibble()

# join players ----
home_player_url <- paste0("https://api.643charts.com/players/", as.character(game_selected$home_team), "/", as.character(game_selected$season_id))
home_player_response <- GET(
  home_player_url,
  add_headers(
    Authorization = paste("Bearer", token)
  )
)
home_player_raw <- content(home_player_response, as = "text", encoding = "UTF-8")
home_players <- fromJSON(home_player_raw)$result |> 
  tibble() |> 
  mutate(full_name = str_c(last_name, first_name, sep = ", ")) |> 
  select(player_id, full_name)

away_player_url <- paste0("https://api.643charts.com/players/", as.character(game_selected$visitor_team), "/", as.character(game_selected$season_id))
away_player_response <- GET(
  away_player_url,
  add_headers(
    Authorization = paste("Bearer", token)
  )
)
away_player_raw <- content(away_player_response, as = "text", encoding = "UTF-8")
away_players <- fromJSON(away_player_raw)$result |> 
  tibble() |> 
  mutate(full_name = str_c(last_name, first_name, sep = ", ")) |> 
  select(player_id, full_name)

players <- bind_rows(home_players, away_players) |> 
  distinct()

pbp_joined <- pbp_data_raw |> 
  left_join(players, by = join_by(batter_id == player_id)) |> 
  rename(batter_name = full_name) |> 
  left_join(players, by = join_by(pitcher_id == player_id)) |> 
  rename(pitcher_name = full_name)

# expand pitches ----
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
    date = game_selected$game_date,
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
    home_team_id = game_selected$home_team,
    away_team_id = game_selected$visitor_team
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
