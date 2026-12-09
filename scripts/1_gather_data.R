# Gather Data 6-4-3 API

# load libraries ----
library(tidyverse)
library(httr)
library(rvest)
library(jsonlite)

# load token ----
source("scripts/0_connect.R")

# sports ----
sports_url <- "https://api.643charts.com/sports"
sports_response <- GET(
  sports_url,
  add_headers(
    Authorization = paste("Bearer", token)
  ),
  query = list(param1 = "value1")
)
sports_raw <- content(sports_response, as = "text", encoding = "UTF-8")

sports <- fromJSON(sports_raw)$sports |> 
  tibble()

# leagues ----
leagues_url <- "https://api.643charts.com/leagues"
leagues_response <- GET(
  leagues_url,
  add_headers(
    Authorization = paste("Bearer", token)
  ),
  query = list(param1 = "value1")
)
leagues_raw <- content(leagues_response, as = "text", encoding = "UTF-8")

leagues <- fromJSON(leagues_raw)$leagues |> 
  tibble()

# seasons ----
seasons_url <- "https://api.643charts.com/seasons"
seasons_response <- GET(
  seasons_url,
  add_headers(
    Authorization = paste("Bearer", token)
  ),
  query = list(param1 = "value1")
)
seasons_raw <- content(seasons_response, as = "text", encoding = "UTF-8")

seasons <- fromJSON(seasons_raw)$seasons |> 
  tibble()

# conferences ----
conferences_url <- "https://api.643charts.com/conferences"
conferences_response <- GET(
  conferences_url,
  add_headers(
    Authorization = paste("Bearer", token)
  ),
  query = list(param1 = "value1")
)
conferences_raw <- content(conferences_response, as = "text", encoding = "UTF-8")

conferences <- fromJSON(conferences_raw)$conferences |> 
  tibble()

# join for team retrieval ----
conference_map <- sports |> 
  left_join(leagues, by = "sport_id") |> 
  left_join(seasons, by = "league_id") |> 
  left_join(conferences, by = "league_id") |> 
  filter(!is.na(conference_abb)) |> 
  distinct(season_id, conference_id)

# teams ----
teams_list <- list()

for (i in seq_len(nrow(conference_map))) {
  conference_id <- conference_map$conference_id[i]
  season_id <- conference_map$season_id[i]
  
  teams_url <- paste0("https://api.643charts.com/teams/", as.character(conference_id), "/", as.character(season_id))
  teams_response <- GET(
    teams_url,
    add_headers(
      Authorization = paste("Bearer", token)
    )
  )
  
  teams_response$headers$`ratelimit-limit` <- "10000"
  teams_response$headers$`ratelimit-remaining` <- "10000"
  
  teams_raw <- content(teams_response, as = "text", encoding = "UTF-8")
  
  teams_data <- fromJSON(teams_raw)$teams |> 
    tibble() |> 
    mutate(
      season_id = season_id,
      conference_id = conference_id,
      .before = 1
    )
  
  teams_list[[paste0(as.character(conference_id), "_", as.character(season_id))]] <- teams_data
}

teams <- bind_rows(teams_list)

# games ----
games_list <- list()

for (j in seq_len(nrow(teams))) {
  team_id <- teams$team_id[j]
  season_id <- teams$season_id[j]
  
  games_url <- paste0("https://api.643charts.com/games/schedule/", team_id, "/", season_id)
  games_response <- GET(
    games_url,
    add_headers(
      Authorization = paste("Bearer", token)
    )
  )
  
  games_response$headers$`ratelimit-limit` <- "30000"
  games_response$headers$`ratelimit-remaining` <- "30000"
  
  games_raw <- content(games_response, as = "text", encoding = "UTF-8")
  
  games_data <- fromJSON(games_raw)$result |> 
    tibble() |> 
    mutate(season_id = season_id)
  
  games_list[[paste0(as.character(team_id), "_", as.character(season_id))]] <- games_data
}

games <- bind_rows(games_list) |> 
  separate(game_date, into = c("game_date", "start_time"), sep = "T")

# save games ----
dir.create("games")

save(games, file = "games/games.rds")

# box scores ----
box_scores_url <- "https://api.643charts.com/data/general/box-scores"
box_scores_response <- POST(
  box_scores_url,
  add_headers(
    Authorization = paste("Bearer", token)
  ),
  body = list(placeholder = "x"),
  encode = "json"
)
box_scores_raw <- content(box_scores_response, as = "text", encoding = "UTF-8")

box_scores <- fromJSON(box_scores_raw)$box_scores |> 
  tibble()
