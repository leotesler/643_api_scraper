# Update Game List

# load libraries ----
library(tidyverse)
library(here)
library(httr)
library(rvest)
library(jsonlite)

# source connection script ----
source("scripts/0_connect.R")

# load data ----
dir.create("data", showWarnings = FALSE)
games_path <- "data/games.rds"

full_refresh <- tolower(Sys.getenv("FULL_REFRESH", "false")) == "true"
season_override <- Sys.getenv("SEASON_IDS", "")

sports <- as_tbl(api_call("GET", "/sports")$sports)
leagues <- as_tbl(api_call("GET", "/leagues")$leagues)
seasons <- as_tbl(api_call("GET", "/seasons")$seasons)
conferences <- as_tbl(api_call("GET", "/conferences")$conferences)

# join data ----
conference_map <- sports |> 
  left_join(leagues, by = "sport_id") |> 
  left_join(seasons, by = "league_id") |> 
  left_join(conferences, by = "league_id") |> 
  filter(!is.na(conference_abb)) |> 
  distinct(season_id, conference_id)

# seasons to pull ----
if (nzchar(season_override)) {
  target_seasons <- as.numeric(strsplit(season_override, ",")[[1]])
} else if (full_refresh) {
  target_seasons <- unique(conference_map$season_id)
} else {
  target_seasons <- seasons |> 
    group_by(league_id) |> 
    slice_max(season_id, n = 1, with_ties = FALSE) |> 
    pull(season_id)
}
#message("Target seasons: ", paste(target_seasons, collapse = ", "))
conference_map <- filter(conference_map, season_id %in% target_seasons)

# teams to pull ----
teams <- map2(
  conference_map$conference_id, conference_map$season_id,
  \(conf, season) {
    res <- api_call("GET", paste0("/teams/", conf, "/", season))
    as_tbl(res$teams) |> 
      mutate(season_id = season,
             conference_id = conf,
             .before = 1)
  }
) |> 
  bind_rows()
if (nrow(teams) == 0) stop("No teams retrieved, aborting scrape.")

# games to pull ----
fresh <- map2(
  teams$team_id, teams$season_id,
  \(team, season) {
    res <- api_call("GET", paste0("/games/schedule/", team, "/", season))
    as_tbl(res$result) |> 
      mutate(season_id = season)
  }
) |> 
  bind_rows()
if (nrow(fresh) == 0) stop ("No games retrieved, aborting scrape.")

fresh <- fresh |> 
  distinct(game_id, .keep_all = TRUE) |> 
  separate(game_date, into = c("game_date", "start_time"),
           sep = "T", extra = "merge", fill = "right")

old <- if (file.exists(games_path)) readRDS(games_path) else NULL
n_new <- if (is.null(old)) nrow(fresh) else nrow(anti_join(fresh, old, by = "game_id"))

games <- if (is.null(old)) fresh else
  bind_rows(fresh, filter(old, !game_id %in% fresh$game_id))
games <- arrange(games, game_date, start_time)

saveRDS(games, games_path)
write_json(
  list(updated_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
       n_games = nrow(games), n_new = n_new),
  "data/meta.json", auto_unbox = TRUE, pretty = TRUE
)
message(sprintf("Scrape finished. %d games total, %d new.", nrow(games), n_new))