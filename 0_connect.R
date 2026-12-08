# Connect to 6-4-3 API

# load libraries ----
library(tidyverse)
library(httr)
library(rvest)
library(jsonlite)

# Connect to API ----
token_response <- POST(
  "https://api.643charts.com/token",
  body = list(
    client_id = "Partner - Trackman",
    client_secret = "ed9a8718129ff66bacc760105"
  ),
  encode = "json"
)
token_content <- content(token_response, as = "parsed")

# save token ----
token <- token_content$token
