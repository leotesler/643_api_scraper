# Connect to 6-4-3 API

# load libraries ----
library(tidyverse)
library(httr)
library(rvest)
library(jsonlite)

# Connect to API ----
base_url <- "https://api.643charts.com"
.api <- new.env()

get_token <- function() {
  client_id <- Sys.getenv("SIXFOURTHREE_CLIENT_ID")
  client_secret <- Sys.getenv("SIXFOURTHREE_CLIENT_SECRET")
  if (!nzchar(client_id) || !nzchar(client_secret)) {
    stop("Missing client ID or client secret.")
  }
  response <- RETRY(
    "POST", paste0(base_url, "/token"),
    body = list(
      client_id = client_id,
      client_secret = client_secret
    ),
    encode = "json",
    times = 3,
    pause_base = 2,
    quiet = TRUE
  )
  if (http_error(response)) stop("Token request failed: HTTP ", status_code(response))
  token <- content(response, as = "parsed")$token
  if (is.null(token)) stop("No token returned.")
  token
}

api_call <- function(method, path, body = NULL, pause = 0.1) {
  if (is.null(.api$token)) .api$token <- get_token()
  
  send <- function() {
    args <- list(
      verb = method,
      url = paste0(base_url, path),
      add_headers(Authorization = paste("Bearer", .api$token)),
      times = 4,
      pause_base = 2,
      quiet = TRUE,
      terminate_on = c(400, 401, 403, 404)
    )
    if (!is.null(body)) {
      args <- c(args, list(
        content_type_json(),
        body = toJSON(body, auto_unbox = TRUE, null = "null"),
        encode = "raw"
      ))
    }
    do.call(RETRY, args)
  }
  
  response <- send()
  if (status_code(response) == 401) {
    .api$token <- get_token()
    resp <- send()
  }
  Sys.sleep(pause)
  
  if (http_error(response)) {
    warning("API ", method, " ", path, " failed: HTTP ", status_code(response), call. = FALSE)
    return(NULL)
  }
  fromJSON(content(response, as = "text", encoding = "UTF-8"))
}

as_tbl <- function(x) {
  if (is.null(x) || length(x) == 0) tibble::tibble() else tibble::as_tibble(x)
}

# token_response <- POST(
#   "https://api.643charts.com/token",
#   body = list(
#     client_id = "Partner - Trackman",
#     client_secret = "ed9a8718129ff66bacc760105"
#   ),
#   encode = "json"
# )
# token_content <- content(token_response, as = "parsed")
# 
# # save token ----
# token <- token_content$token
