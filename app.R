# Build Shiny App

# load libraries ----
library(tidyverse)
library(shiny)
library(jsonlite)

# source scripts ----
source("scripts/0_connect.R")
source("scripts/2_get_pbp.R")

# load data ----
games <- readRDS("data/games.rds")
meta <- if (file.exists("data/meta.json")) read_json("data/meta.json") else NULL

# process data ----
game_dates <- games |> 
  filter(!is.na(game_date), game_date <= as.character(Sys.Date())) |> 
  pull(game_date) |> 
  unique() |> 
  sort(decreasing = TRUE)

home_names <- games |> 
  filter(!is.na(home_name)) |> 
  distinct(home_name) |> 
  arrange(home_name) |> 
  pull()

# build app ----
ui <- fluidPage(
  titlePanel("College Baseball Play-by-Play"),
  sidebarLayout(
    sidebarPanel(
      selectInput("date", "Game date", choices = game_dates),
      selectInput("game", "Home team", choices = home_names),
      actionButton("go", "Get PBP data", class = "btn-primary"),
      br(), br(),
      downloadButton("dl", "Download CSV"),
      if (!is.null(meta)) helpText("Game list last updated: ", meta$updated_at)
    ),
    mainPanel(textOutput("status"), tableOutput("pbp"))
  )
)

server <- function(input, output, session) {
  observeEvent(input$date, {
    day <- games |> 
      filter(game_date == input$date) |> 
      arrange(home_name, start_time) |> 
      group_by(home_name) |> 
      mutate(
        label = if (n() > 1) paste0(home_name, " - Game ", row_number()) else home_name
      ) |> 
      ungroup()
    updateSelectInput(
      session,
      "game",
      choices = setNames(as.character(day$game_id), day$label)
    )
  })
  
  pbp <- eventReactive(input$go, {
    req(input$game)
    game <- fgilter(games, as.character(game_id) == input$game)
    withProgress(message = "Fetching play-by-play data ...", {
      tryCatch(get_pbp(game), error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 8)
        NULL
      })
    })
  })
  
  output$status <- renderText({
    d <- pbp()
    if (is.null(d)) "" else sprintf("%d pitches loaded (showing first 100 rows).", nrow(d))
  })
  output$pbp <- renderTable(head(req(pbp()), 100))
  
  output$dl <- downloadHandler(
    filename = function() paste0("pbp_", input$date, "_", input$game, ".csv"),
    content = function(file) write.csv(req(pbp()), file, row.names = FALSE, na = "")
  )
}

shinyApp(ui, server)