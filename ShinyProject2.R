library(shiny)
library(tidyverse)
library(plotly)

nfl <- read_csv("NFLInjuries22-24.csv", show_col_types = FALSE)
seasons <- c("2022-23", "2023-24", "2024-25")

team_counts <- nfl %>%
  dplyr::filter(
    game_type == "REG",
    season_label %in% seasons,
    !is.na(team),
    team != "") %>%
  dplyr::filter(if_any(
    c(
      report_primary_injury,
      report_secondary_injury,
      practice_primary_injury,
      practice_secondary_injury), ~ str_detect(coalesce(.x, ""), regex("concuss", ignore_case = TRUE)))) %>%
  count(season_label, team, name = "listings")

team_fill <- scales::col_numeric(
  palette = c("#CFE5F5", "#08306B"),
  domain = c(0, max(1, team_counts$listings)))

ui <- fluidPage(
  titlePanel("How were concussion listings distributed across NFL teams?"),
  selectInput("season", "Choose season", choices = seasons),
  plotlyOutput("team_treemap", height = "600px"))

server <- function(input, output) {
  output$team_treemap <- renderPlotly({
    selected_teams <- team_counts %>%
      dplyr::filter(season_label == input$season) %>%
      arrange(desc(listings), team)
    
    validate(need(
      nrow(selected_teams) > 0,
      "No concussion-related listings are available for this season."))
    
    season_total <- sum(selected_teams$listings)
    
    tiles <- selected_teams %>%
      transmute(
        id = paste0("team-", team),
        label = team,
        parent = "nfl",
        listings,
        fill = team_fill(listings),
        hover_label = paste0(
          "<b>", team, "</b><br>",
          listings, " concussion-related listings<br>",
          scales::percent(listings / season_total, accuracy = 0.1),
          " of the season total")) %>%
      add_row(
        id = "nfl",
        label = "NFL",
        parent = "",
        listings = season_total,
        fill = "#E7EEF5",
        hover_label = paste0("<b>NFL total</b><br>", season_total, " listings"),
        .before = 1)
    
    plot_ly(
      data = tiles,
      type = "treemap",
      ids = ~id,
      labels = ~label,
      parents = ~parent,
      values = ~listings,
      branchvalues = "total",
      textinfo = "label+value",
      text = ~hover_label,
      hovertemplate = "%{text}<extra></extra>",
      marker = list(
        colors = tiles$fill,
        line = list(color = "white", width = 2))) %>%
      plotly::layout(margin = list(t = 10, r = 10, b = 10, l = 10))})}

shinyApp(ui = ui, server = server)
