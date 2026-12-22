library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(lubridate)
library(plotly)
library(packcircles)

# --- DANE I WSPÓLNA PALETA ---
spotify_all <- readRDS("data_clean/spotify_all.rds") %>%
  mutate(date_local = as.Date(date_local))

all_people <- sort(unique(spotify_all$person_id))
available_years <- sort(unique(lubridate::year(spotify_all$date_local)))
default_year <- max(available_years)
initial_b <- setdiff(all_people, all_people[1])

base_palette <- c("#ef7d45", "#2b8cbe", "#31a354", "#756bb1")
person_colors <- setNames(
  base_palette[((seq_along(all_people) - 1L) %% length(base_palette)) + 1L],
  all_people
)

# --- FUNKCJE POMOCNICZE ---
build_artists_months <- function(df, person, year) {
  
  by_months <- df
  
  if(year != "All") {
    by_months <- by_months %>%
      filter(year(date_local) == as.integer(year))
  }
  
  by_months <- by_months %>%
    filter(person_id == person,
           !is.na(song_name), !is.na(artist_name)) %>%
    mutate(month_val = month(date_local, label = TRUE, abbr = FALSE)) %>%
    group_by(month_val, artist_name) %>%
    summarise(sum_min = sum(min_played, na.rm = TRUE),
              count_tracks = n(), .groups = "drop") %>%
    mutate(sum_min = coalesce(sum_min, 0))
}

make_artists_bubble <- function(artist_df, person, year) {
  rgb_val <- col2rgb(person_colors[person])
  fill_rgba <- sprintf("rgba(%d,%d,%d,0.55)", rgb_val[1], rgb_val[2], rgb_val[3])

  artist_df <- artist_df %>%
    group_by(artist_name) %>%
    summarise(sum_min = sum(sum_min)) %>%
    slice_max(order_by = sum_min, n = 10) %>%
    mutate(layout = circleProgressiveLayout(sum_min, sizetype = "area"))
  
  verts <- circleLayoutVertices(artist_df$layout, npoints = 60)
  verts$label <- artist_df$artist_name[verts$id]
  
  # czy chcemy by było top 5 z napisami czy że od jakiegos rozmiaru jest
  # labelled <- artist_df[artist_df$layout$radius > max(artist_df$layout$radius) / 3, ]
  
  labelled <- artist_df %>%
    slice_max(order_by = sum_min, n = 3)
  
  plot_ly(source = "bubbles") %>%
    add_polygons(
      data = verts, x = ~x, y = ~y,
      split = ~label, fillcolor = fill_rgba,
      line = list(color = "white", width = 1),
      hoveron = "fills", hoverinfo = "skip",
      text = ~paste0(label, ": ", artist_df$artist_name[id])
    ) %>%
    layout(
      annotations = list(
        x = labelled$layout$x,
        y = labelled$layout$y,
        text = labelled$artist_name,
        showarrow = FALSE
    ),
      showlegend = FALSE,
      xaxis = list(visible = FALSE),
      yaxis = list(visible = FALSE, scaleanchor = "x", scaleratio = 1)
    ) %>%
    config(
      responsive = FALSE,
      displayModeBar = FALSE,
      scrollZoom = FALSE,
      doubleClick = FALSE
    )
}

make_artists_months <- function(artist_df, person, val_type) {
  rgb_val <- col2rgb(person_colors[person])
  fill_rgba <- sprintf("rgba(%d,%d,%d,0.55)", rgb_val[1], rgb_val[2], rgb_val[3])
  
  if(val_type == "min") {
    artist_df <- artist_df %>%
      mutate(val = sum_min)
    y_axis_name <- "Monthly minutes"
  } else if("tracks") {
    artist_df <- artist_df %>%
      mutate(val = count_tracks)
    y_axis_name <- "Played tracks"
  }
  

  
  plot_ly(
    data = artist_df, x = ~month_val, y = ~val,
    type = "bar",
    marker = list(color = unname(person_colors[person])),
    hovertemplate = "%{x}: %{y:.0f} %{val_type}<extra></extra>"
    ) %>%
    layout(
      xaxis = list(title = "Miesiące", fixedrange = TRUE),
      yaxis = list(title = y_axis_name, fixedrange = TRUE)
    ) %>%
    layout(
      showlegend = FALSE
    ) %>%
    config(
      responsive = FALSE,
      displayModeBar = FALSE,
      scrollZoom = FALSE,
      doubleClick = FALSE
    )
}

ui <- dashboardPage(
  dashboardHeader(title = "NULL"),
  dashboardSidebar(sidebarMenu(menuItem("Our artists", tabName = "artysci", icon = icon("person")))),
  dashboardBody(
    tabItems(
      tabItem(
        tabName = "artysci",
        fluidRow(
          box(
            width = 12, status = "success", solidHeader = TRUE,
            title = "Wybierz rok i osobę",
            fluidRow(
              column(
                width = 4,
                selectInput("art_year", "Rok:", choices = c("All", available_years), selected = default_year)
              ),
              column(
                width = 8,
                radioButtons("art_person", "Osoba:", choices = all_people, selected = all_people[1], inline = TRUE)
              )
            )
          )
        ),
        fluidRow(
          box(
            width = 8, status = "primary", solidHeader = TRUE,
            title = uiOutput("bubble_title"),
            plotlyOutput("bubble_plot", height = "260px")
          ),
          box(
            width = 4, status = "primary", solidHeader = TRUE,
            title = uiOutput("artist_info_title"),
            textOutput("artist_info")
          )
        ),
        fluidRow(
          box(
            width = 12, status = "primary", solidHeader = TRUE,
            title = uiOutput("artist_by_month_title"),
            plotlyOutput("artist_by_month_plot", height = "260px")
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  output$bubble_title <- renderUI({
    req(input$art_person, input$art_year)
    paste0("Bańki artystów - ", input$art_person, " (", input$art_year, ")")
  })
  
  output$bubble_plot <- renderPlotly({
    req(input$art_person, input$art_year)
    
    yr <- input$art_year
    
    artist_months <- build_artists_months(spotify_all, input$art_person, yr)
    validate(need(nrow(artist_months) > 0, "Brak danych dla tego wyboru"))
    
    make_artists_bubble(artist_months, input$art_person, yr) %>%
      event_register("plotly_click")
  })
  
  observeEvent(event_data("plotly_click", source = "bubbles"), {
    clicked <- event_data("plotly_click", source = "bubbles")$curveNumber[1]
    selected_artist(sort(top_artists()$artist_name)[clicked + 1])
    
    plotlyProxy("bubble_plot", session) %>%
      plotlyProxyInvoke("restyle", list(line.width = 1, line.color = "white")) %>%
      plotlyProxyInvoke("restyle", list(line.width = 4, line.color = "black"),
                        list(clicked))
  })
  
  output$artist_info_title <- renderUI({
    # req(input$art_person, input$art_year)
    "Wybrany artysta - statystyki"
  })
  
  selected_artist <- reactiveVal(NULL)
  
  top_artists <- reactive({
    req(input$art_person, input$art_year)
    build_artists_months(spotify_all, input$art_person, input$art_year) %>%
      group_by(artist_name) %>%
      summarise(sum_min = sum(sum_min),
                count_tracks = sum(count_tracks)) %>%
      slice_max(order_by = sum_min, n = 10)
  })
  
  observeEvent(list(input$art_person, input$art_year), {
    selected_artist(NULL)
  })
  
  output$artist_info <- renderText({
    if (is.null(selected_artist())) return("Kliknij bańkę, aby zobaczyć szczegóły")
    
    row <- filter(top_artists(), artist_name == selected_artist())
    req(nrow(row) == 1)
    
    paste0(
      "Artysta: ", row$artist_name, "\n",
      "Minuty słuchania: ", round(row$sum_min), "\n",
      "Odsłuchanych utworów: ", row$count_tracks)
  })
  
  # add ability to choose in artist by months if its by minutes or by tracks played 
  
  output$artist_by_month_title <- renderUI({
    "Liczba odsłuchań"
    # req(input$art_person, input$art_year)
    # paste0("Kalendarz  — ", input$art_person, " (", input$art_year, ")")
  })
  
  output$artist_by_month_plot <- renderPlotly({
    req(input$art_person, input$art_year)
    
    yr <- input$art_year
    
    artist_months <- build_artists_months(spotify_all, input$art_person, yr) %>%
      complete(month_val, artist_name,
               fill = list(sum_min = 0, count_tracks = 0)) %>%
      filter(artist_name == selected_artist())
    # braki danych dla miesięcy problem
    validate(need(nrow(artist_months) > 0, "Brak danych dla tego wyboru"))
    
    make_artists_months(artist_months, input$art_person, "min")
  })
}

shinyApp(ui, server)
  
