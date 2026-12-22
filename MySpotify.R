library(shiny)
library(shinydashboard)
library(dplyr)
library(tidyr)
library(lubridate)
library(plotly)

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
build_clock_24 <- function(df, person, d_start, d_end) {
  n_days <- as.integer(difftime(d_end, d_start, units = "days")) + 1L
  hourly <- df %>%
    filter(person_id == person, hour_local %in% 0:23) %>%
    group_by(hour_local) %>%
    summarise(sum_min = sum(min_played, na.rm = TRUE), .groups = "drop")
  
  tibble(hour_local = 0:23) %>%
    left_join(hourly, by = "hour_local") %>%
    mutate(sum_min = coalesce(sum_min, 0), avg_min_per_day = sum_min / n_days)
}

make_clock_0_24 <- function(clock_df, person, max_r) {
  rgb_val <- col2rgb(person_colors[person])
  fill_rgba <- sprintf("rgba(%d,%d,%d,0.55)", rgb_val[1], rgb_val[2], rgb_val[3])
  tick_labels <- ifelse(0:23 == 0, "0/24", as.character(0:23))
  
  p <- plot_ly()
  for (i in seq_len(nrow(clock_df))) {
    h <- clock_df$hour_local[i]
    r_val <- clock_df$avg_min_per_day[i]
    a0 <- h * 15
    a1 <- (h + 1) * 15
    
    p <- p %>%
      add_trace(
        type = "scatterpolar", mode = "lines",
        r = c(0, rep(r_val, 8), 0, 0), theta = c(a0, seq(a0, a1, length.out = 8), a1, a0),
        fill = "toself", fillcolor = fill_rgba, line = list(color = "#ffffff", width = 1),
        hoverinfo = "skip", showlegend = FALSE
      ) %>%
      add_trace(
        type = "scatterpolar", mode = "markers",
        r = max(r_val * 0.65, max_r * 0.08), theta = (a0 + a1) / 2,
        marker = list(size = 18, color = "rgba(0,0,0,0)"),
        customdata = list(paste0(round(r_val, 1), " min")),
        hovertemplate = "%{customdata}<extra></extra>", showlegend = FALSE
      )
  }
  
  p %>%
    layout(
      hovermode = "closest",
      polar = list(
        radialaxis = list(range = c(0, max_r * 1.15), angle = 90, ticksuffix = "m"),
        angularaxis = list(
          direction = "clockwise", rotation = 90,
          tickmode = "array", tickvals = seq(0, 345, by = 15), ticktext = tick_labels
        )
      ),
      margin = list(l = 35, r = 35, t = 35, b = 35)
    )
}

make_calendar_year <- function(df_person, person, yr) {
  d_start <- as.Date(sprintf("%d-01-01", yr))
  d_end   <- as.Date(sprintf("%d-12-31", yr))
  all_dates <- seq(d_start, d_end, by = "day")
  
  daily <- df_person %>%
    filter(lubridate::year(date_local) == yr) %>%
    group_by(date_local) %>%
    summarise(total_min = sum(min_played, na.rm = TRUE), .groups = "drop")
  
  cal <- tibble(date_local = all_dates) %>%
    left_join(daily, by = "date_local") %>%
    mutate(
      total_min = coalesce(total_min, 0),
      wd = lubridate::wday(date_local, week_start = 1),
      m = lubridate::month(date_local),
      week_anchor = lubridate::floor_date(date_local, unit = "week", week_start = 1)
    )
  
  weeks <- sort(unique(cal$week_anchor))
  cal$week_idx <- match(cal$week_anchor, weeks)
  
  z_mat <- matrix(NA_real_, nrow = 7L, ncol = length(weeks))
  text_mat <- matrix("", nrow = 7L, ncol = length(weeks))
  
  for (i in seq_len(nrow(cal))) {
    z_mat[cal$wd[i], cal$week_idx[i]] <- cal$total_min[i]
    text_mat[cal$wd[i], cal$week_idx[i]] <- paste0(
      "Osoba: ", person,
      "<br>Data: ", format(cal$date_local[i], "%d.%m.%Y"),
      "<br>Czas: ", round(cal$total_min[i], 1), " min"
    )
  }
  
  # Osobne odcinki (pion/poziom) na styku miesięcy — bez przekątnych
  seg_x0 <- numeric(0); seg_y0 <- numeric(0)
  seg_x1 <- numeric(0); seg_y1 <- numeric(0)
  
  add_seg <- function(x0, y0, x1, y1) {
    seg_x0 <<- c(seg_x0, x0)
    seg_y0 <<- c(seg_y0, y0)
    seg_x1 <<- c(seg_x1, x1)
    seg_y1 <<- c(seg_y1, y1)
  }
  
  m_lookup <- matrix(NA_integer_, nrow = 7L, ncol = length(weeks))
  for (i in seq_len(nrow(cal))) {
    m_lookup[cal$wd[i], cal$week_idx[i]] <- cal$m[i]
  }
  
  for (w in seq_along(weeks)) {
    for (d in 1:7) {
      m_curr <- m_lookup[d, w]
      if (is.na(m_curr)) next
      
      if (w > 1 && !is.na(m_lookup[d, w - 1]) && m_lookup[d, w - 1] != m_curr) {
        add_seg(w - 0.5, d - 0.5, w - 0.5, d + 0.5)
      }
      if (d > 1 && !is.na(m_lookup[d - 1, w]) && m_lookup[d - 1, w] != m_curr) {
        add_seg(w - 0.5, d - 0.5, w + 0.5, d - 0.5)
      }
    }
  }
  
  month_pl <- c("Sty", "Lut", "Mar", "Kwi", "Maj", "Cze", "Lip", "Sie", "Wrz", "Paź", "Lis", "Gru")
  m_pos <- cal %>%
    group_by(m) %>%
    summarise(x_mid = mean(week_idx), .groups = "drop")
  
  annotations <- lapply(seq_len(nrow(m_pos)), function(k) {
    list(
      x = m_pos$x_mid[k], y = 7.85, xref = "x", yref = "y",
      text = month_pl[m_pos$m[k]], showarrow = FALSE,
      font = list(size = 11, color = "#6b7280")
    )
  })
  
  col_hex <- person_colors[person]
  p <- plot_ly(
    x = seq_along(weeks), y = 1:7, z = z_mat,
    type = "heatmap",
    colorscale = list(list(0, "#f3f4f6"), list(0.01, "#e5e7eb"), list(1, col_hex)),
    xgap = 2, ygap = 2, text = text_mat, hovertemplate = "%{text}<extra></extra>",
    colorbar = list(title = "min")
  )
  
  if (length(seg_x0) > 0) {
    p <- p %>% add_segments(
      x = seg_x0, y = seg_y0, xend = seg_x1, yend = seg_y1,
      line = list(color = "#374151", width = 1.6),
      text = NULL, hoverinfo = "none", hovertemplate = NULL, showlegend = FALSE
    )
  }
  
  p %>%
    layout(
      hovermode = "closest",
      annotations = annotations,
      xaxis = list(showticklabels = FALSE, showgrid = FALSE, zeroline = FALSE, fixedrange = TRUE),
      yaxis = list(
        tickmode = "array", tickvals = 1:7,
        ticktext = c("Pn", "Wt", "Śr", "Czw", "Pt", "Sob", "Nd"),
        autorange = "reversed", range = c(8.6, -0.6),
        showgrid = FALSE, zeroline = FALSE, fixedrange = TRUE
      ),
      margin = list(l = 45, r = 20, t = 15, b = 15)
    )
}

### Mikołaj Narulski ----

# Naewnictwo do zmiany - dość mylące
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
    y_axis_name <- "Suma minut"
  } else if("tracks") {
    artist_df <- artist_df %>%
      mutate(val = count_tracks)
    y_axis_name <- "Liczba rozegranych utworów"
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

### Separator ----
# --- UI ---
ui <- dashboardPage(
  dashboardHeader(title = "MySpotify"),
  dashboardSidebar(sidebarMenu(menuItem("Nasz rytm", tabName = "rytm", icon = icon("clock")),
                               menuItem("Our artists", tabName = "artysci", icon = icon("person")))),
  dashboardBody(
    tabItems(
      tabItem(
        tabName = "rytm",
        fluidRow(
          box(
            width = 12, status = "success", solidHeader = TRUE,
            title = "Wybierz rok i osobę do kalendarza",
            fluidRow(
              column(
                width = 4,
                selectInput("cal_year", "Rok:", choices = available_years, selected = default_year)
              ),
              column(
                width = 8,
                radioButtons("cal_person", "Osoba (heatmapa):", choices = all_people, selected = all_people[1], inline = TRUE)
              )
            )
          )
        ),
        fluidRow(
          box(
            width = 12, status = "primary", solidHeader = TRUE,
            title = uiOutput("calendar_title"),
            plotlyOutput("calendar_heatmap_plot", height = "260px")
          )
        ),
        fluidRow(
          box(
            width = 12, status = "success", solidHeader = TRUE, title = "Porównanie dobowe",
            fluidRow(
              column(6, selectInput("person_a", "Osoba 1:", choices = all_people, selected = all_people[1])),
              column(6, selectInput("person_b", "Osoba 2:", choices = initial_b, selected = initial_b[1]))
            )
          )
        ),
        fluidRow(
          box(width = 6, status = "primary", solidHeader = TRUE, title = uiOutput("title_clock_a"), plotlyOutput("clock_a", height = "440px")),
          box(width = 6, status = "primary", solidHeader = TRUE, title = uiOutput("title_clock_b"), plotlyOutput("clock_b", height = "440px"))
        )
      ), # Mikołaj Narulski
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
            uiOutput("artist_info")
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

# --- SERVER ---
server <- function(input, output, session) {
  observeEvent(input$person_a, {
    available_b <- setdiff(all_people, input$person_a)
    selected_b <- if (input$person_b %in% available_b) input$person_b else available_b[1]
    updateSelectInput(session, "person_b", choices = available_b, selected = selected_b)
  }, ignoreInit = TRUE)
  
  year_bounds <- reactive({
    req(input$cal_year)
    yr <- as.integer(input$cal_year)
    c(as.Date(sprintf("%d-01-01", yr)), as.Date(sprintf("%d-12-31", yr)))
  })
  
  filtered_df <- reactive({
    b <- year_bounds()
    spotify_all %>% filter(date_local >= b[1], date_local <= b[2])
  })
  
  output$calendar_title <- renderUI({
    req(input$cal_person, input$cal_year)
    paste0("Kalendarz słuchania — ", input$cal_person, " (", input$cal_year, ")")
  })
  
  output$calendar_heatmap_plot <- renderPlotly({
    req(input$cal_person, input$cal_year)
    yr <- as.integer(input$cal_year)
    df_p <- spotify_all %>% filter(person_id == input$cal_person)
    make_calendar_year(df_p, input$cal_person, yr)
  })
  
  clock_max_r <- reactive({
    b <- year_bounds()
    df <- filtered_df()
    vals <- c(
      build_clock_24(df, input$person_a, b[1], b[2])$avg_min_per_day,
      build_clock_24(df, input$person_b, b[1], b[2])$avg_min_per_day
    )
    max(vals)
  })
  
  output$title_clock_a <- renderUI(paste("Zegar dla:", input$person_a))
  output$title_clock_b <- renderUI(paste("Zegar dla:", input$person_b))
  
  output$clock_a <- renderPlotly({
    b <- year_bounds()
    make_clock_0_24(build_clock_24(filtered_df(), input$person_a, b[1], b[2]), input$person_a, clock_max_r())
  })
  
  output$clock_b <- renderPlotly({
    req(input$person_b)
    b <- year_bounds()
    make_clock_0_24(build_clock_24(filtered_df(), input$person_b, b[1], b[2]), input$person_b, clock_max_r())
  })
  
  # Mikołaj Narulski
  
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
      summarise(sum_min = sum(sum_min, na.rm = TRUE),
                count_tracks = sum(count_tracks, na.rm = TRUE)) %>%
      slice_max(order_by = sum_min, n = 10)
  })
  
  observeEvent(list(input$art_person, input$art_year), {
    selected_artist(NULL)
  })
  
  output$artist_info <- renderUI({
    if (is.null(selected_artist())) return("Kliknij bańkę, aby zobaczyć szczegóły")
    
    row <- filter(top_artists(), artist_name == selected_artist())
    req(nrow(row) == 1)
    
    tagList(
      strong("Artysta: "), row$artist_name, br(),
      strong("Minuty słuchania: "), round(row$sum_min), br(),
      strong("Odsłuchanych utworów: "), row$count_tracks)
  })
  
  # add ability to choose in artist by months if its by minutes or by tracks played 
  
  output$artist_by_month_title <- renderUI({
    req(input$art_person, input$art_year)
    paste0("Minuty słuchania ", selected_artist(), " przez ",
           input$art_person, " w ", input$art_year)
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

shinyApp(ui = ui, server = server)
