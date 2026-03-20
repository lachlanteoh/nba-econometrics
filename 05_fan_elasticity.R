# =============================================================================
# 05_fan_elasticity.R
# NBA Tanking & Attendance Analysis
# -----------------------------------------------------------------------------
# Interactive Shiny app estimating fan elasticity per franchise:
#   ε = dAttendance/dWin% × (mean Win% / mean Attendance)
#
# A high elasticity means fans are very responsive to winning — tanking
# therefore carries a larger attendance cost for elastic franchises.
# A low elasticity means fans show up regardless of record (e.g. Lakers,
# Knicks) — tanking is less costly for these franchises.
#
# This connects directly to the tanking viability question: the attendance
# penalty of tanking (estimated in 03_analysis.R) will be larger for
# high-elasticity franchises and smaller for low-elasticity ones.
#
# Usage: source("05_fan_elasticity.R") or click Run App in RStudio
# Requires: shiny, plotly, DT (installed via 00_setup.R)
# =============================================================================

source("00_setup.R")

# Install Shiny-specific packages if not already present
shiny_pkgs <- c("shiny", "plotly", "DT")
to_install <- shiny_pkgs[!shiny_pkgs %in% rownames(installed.packages())]
if (length(to_install) > 0) install.packages(to_install)

library(shiny)
library(plotly)
library(DT)

# ── Data loading ──────────────────────────────────────────────────────────────
# Query directly from SQLite rather than relying on the cleaned panel CSV,
# so this app can be run independently.
# We union home and away records so each game contributes attendance once
# (via the home team) but win/loss is counted for both teams.

conn <- dbConnect(RSQLite::SQLite(), DB_PATH)

league_data <- dbGetQuery(conn, "
  SELECT
    Team,
    Year,
    AVG(Attendance) AS Avg_Attendance,
    SUM(Wins) * 1.0 / COUNT(*) AS Win_Pct
  FROM (
    -- Home games
    SELECT
      t.full_name                              AS Team,
      CAST(SUBSTR(g.game_date, 1, 4) AS INTEGER) AS Year,
      gi.attendance                            AS Attendance,
      CASE WHEN g.wl_home = 'W' THEN 1 ELSE 0 END AS Wins
    FROM game g
    JOIN game_info gi ON g.game_id = gi.game_id
    JOIN team t       ON g.team_id_home = t.id

    UNION ALL

    -- Away games (attendance still from home venue, wins counted for away team)
    SELECT
      t.full_name                              AS Team,
      CAST(SUBSTR(g.game_date, 1, 4) AS INTEGER) AS Year,
      gi.attendance                            AS Attendance,
      CASE WHEN g.wl_away = 'W' THEN 1 ELSE 0 END AS Wins
    FROM game g
    JOIN game_info gi ON g.game_id = gi.game_id
    JOIN team t       ON g.team_id_away = t.id
  ) all_games
  WHERE
    Attendance > 0
    AND Year >= 1990
    AND Year != 2021     -- COVID bubble: no fans, attendance = 0
  GROUP BY Team, Year
  HAVING COUNT(*) > 60  -- exclude lockout-shortened seasons
")

dbDisconnect(conn)

message("Loaded ", nrow(league_data), " team-season rows for elasticity app")

# ── Official NBA team colours ─────────────────────────────────────────────────

nba_colors <- c(
  "Atlanta Hawks"          = "#E03A3E",
  "Boston Celtics"         = "#007A33",
  "Brooklyn Nets"          = "#000000",
  "Charlotte Hornets"      = "#00788C",
  "Chicago Bulls"          = "#CE1141",
  "Cleveland Cavaliers"    = "#860038",
  "Dallas Mavericks"       = "#00538C",
  "Denver Nuggets"         = "#FEC524",
  "Detroit Pistons"        = "#1D42BA",
  "Golden State Warriors"  = "#FFC72C",
  "Houston Rockets"        = "#CE1141",
  "Indiana Pacers"         = "#FDBB30",
  "Los Angeles Clippers"   = "#C8102E",
  "Los Angeles Lakers"     = "#552583",
  "Memphis Grizzlies"      = "#5D76A9",
  "Miami Heat"             = "#98002E",
  "Milwaukee Bucks"        = "#00471B",
  "Minnesota Timberwolves" = "#78BE20",
  "New Orleans Pelicans"   = "#85714D",
  "New York Knicks"        = "#F58426",
  "Oklahoma City Thunder"  = "#007AC1",
  "Orlando Magic"          = "#0077C0",
  "Philadelphia 76ers"     = "#006BB6",
  "Phoenix Suns"           = "#1D1160",
  "Portland Trail Blazers" = "#E03A3E",
  "Sacramento Kings"       = "#5A2D81",
  "San Antonio Spurs"      = "#C4CED4",
  "Toronto Raptors"        = "#CE1141",
  "Utah Jazz"              = "#275E37",
  "Washington Wizards"     = "#E31837"
)

# ══════════════════════════════════════════════════════════════════════════════
# UI
# ══════════════════════════════════════════════════════════════════════════════

ui <- fluidPage(

  titlePanel("NBA Fan Elasticity — Interactive Market Analysis"),

  tags$p(
    style = "color: #6B7280; font-size: 13px; margin-top: -8px; margin-bottom: 16px;",
    "Elasticity (ε) measures how sensitive attendance is to winning.",
    "Higher ε = fans more responsive to wins.",
    "Low ε franchises (e.g. Lakers, Knicks) absorb tanking costs better."
  ),

  sidebarLayout(
    sidebarPanel(
      width = 3,

      # ── Team selection ──
      actionButton("select_all", "Show All Teams",
                   class = "btn-primary",
                   style = "width:100%; margin-bottom:5px;"),
      actionButton("clear_all", "Clear Selection",
                   class = "btn-danger",
                   style = "width:100%; margin-bottom:16px;"),

      selectInput("team", "Active Teams:",
                  choices  = sort(unique(league_data$Team)),
                  selected = c("Philadelphia 76ers",
                               "New York Knicks",
                               "Los Angeles Lakers"),
                  multiple = TRUE),

      # ── Year range ──
      sliderInput("year", "Year Range:",
                  min   = min(league_data$Year),
                  max   = max(league_data$Year),
                  value = c(2000, max(league_data$Year)),
                  sep   = ""),

      hr(),

      helpText("Click a point on the chart to isolate that team."),
      helpText("Elasticity is computed as: slope × (mean win% ÷ mean attendance).")
    ),

    mainPanel(
      width = 9,
      plotlyOutput("elasticityPlot", height = "500px"),
      hr(),
      DTOutput("elasticityTable")
    )
  )
)

# ══════════════════════════════════════════════════════════════════════════════
# SERVER
# ══════════════════════════════════════════════════════════════════════════════

server <- function(input, output, session) {

  # ── Button logic ─────────────────────────────────────────────────────────────

  observeEvent(input$select_all, {
    updateSelectInput(session, "team", selected = unique(league_data$Team))
  })

  observeEvent(input$clear_all, {
    updateSelectInput(session, "team", selected = character(0))
  })

  # ── Click-to-isolate: clicking a point filters to that team ──────────────────

  observe({
    click_data <- event_data("plotly_click", source = "elasticity")
    if (!is.null(click_data)) {
      updateSelectInput(session, "team", selected = click_data$customdata)
    }
  })

  # ── Reactive data ─────────────────────────────────────────────────────────────

  filtered_data <- reactive({
    league_data %>%
      filter(
        Team %in% input$team,
        Year >= input$year[1],
        Year <= input$year[2]
      )
  })

  # Per-team elasticity: slope from OLS(attendance ~ win_pct), then
  # convert to elasticity at the means so it's comparable across franchises
  stats_data <- reactive({
    req(nrow(filtered_data()) > 2)
    filtered_data() %>%
      group_by(Team) %>%
      do({
        mod        <- lm(Avg_Attendance ~ Win_Pct, data = .)
        slope      <- coef(mod)[["Win_Pct"]]
        mean_win   <- mean(.$Win_Pct,       na.rm = TRUE)
        mean_att   <- mean(.$Avg_Attendance, na.rm = TRUE)
        elasticity <- slope * (mean_win / mean_att)
        data.frame(
          Slope       = round(slope,       0),
          Elasticity  = round(elasticity,  3),
          Avg_Att     = round(mean_att,    0)
        )
      }) %>%
      ungroup()
  })

  # OLS fit lines per team for the scatter overlay
  model_data <- reactive({
    req(nrow(filtered_data()) > 2)
    filtered_data() %>%
      group_by(Team) %>%
      do({
        mod     <- lm(Avg_Attendance ~ Win_Pct, data = .)
        x_range <- seq(min(.$Win_Pct), max(.$Win_Pct), length.out = 100)
        data.frame(
          Win_Pct        = x_range,
          Avg_Attendance = predict(mod, newdata = data.frame(Win_Pct = x_range))
        )
      }) %>%
      ungroup()
  })

  # ── Plot ──────────────────────────────────────────────────────────────────────

  output$elasticityPlot <- renderPlotly({
    p <- ggplot(filtered_data(),
                aes(x = Win_Pct, y = Avg_Attendance, colour = Team)) +
      geom_point(
        aes(customdata = Team,
            text = paste0(
              "Team: ",  Team,
              "<br>Year: ", Year,
              "<br>Win%: ", scales::percent(Win_Pct, accuracy = 0.1),
              "<br>Avg att: ", scales::comma(round(Avg_Attendance))
            )),
        alpha = 0.5, size = 2
      ) +
      geom_line(
        data      = model_data(),
        aes(x = Win_Pct, y = Avg_Attendance, colour = Team),
        linewidth = 1
      ) +
      scale_colour_manual(values = nba_colors) +
      scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
      scale_y_continuous(labels = scales::comma_format()) +
      theme_minimal() +
      labs(
        x      = "Win percentage",
        y      = "Average attendance",
        colour = NULL
      )

    ggplotly(p, tooltip = "text", source = "elasticity") %>%
      layout(clickmode = "event+select")
  })

  # ── Table ─────────────────────────────────────────────────────────────────────

  output$elasticityTable <- renderDT({
    datatable(
      stats_data(),
      colnames = c("Team", "Slope (fans per 1% win)", "Elasticity (ε)", "Avg attendance"),
      options  = list(
        dom   = "t",
        order = list(list(2, "desc"))   # sort by elasticity descending
      )
    )
  })
}

# ── Launch ────────────────────────────────────────────────────────────────────

shinyApp(ui, server)
