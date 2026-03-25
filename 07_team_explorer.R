# =============================================================================
# 07_team_explorer.R
# NBA Tanking & Revenue Analysis
# -----------------------------------------------------------------------------
# Interactive Shiny app for per-franchise deep dives.
# Select any NBA team to see:
#   - Multi-metric revenue dashboard (revenue, value, ticket, FCI, attendance)
#   - Win % trajectory with tank periods highlighted
#   - Event study: how did this team's metrics move around their tank?
#   - Team summary card: NPV estimate, tank duration, draft picks received
#
# Usage: source("07_team_explorer.R") or click Run App in RStudio
# =============================================================================

source("00_setup.R")

library(shiny)
library(plotly)
library(DT)

# ── Load data ─────────────────────────────────────────────────────────────────
panel <- read_csv(file.path(OUTPUT_DIR, "nba_panel_clean.csv"),
                  show_col_types = FALSE)

TANKING_TEAMS  <- panel %>%
  filter(ever_tanked == 1) %>%
  distinct(team_name) %>%
  pull(team_name) %>%
  sort()

ALL_TEAMS <- sort(unique(panel$team_name))

NBA_COLORS <- c(
  "Atlanta Hawks"          = "#E03A3E", "Boston Celtics"         = "#007A33",
  "Brooklyn Nets"          = "#000000", "Charlotte Hornets"      = "#00788C",
  "Chicago Bulls"          = "#CE1141", "Cleveland Cavaliers"    = "#860038",
  "Dallas Mavericks"       = "#00538C", "Denver Nuggets"         = "#FEC524",
  "Detroit Pistons"        = "#1D42BA", "Golden State Warriors"  = "#FFC72C",
  "Houston Rockets"        = "#CE1141", "Indiana Pacers"         = "#FDBB30",
  "Los Angeles Clippers"   = "#C8102E", "Los Angeles Lakers"     = "#552583",
  "Memphis Grizzlies"      = "#5D76A9", "Miami Heat"             = "#98002E",
  "Milwaukee Bucks"        = "#00471B", "Minnesota Timberwolves" = "#78BE20",
  "New Orleans Pelicans"   = "#85714D", "New York Knicks"        = "#F58426",
  "Oklahoma City Thunder"  = "#007AC1", "Orlando Magic"          = "#0077C0",
  "Philadelphia 76ers"     = "#006BB6", "Phoenix Suns"           = "#1D1160",
  "Portland Trail Blazers" = "#E03A3E", "Sacramento Kings"       = "#5A2D81",
  "San Antonio Spurs"      = "#C4CED4", "Toronto Raptors"        = "#CE1141",
  "Utah Jazz"              = "#275E37", "Washington Wizards"     = "#E31837"
)

# ── Helper: compute per-team NPV ──────────────────────────────────────────────
team_npv <- function(team, discount = 0.08) {
  d <- panel %>% filter(team_name == team, !is.na(revenue_m), !is.na(value_m))
  if (nrow(d) == 0 || !any(d$ever_tanked == 1)) return(NA_real_)

  rev_pre  <- mean(d$revenue_m[d$event_time %in% c(-3:-1)], na.rm = TRUE)
  rev_tank <- mean(d$revenue_m[d$event_time %in% c(0, 1)],  na.rm = TRUE)
  val_pre  <- mean(d$value_m[d$event_time %in% c(-3:-1)],   na.rm = TRUE)
  val_post <- mean(d$value_m[d$event_time %in% c(3:5)],     na.rm = TRUE)

  if (is.na(rev_pre) || is.na(rev_tank) ||
      is.na(val_pre) || is.na(val_post)) return(NA_real_)

  annual_loss <- rev_tank - rev_pre
  pv_loss     <- sum(annual_loss / (1 + discount)^(0:1))
  val_gain    <- val_post - val_pre
  pv_gain     <- val_gain / (1 + discount)^5

  pv_gain + pv_loss
}

# Pre-compute NPVs for all tanking teams
npv_lookup <- purrr::map_dbl(setNames(TANKING_TEAMS, TANKING_TEAMS), team_npv)

# ══════════════════════════════════════════════════════════════════════════════
# UI
# ══════════════════════════════════════════════════════════════════════════════

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { background-color: #F4F1EB; font-family: 'Arial', sans-serif; }
    .well { background-color: #FFFDF8; border: 1px solid #D1C9B8; }
    h3 { font-weight: bold; color: #0D1117; }
    .metric-card {
      background: #FFFDF8; border: 1px solid #D1C9B8;
      border-top: 3px solid #C8102E;
      padding: 12px 16px; margin-bottom: 10px;
    }
    .metric-val { font-size: 28px; font-weight: bold; color: #0D1117; }
    .metric-lbl { font-size: 11px; color: #6B7280; text-transform: uppercase;
                  letter-spacing: 0.5px; }
    .npv-positive { color: #2D6A4F; }
    .npv-negative { color: #C8102E; }
  "))),

  titlePanel("NBA Tanking — Team Deep Dive Explorer"),

  sidebarLayout(
    sidebarPanel(
      width = 3,

      selectInput("team", "Select team:",
                  choices = ALL_TEAMS,
                  selected = "Philadelphia 76ers"),

      hr(),

      checkboxGroupInput("metrics", "Show metrics:",
        choices = c(
          "Revenue ($M)"        = "revenue_m",
          "Franchise value ($M)"= "value_m",
          "Avg ticket price"    = "avg_ticket_price",
          "Fan cost index"      = "fan_cost_index",
          "Avg attendance"      = "avg_attendance"
        ),
        selected = c("revenue_m", "value_m", "avg_attendance")
      ),

      hr(),

      sliderInput("seasons", "Season range:",
                  min   = 2001, max = 2023,
                  value = c(2001, 2023), sep = ""),

      hr(),

      helpText("Tank seasons are highlighted in red on all charts."),
      helpText("Click any point for season details.")
    ),

    mainPanel(
      width = 9,

      # Summary cards row
      fluidRow(
        column(3, uiOutput("card_tank_status")),
        column(3, uiOutput("card_tank_duration")),
        column(3, uiOutput("card_best_pick")),
        column(3, uiOutput("card_npv"))
      ),

      hr(),

      tabsetPanel(
        # ── Tab 1: Revenue dashboard ──
        tabPanel("Revenue & Value",
          br(),
          plotlyOutput("revPlot", height = "380px"),
          br(),
          plotlyOutput("winPlot", height = "220px")
        ),

        # ── Tab 2: Event study ──
        tabPanel("Around the tank",
          br(),
          conditionalPanel(
            condition = "output.is_tanker",
            plotlyOutput("eventPlot", height = "400px"),
            br(),
            DTOutput("eventTable")
          ),
          conditionalPanel(
            condition = "!output.is_tanker",
            br(),
            tags$p(style="color:#6B7280; font-size:14px; padding:20px;",
                   "This team was not classified as a tanking franchise
                    in our dataset (no sustained below-0.35 win% period).")
          )
        ),

        # ── Tab 3: Season-by-season table ──
        tabPanel("Season data",
          br(),
          DTOutput("seasonTable")
        )
      )
    )
  )
)

# ══════════════════════════════════════════════════════════════════════════════
# SERVER
# ══════════════════════════════════════════════════════════════════════════════

server <- function(input, output, session) {

  # ── Reactive data ──────────────────────────────────────────────────────────
  team_data <- reactive({
    panel %>%
      filter(team_name == input$team,
             between(season, input$seasons[1], input$seasons[2]))
  })

  is_tanker <- reactive({
    any(team_data()$ever_tanked == 1)
  })

  output$is_tanker <- reactive({ is_tanker() })
  outputOptions(output, "is_tanker", suspendWhenHidden = FALSE)

  team_color <- reactive({
    unname(NBA_COLORS[input$team] %||% "#1D428A")
  })

  # ── Summary cards ──────────────────────────────────────────────────────────
  output$card_tank_status <- renderUI({
    status <- if (is_tanker()) "Tanking franchise" else "Non-tanking franchise"
    col    <- if (is_tanker()) "#C8102E" else "#2D6A4F"
    div(class="metric-card",
        style=paste0("border-top-color:", col, ";"),
        div(class="metric-val", style=paste0("color:", col, "; font-size:16px;"), status),
        div(class="metric-lbl", "Tank classification"))
  })

  output$card_tank_duration <- renderUI({
    dur <- if (is_tanker()) sum(team_data()$tank, na.rm=TRUE) else 0
    div(class="metric-card",
        div(class="metric-val", paste0(dur, " seasons")),
        div(class="metric-lbl", "Total tank seasons"))
  })

  output$card_best_pick <- renderUI({
    best <- team_data() %>%
      filter(tank == 1) %>%
      pull(best_pick) %>%
      min(na.rm = TRUE)
    label <- if (is.infinite(best) || !is_tanker()) "N/A" else paste0("#", best, " pick")
    div(class="metric-card",
        div(class="metric-val", label),
        div(class="metric-lbl", "Best draft pick during tank"))
  })

  output$card_npv <- renderUI({
    npv <- if (is_tanker()) npv_lookup[input$team] else NA_real_
    if (is.na(npv)) {
      label <- "N/A"
      cls   <- ""
    } else {
      label <- sprintf("$%+.0fM", npv)
      cls   <- if (npv >= 0) "npv-positive" else "npv-negative"
    }
    div(class="metric-card",
        div(class=paste("metric-val", cls), label),
        div(class="metric-lbl", "Est. NPV of tanking"))
  })

  # ── Revenue & value plot ───────────────────────────────────────────────────
  output$revPlot <- renderPlotly({
    d <- team_data()
    p <- plot_ly(d, x = ~season, source = "rev")

    metric_cfg <- list(
      revenue_m        = list(name = "Revenue ($M)",         color = "#C8102E"),
      value_m          = list(name = "Franchise value ($M)", color = "#1D428A"),
      avg_ticket_price = list(name = "Avg ticket ($)",       color = "#F7B731"),
      fan_cost_index   = list(name = "Fan cost index ($)",   color = "#6B4C9A"),
      avg_attendance   = list(name = "Avg attendance",       color = "#2D6A4F")
    )

    for (metric in input$metrics) {
      cfg <- metric_cfg[[metric]]
      if (!metric %in% names(d)) next
      p <- p %>%
        add_trace(y = d[[metric]], name = cfg$name,
                  type = "scatter", mode = "lines+markers",
                  line = list(color = cfg$color, width = 2),
                  marker = list(color = cfg$color, size = 5))
    }

    # Shade tank seasons
    tank_seasons <- d %>% filter(tank == 1) %>% pull(season)
    shapes <- lapply(tank_seasons, function(s) {
      list(type="rect", fillcolor="rgba(200,16,46,0.08)",
           line=list(width=0),
           x0=s-0.5, x1=s+0.5, xref="x", y0=0, y1=1, yref="paper")
    })

    p %>%
      layout(
        shapes  = shapes,
        xaxis   = list(title = "Season"),
        yaxis   = list(title = "Value"),
        legend  = list(orientation = "h", y = -0.15),
        hovermode = "x unified",
        paper_bgcolor = "#F4F1EB",
        plot_bgcolor  = "#F4F1EB"
      )
  })

  # ── Win % plot ─────────────────────────────────────────────────────────────
  output$winPlot <- renderPlotly({
    d <- team_data()
    tank_seasons <- d %>% filter(tank == 1) %>% pull(season)

    shapes <- lapply(tank_seasons, function(s) {
      list(type="rect", fillcolor="rgba(200,16,46,0.12)",
           line=list(width=0),
           x0=s-0.5, x1=s+0.5, xref="x", y0=0, y1=1, yref="paper")
    })

    plot_ly(d, x=~season, y=~win_pct, type="scatter", mode="lines+markers",
            line=list(color=team_color(), width=2),
            marker=list(color=team_color(), size=5),
            name="Win %") %>%
      add_segments(x=min(d$season), xend=max(d$season),
                   y=0.35, yend=0.35,
                   line=list(color="#C8102E", dash="dash", width=1),
                   name="Tank threshold") %>%
      layout(
        shapes=shapes,
        xaxis=list(title="Season"),
        yaxis=list(title="Win %", tickformat=".0%"),
        legend=list(orientation="h", y=-0.3),
        paper_bgcolor="#F4F1EB",
        plot_bgcolor="#F4F1EB"
      )
  })

  # ── Event study plot ───────────────────────────────────────────────────────
  output$eventPlot <- renderPlotly({
    req(is_tanker())
    d <- team_data() %>%
      filter(!is.na(event_time), between(event_time, -5, 8))

    p <- plot_ly(source = "event")
    for (metric in c("revenue_m","value_m","avg_attendance")) {
      labels <- c(revenue_m="Revenue ($M)", value_m="Franchise value ($M)",
                  avg_attendance="Avg attendance")
      colors <- c(revenue_m="#C8102E", value_m="#1D428A", avg_attendance="#2D6A4F")

      metric_d <- d %>% filter(!is.na(.data[[metric]])) %>%
        group_by(event_time) %>%
        summarise(val=mean(.data[[metric]], na.rm=TRUE), .groups="drop")

      if (nrow(metric_d) == 0) next
      baseline <- metric_d$val[metric_d$event_time == -1]
      if (length(baseline) == 0 || is.na(baseline)) next

      metric_d <- metric_d %>%
        mutate(indexed = (val / baseline) * 100)

      p <- p %>%
        add_trace(data=metric_d, x=~event_time, y=~indexed,
                  name=labels[metric], type="scatter", mode="lines+markers",
                  line=list(color=colors[metric], width=2),
                  marker=list(color=colors[metric], size=6))
    }

    p %>%
      layout(
        shapes = list(
          list(type="line", x0=-0.5, x1=-0.5, y0=0, y1=1, yref="paper",
               line=list(color="#F7B731", dash="dash", width=1.5)),
          list(type="line", x0=min(d$event_time, na.rm=TRUE),
               x1=max(d$event_time, na.rm=TRUE), y0=100, y1=100, yref="y",
               line=list(color="#9CA3AF", dash="dash", width=1))
        ),
        xaxis = list(title="Seasons relative to tank onset"),
        yaxis = list(title="Index (t=−1 = 100)"),
        legend= list(orientation="h", y=-0.15),
        hovermode="x unified",
        paper_bgcolor="#F4F1EB",
        plot_bgcolor="#F4F1EB"
      )
  })

  # ── Event table ────────────────────────────────────────────────────────────
  output$eventTable <- renderDT({
    req(is_tanker())
    team_data() %>%
      filter(!is.na(event_time), between(event_time, -4, 6)) %>%
      select(Season=season, `Event time`=event_time,
             `Win %`=win_pct, Tank=tank,
             `Revenue ($M)`=revenue_m, `Value ($M)`=value_m,
             `Ticket ($)`=avg_ticket_price,
             `Top-5 picks`=top5_picks) %>%
      mutate(`Win %` = round(`Win %`, 3)) %>%
      datatable(options=list(pageLength=12, dom="t"),
                rownames=FALSE) %>%
      formatStyle("Tank",
                  backgroundColor = styleEqual(1, "rgba(200,16,46,0.1)"))
  })

  # ── Season table ───────────────────────────────────────────────────────────
  output$seasonTable <- renderDT({
    team_data() %>%
      select(Season=season, W=w, L=l, `Win %`=win_pct,
             Playoff=playoff, Tank=tank,
             `Revenue ($M)`=revenue_m, `Value ($M)`=value_m,
             `Ticket ($)`=avg_ticket_price, FCI=fan_cost_index,
             `Avg att`=avg_attendance,
             `Top-5 picks`=top5_picks) %>%
      mutate(across(where(is.numeric), ~round(.x, 1))) %>%
      datatable(options=list(pageLength=25, dom="t"),
                rownames=FALSE) %>%
      formatStyle("Tank",
                  backgroundColor = styleEqual(1, "rgba(200,16,46,0.1)"))
  })
}

# ── Launch ────────────────────────────────────────────────────────────────────
shinyApp(ui, server)
