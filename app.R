# Ebola and COVID-19 Disease Surveillance Analytics System - Shiny web application
#
# Run from the project folder:   shiny::runApp()
# The files in R/ are loaded automatically by Shiny.

library(shiny)
library(bslib)
library(plotly)
library(DT)

DATA_DIR <- Sys.getenv("SURV_DATA_DIR", "data")
CFG <- load_config("config")
ensure_data(CFG, DATA_DIR)

NAVY <- "#1f3a5f"
SEVERITY_COLORS <- c(critical = "#7b1fa2", high = "#d9534f", medium = "#e8a33d", low = "#8a94a6")
REGION_CHOICES <- c("All regions" = "ALL",
                    stats::setNames(unique(CFG$districts$region),
                                    paste(unique(CFG$districts$region), "-",
                                          unique(CFG$districts$region_name))))
DISEASE_CHOICES <- stats::setNames(CFG$diseases$code, CFG$diseases$label)

pct <- function(x, digits = 1) ifelse(is.na(x), "-", sprintf(paste0("%.", digits, "f%%"), 100 * x))
num <- function(x) ifelse(is.na(x), "-", format(round(x), big.mark = ",", trim = TRUE))

plot_layout <- function(p, ...) {
  layout(p, margin = list(l = 50, r = 20, t = 30, b = 40), legend = list(orientation = "h", y = -0.15),
         hovermode = "x unified", font = list(family = "system-ui, sans-serif"), ...) |>
    config(displaylogo = FALSE)
}

# ---------------------------------------------------------------------------------- UI

ui <- page_navbar(
  title = tags$span(tags$b("Disease Surveillance"), tags$small(" Central African Republic")),
  window_title = "Disease Surveillance Analytics",
  theme = bs_theme(version = 5, primary = NAVY),
  bg = NAVY,
  fillable = FALSE,
  sidebar = sidebar(
    width = 280,
    selectInput("disease", "Disease", DISEASE_CHOICES),
    selectInput("region", "Health region", REGION_CHOICES),
    selectInput("week", "Epidemiological week", choices = NULL),
    hr(),
    actionButton("new_week", "Receive next week's reports", class = "btn-primary w-100"),
    uiOutput("last_update"),
    div(class = "alert alert-warning small mt-3 mb-0",
        tags$b("Simulated data."), " All figures are made up for demonstration. ",
        "They are not real patient or surveillance data.")
  ),

  nav_panel("Overview",
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box("Confirmed cases (week)", textOutput("vb_cases"), uiOutput("vb_cases_sub"),
                theme = "primary"),
      value_box("Deaths (week)", textOutput("vb_deaths"), uiOutput("vb_deaths_sub"),
                theme = "secondary"),
      value_box(textOutput("vb_third_title"), textOutput("vb_third"), uiOutput("vb_third_sub"),
                theme = value_box_theme(bg = "#2e7d6f", fg = "white")),
      value_box("Alerts this week", textOutput("vb_alerts"), uiOutput("vb_alerts_sub"),
                theme = value_box_theme(bg = "#b23b3b", fg = "white"))
    ),
    layout_columns(
      col_widths = c(8, 4),
      card(full_screen = TRUE, card_header("Epidemic curve: confirmed cases by week and region"),
           plotlyOutput("epi_curve", height = "360px")),
      card(card_header("Reporting this week"), uiOutput("reporting_box"))
    ),
    card(card_header("Districts in the selected week"), DTOutput("district_table"))
  ),

  nav_panel("Map",
    layout_columns(
      col_widths = c(8, 4),
      card(full_screen = TRUE,
           card_header(class = "d-flex justify-content-between align-items-center",
                       "Spatial tracking",
                       radioButtons("map_metric", NULL, inline = TRUE,
                                    c("Weekly cases" = "cases",
                                      "Incidence per 100,000" = "incidence_100k",
                                      "Cumulative cases per 100,000" = "attack_rate_100k"))),
           plotlyOutput("map", height = "560px"),
           card_footer(class = "small text-muted",
                       "Circle size and colour show the selected indicator. ",
                       "A red halo marks districts with an alert this week.")),
      card(card_header("Districts with alerts this week"), DTOutput("map_alerts"))
    )
  ),

  nav_panel("Trends",
    layout_columns(
      col_widths = c(4, 8),
      card(card_header("Area"),
           selectInput("trend_geo", NULL, choices = NULL, width = "100%"),
           uiOutput("trend_summary")),
      card(full_screen = TRUE, card_header("Weekly cases, deaths and test positivity"),
           plotlyOutput("trend_plot", height = "330px"))
    ),
    card(full_screen = TRUE, card_header("Cumulative cases and case fatality rate"),
         plotlyOutput("cum_plot", height = "300px"))
  ),

  nav_panel("Forecast",
    uiOutput("forecast_note"),
    layout_columns(
      col_widths = c(8, 4),
      card(full_screen = TRUE,
           card_header(class = "d-flex justify-content-between align-items-center",
                       "Expected cases for the next 4 weeks",
                       selectInput("fc_geo", NULL, choices = NULL, width = "220px")),
           plotlyOutput("forecast_plot", height = "380px"),
           card_footer(class = "small text-muted",
                       "Quasi-Poisson trend on the last 6 weeks, with an 80% interval. ",
                       "The dashed line is the epidemic threshold.")),
      card(card_header("Districts forecast above the threshold"), DTOutput("risk_table"))
    )
  ),

  nav_panel("Alerts",
    layout_columns(
      col_widths = c(9, 3),
      card(card_header("Alerts raised by the KPI rules"), DTOutput("alerts_table")),
      card(card_header("Alert rules"), tableOutput("rules_table"),
           actionButton("test_sms", "Send a test SMS", class = "btn-outline-primary"),
           tags$p(class = "small text-muted mt-2", textOutput("sms_mode", inline = TRUE)))
    ),
    card(card_header("SMS log"), DTOutput("sms_table"))
  ),

  nav_panel("Data quality",
    card(full_screen = TRUE, card_header("Report completeness and timeliness by district and week"),
         plotlyOutput("quality_heatmap", height = "430px")),
    layout_columns(
      col_widths = c(5, 7),
      card(card_header("Validation rules"), DTOutput("rule_table")),
      card(card_header("Rejected and superseded reports"), DTOutput("rejected_table"))
    ),
    card(card_header("ETL runs"), DTOutput("etl_table"))
  ),

  nav_panel("Reports",
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Weekly situation report"),
           p("A publication-ready report for senior officials with key figures, the epidemic ",
             "curve, the situation by region and district, a map, alerts and data quality, for the ",
             "selected disease and week."),
           downloadButton("dl_report", "Download situation report (HTML)", class = "btn-primary"),
           uiOutput("pandoc_note")),
      card(card_header("Data for Tableau and Power BI"),
           p("Every ETL run writes the indicator tables to ", code("data/exports/"),
             " as CSV files. Connect Tableau or Power BI to these files (or to the SQLite ",
             "database ", code("data/surveillance.sqlite"), ") and refresh. See ",
             code("dashboards/README.md"), "."),
           downloadButton("dl_district", "District indicators (CSV)"),
           downloadButton("dl_region", "Region indicators (CSV)"),
           downloadButton("dl_alerts", "Alerts (CSV)"))
    )
  ),
  nav_spacer(),
  nav_item(tags$span(class = "badge bg-warning text-dark", "SIMULATED DATA"))
)

# ------------------------------------------------------------------------------ server

server <- function(input, output, session) {

  db <- reactivePoll(
    3000, session,
    checkFunc = function() {
      f <- db_path(DATA_DIR)
      if (file.exists(f)) file.info(f)$mtime else 0
    },
    valueFunc = function() load_dashboard_data(DATA_DIR)
  )
  jump_to_latest <- reactiveVal(TRUE)

  observe({
    nk <- db()$kpi_national_week
    weeks <- sort(unique(nk$epi_week_label), decreasing = TRUE)
    sel <- isolate(input$week)
    if (isTRUE(isolate(jump_to_latest())) || is.null(sel) || !sel %in% weeks) sel <- weeks[1]
    updateSelectInput(session, "week", choices = weeks, selected = sel)
    jump_to_latest(FALSE)
  })

  observe({
    d <- CFG$districts
    if (input$region != "ALL") d <- d[d$region == input$region, ]
    geo <- c(if (input$region == "ALL") c("National" = "NAT") else
               stats::setNames(paste0("REG:", input$region), paste("Region", input$region)),
             stats::setNames(paste0("DIS:", d$district), d$district))
    updateSelectInput(session, "trend_geo", choices = geo)
    fc <- c("National" = "National", stats::setNames(d$district, d$district))
    updateSelectInput(session, "fc_geo", choices = fc)
  })

  week_date <- reactive({
    req(input$week)
    epi_week_start(substr(input$week, 1, 4), substr(input$week, 7, 8))
  })

  dk <- reactive({
    d <- db()$kpi_district_week
    d <- d[d$disease == input$disease, ]
    if (input$region != "ALL") d <- d[d$region == input$region, ]
    d
  })
  agg <- reactive({
    if (input$region == "ALL") {
      a <- db()$kpi_national_week
    } else {
      a <- db()$kpi_region_week
      a <- a[a$region == input$region, ]
    }
    a[a$disease == input$disease, ]
  })
  this_week <- reactive(agg()[agg()$week_start == week_date(), ])
  prev_week <- reactive(agg()[agg()$week_start == week_date() - 7, ])
  alerts_f <- reactive({
    a <- db()$alerts
    if (is.null(a)) return(a)
    a <- a[a$disease == input$disease | a$rule == "missing_report", ]
    if (input$region != "ALL") a <- a[a$region == input$region, ]
    a
  })
  week_alerts <- reactive({
    a <- alerts_f()
    if (is.null(a)) return(a)
    a[a$week_start == week_date(), ]
  })

  # ---- sidebar
  observeEvent(input$new_week, {
    withProgress(message = "Receiving reports and running the ETL...", value = 0.3, {
      ws <- simulate_next_week(CFG, file.path(DATA_DIR, "raw"))
      run <- run_etl(CFG, DATA_DIR, quiet = TRUE)
      incProgress(0.7)
    })
    jump_to_latest(TRUE)
    showNotification(
      sprintf("Week %s received: %d reports loaded, %d rejected, %d new alert(s), %d SMS (%s).",
              epi_week_label(ws), run$clean_rows, run$rejected_rows, run$new_alerts,
              run$sms_alerts, Sys.getenv("SMS_MODE", CFG$alerts$sms$mode)),
      type = if (run$sms_alerts > 0) "warning" else "message", duration = 8)
  })
  output$last_update <- renderUI({
    r <- db()$etl_runs
    if (is.null(r)) return(NULL)
    r <- r[nrow(r), ]
    tags$p(class = "small text-muted mt-2",
           sprintf("Last ETL run: %s. Latest week: %s.", r$run_at, r$latest_week))
  })

  # ---- overview
  output$vb_cases <- renderText(num(this_week()$cases))
  output$vb_cases_sub <- renderUI({
    now <- this_week()$cases
    before <- prev_week()$cases
    if (!length(before)) return(NULL)
    change <- if (before > 0) sprintf("%+.0f%%", 100 * (now - before) / before) else "new"
    tags$span(sprintf("%s vs previous week (%s)", change, num(before)))
  })
  output$vb_deaths <- renderText(num(this_week()$deaths))
  output$vb_deaths_sub <- renderUI(tags$span(sprintf(
    "%s cumulative, case fatality %s", num(this_week()$cum_deaths), pct(this_week()$cfr))))
  output$vb_third_title <- renderText(
    if (input$disease == "COVID19") "Test positivity (week)" else "Suspected cases (week)")
  output$vb_third <- renderText(
    if (input$disease == "COVID19") pct(this_week()$positivity) else num(this_week()$suspected))
  output$vb_third_sub <- renderUI(tags$span(sprintf(
    "%s tests, %s cumulative cases", num(this_week()$tested), num(this_week()$cum_cases))))
  output$vb_alerts <- renderText({
    a <- week_alerts()
    if (is.null(a)) "0" else as.character(nrow(a))
  })
  output$vb_alerts_sub <- renderUI({
    a <- week_alerts()
    if (is.null(a) || !nrow(a)) return(tags$span("No alert"))
    tab <- table(factor(a$severity, levels = names(SEVERITY_COLORS)))
    tags$span(paste(sprintf("%d %s", tab[tab > 0], names(tab)[tab > 0]), collapse = ", "))
  })

  output$epi_curve <- renderPlotly({
    rk <- db()$kpi_region_week
    rk <- rk[rk$disease == input$disease, ]
    if (input$region != "ALL") rk <- rk[rk$region == input$region, ]
    nat <- agg()
    plot_ly() |>
      add_bars(data = rk, x = ~week_start, y = ~cases, color = ~region,
               colors = "Set2", hovertemplate = "%{y} cases") |>
      add_lines(data = nat, x = ~week_start, y = ~deaths, name = "Deaths", yaxis = "y2",
                line = list(color = "#333333", width = 2)) |>
      plot_layout(barmode = "stack",
                  xaxis = list(title = ""), yaxis = list(title = "Confirmed cases"),
                  yaxis2 = list(title = "Deaths", overlaying = "y", side = "right",
                                rangemode = "tozero", showgrid = FALSE),
                  shapes = list(list(type = "line", x0 = week_date(), x1 = week_date(),
                                     yref = "paper", y0 = 0, y1 = 1,
                                     line = list(color = "#d9534f", dash = "dot"))))
  })

  output$reporting_box <- renderUI({
    w <- this_week()
    tagList(
      tags$h2(class = "mb-0", pct(w$completeness, 0)),
      tags$p(class = "text-muted", sprintf("of expected reports received (%d of %d districts)",
                                           as.integer(w$reports_received),
                                           as.integer(w$reports_expected))),
      tags$h2(class = "mb-0", pct(w$timeliness, 0)),
      tags$p(class = "text-muted", sprintf("received on time (within %d days)",
                                           CFG$settings$timely_days)),
      tags$h4(class = "mb-0", num(w$cum_cases)),
      tags$p(class = "text-muted", "cumulative confirmed cases")
    )
  })

  output$district_table <- renderDT({
    d <- dk()[dk()$week_start == week_date(), ]
    a <- week_alerts()
    n_alerts <- if (is.null(a)) 0 else as.integer(table(a$district)[d$district])
    out <- data.frame(
      District = d$district, Region = d$region,
      Reported = ifelse(d$reported, ifelse(d$timely, "on time", "late"), "missing"),
      Cases = d$cases, `Per 100,000` = round(d$incidence_100k, 2), Deaths = d$deaths,
      `Cumulative cases` = d$cum_cases, `Case fatality` = pct(d$cfr),
      Positivity = pct(d$positivity), Alerts = ifelse(is.na(n_alerts), 0, n_alerts),
      check.names = FALSE)
    datatable(out[order(-out$Cases), ], rownames = FALSE,
              options = list(pageLength = 10, dom = "tip")) |>
      formatStyle("Alerts", color = styleInterval(0, c("inherit", "#d9534f")),
                  fontWeight = styleInterval(0, c("normal", "bold"))) |>
      formatStyle("Reported", color = styleEqual(c("missing", "late"), c("#d9534f", "#e8a33d")))
  })

  # ---- map
  output$map <- renderPlotly({
    d <- dk()[dk()$week_start == week_date(), ]
    metric <- input$map_metric
    v <- d[[metric]]
    v[is.na(v)] <- 0
    label <- c(cases = "Weekly cases", incidence_100k = "Per 100,000 (week)",
               attack_rate_100k = "Cumulative per 100,000")[[metric]]
    size <- 8 + 40 * sqrt(v / max(c(v, 1e-9)))
    hover <- sprintf("<b>%s</b> (%s)<br>%s: %s<br>Cases this week: %d<br>Cumulative: %d<br>%s",
                     d$district, d$region, label, format(round(v, 1), big.mark = ","),
                     as.integer(d$cases), as.integer(d$cum_cases),
                     ifelse(d$reported, "", "<i>no report this week</i>"))
    a <- week_alerts()
    alerted <- d[d$district %in% a$district, ]
    p <- plot_ly(d, type = "scattermapbox", mode = "markers", lat = ~lat, lon = ~lon,
                 text = hover, hoverinfo = "text", name = label,
                 marker = list(size = size, color = v, colorscale = "YlOrRd", reversescale = TRUE,
                               cmin = 0, cmax = max(c(v, 1)), opacity = 0.8,
                               colorbar = list(title = label, thickness = 12)))
    if (nrow(alerted)) {
      # Mapbox markers have no outline: show alerts as a larger translucent red halo
      p <- add_trace(p, data = alerted, type = "scattermapbox", mode = "markers",
                     inherit = FALSE, lat = ~lat, lon = ~lon, hoverinfo = "skip", showlegend = FALSE,
                     marker = list(size = size[d$district %in% alerted$district] + 12,
                                   color = "rgba(217,83,79,0.25)"))
    }
    p |>
      layout(mapbox = list(style = "open-street-map", zoom = 4.6,
                           center = list(lat = 6.6, lon = 20.8)),
             margin = list(l = 0, r = 0, t = 0, b = 0), showlegend = FALSE) |>
      config(displaylogo = FALSE)
  })
  output$map_alerts <- renderDT({
    a <- week_alerts()
    if (is.null(a) || !nrow(a)) return(datatable(data.frame(Message = "No alert this week"),
                                                 rownames = FALSE, options = list(dom = "t")))
    datatable(data.frame(District = a$district, Alert = a$label, Severity = a$severity),
              rownames = FALSE, options = list(dom = "tp", pageLength = 12)) |>
      formatStyle("Severity", color = styleEqual(names(SEVERITY_COLORS), SEVERITY_COLORS),
                  fontWeight = "bold")
  })

  # ---- trends
  trend_data <- reactive({
    req(input$trend_geo)
    g <- input$trend_geo
    if (g == "NAT") {
      d <- db()$kpi_national_week
    } else if (startsWith(g, "REG:")) {
      d <- db()$kpi_region_week
      d <- d[d$region == sub("REG:", "", g), ]
    } else {
      d <- db()$kpi_district_week
      d <- d[d$district == sub("DIS:", "", g), ]
    }
    d[d$disease == input$disease, ]
  })
  output$trend_summary <- renderUI({
    d <- trend_data()
    req(nrow(d))
    last <- d[d$week_start == max(d$week_start), ]
    peak <- d[which.max(d$cases), ]
    tags$ul(class = "list-unstyled mt-3",
      tags$li(tags$b(num(sum(d$cases))), " confirmed cases in total"),
      tags$li(tags$b(num(sum(d$deaths, na.rm = TRUE))), " deaths (case fatality ", pct(last$cfr), ")"),
      tags$li("Peak: ", tags$b(num(peak$cases)), " cases in ", peak$epi_week_label),
      tags$li("Latest week: ", tags$b(num(last$cases)), " cases (", last$epi_week_label, ")"))
  })
  output$trend_plot <- renderPlotly({
    d <- trend_data()
    p <- plot_ly(d, x = ~week_start) |>
      add_bars(y = ~cases, name = "Confirmed cases", marker = list(color = NAVY)) |>
      add_bars(y = ~deaths, name = "Deaths", marker = list(color = "#d9534f"))
    if (input$disease == "COVID19") {
      p <- add_lines(p, y = ~positivity, name = "Test positivity", yaxis = "y2",
                     line = list(color = "#e8a33d", width = 2))
    } else {
      p <- add_lines(p, y = ~suspected, name = "Suspected cases", yaxis = "y2",
                     line = list(color = "#e8a33d", width = 2))
    }
    plot_layout(p, barmode = "group", xaxis = list(title = ""), yaxis = list(title = "Count"),
                yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE,
                              rangemode = "tozero",
                              tickformat = if (input$disease == "COVID19") ".0%" else "",
                              title = if (input$disease == "COVID19") "Positivity" else "Suspected"))
  })
  output$cum_plot <- renderPlotly({
    d <- trend_data()
    plot_ly(d, x = ~week_start) |>
      add_lines(y = ~cum_cases, name = "Cumulative cases", fill = "tozeroy",
                line = list(color = NAVY)) |>
      add_lines(y = ~cfr, name = "Case fatality rate", yaxis = "y2",
                line = list(color = "#d9534f", dash = "dot")) |>
      plot_layout(xaxis = list(title = ""), yaxis = list(title = "Cumulative cases"),
                  yaxis2 = list(overlaying = "y", side = "right", tickformat = ".1%",
                                showgrid = FALSE, rangemode = "tozero", title = "Case fatality"))
  })

  # ---- forecast
  output$forecast_note <- renderUI({
    if (input$disease == "COVID19") return(NULL)
    div(class = "alert alert-info",
        "Forecasts are made for COVID-19 only: Ebola cases are too few for a trend model. ",
        "The charts below show COVID-19.")
  })
  output$forecast_plot <- renderPlotly({
    req(input$fc_geo)
    g <- input$fc_geo
    obs <- if (g == "National") db()$kpi_national_week else
      db()$kpi_district_week[db()$kpi_district_week$district == g, ]
    obs <- obs[obs$disease == "COVID19", ]
    obs <- obs[obs$week_start > max(obs$week_start) - 7 * 16, ]
    fc <- db()$forecasts
    fc <- fc[fc$geo == g, ]
    joined <- rbind(data.frame(week_start = max(obs$week_start),
                               forecast = obs$cases[obs$week_start == max(obs$week_start)],
                               lower = obs$cases[obs$week_start == max(obs$week_start)],
                               upper = obs$cases[obs$week_start == max(obs$week_start)]),
                    fc[, c("week_start", "forecast", "lower", "upper")])
    plot_ly() |>
      add_bars(data = obs, x = ~week_start, y = ~cases, name = "Observed",
               marker = list(color = NAVY)) |>
      add_ribbons(data = joined, x = ~week_start, ymin = ~lower, ymax = ~upper,
                  name = "80% interval", fillcolor = "rgba(232,163,61,0.25)",
                  line = list(color = "transparent")) |>
      add_lines(data = joined, x = ~week_start, y = ~forecast, name = "Forecast",
                line = list(color = "#e8a33d", width = 3, dash = "dash")) |>
      add_lines(x = range(c(obs$week_start, fc$week_start)), y = rep(fc$threshold_cases[1], 2),
                name = "Epidemic threshold", line = list(color = "#d9534f", dash = "dot")) |>
      plot_layout(xaxis = list(title = ""), yaxis = list(title = "Weekly confirmed cases"))
  })
  output$risk_table <- renderDT({
    fc <- db()$forecasts
    fc <- fc[fc$geo != "National", ]
    if (input$region != "ALL") fc <- fc[fc$region == input$region, ]
    risk <- dplyr::summarise(dplyr::group_by(fc, geo, region),
                             peak = max(forecast), threshold = threshold_cases[1],
                             first = if (any(at_risk)) min(epi_week_label[at_risk]) else NA_character_,
                             .groups = "drop")
    risk <- risk[order(-risk$peak / risk$threshold), ]
    risk$status <- ifelse(!is.na(risk$first), "above threshold", "below")
    datatable(data.frame(District = risk$geo, Region = risk$region,
                         `Highest forecast` = round(risk$peak, 1),
                         Threshold = round(risk$threshold, 1),
                         `First week above` = ifelse(is.na(risk$first), "-", risk$first),
                         check.names = FALSE),
              rownames = FALSE, options = list(dom = "tp", pageLength = 10)) |>
      formatStyle("First week above", color = styleEqual("-", "inherit", default = "#d9534f"),
                  fontWeight = "bold")
  })

  # ---- alerts
  output$alerts_table <- renderDT({
    a <- alerts_f()
    if (is.null(a) || !nrow(a)) return(datatable(data.frame(Message = "No alert"), rownames = FALSE))
    a <- a[order(a$week_start, decreasing = TRUE), ]
    datatable(data.frame(Week = a$epi_week_label, District = a$district, Region = a$region,
                         Severity = a$severity, Alert = a$label,
                         Value = format_value(a$rule, a$value), Message = a$message),
              rownames = FALSE,
              options = list(pageLength = 10, columnDefs = list(list(visible = FALSE, targets = 6)))) |>
      formatStyle("Severity", color = styleEqual(names(SEVERITY_COLORS), SEVERITY_COLORS),
                  fontWeight = "bold")
  })
  output$rules_table <- renderTable({
    do.call(rbind, lapply(CFG$alerts$rules, function(r) data.frame(
      Rule = r$label, Disease = if (r$disease == "ANY") "All" else disease_label(CFG, r$disease))))
  }, striped = TRUE, spacing = "xs")
  output$sms_mode <- renderText(sprintf(
    "SMS mode: %s. Only alerts for the latest week are sent; older ones are logged as history.",
    Sys.getenv("SMS_MODE", CFG$alerts$sms$mode)))
  output$sms_table <- renderDT({
    s <- db()$sms_log
    if (is.null(s)) return(NULL)
    s <- s[order(s$sent_at, decreasing = TRUE), ]
    s <- s[s$status != "not sent (historical)" | seq_len(nrow(s)) <= 200, ]
    datatable(s[, c("sent_at", "recipient", "phone", "status", "message")], rownames = FALSE,
              colnames = c("Time", "Recipient", "Phone", "Status", "Message"),
              options = list(pageLength = 8, order = list(list(0, "desc"))))
  })
  observeEvent(input$test_sms, {
    msg <- sprintf("[%s] Test message from the surveillance dashboard, %s.",
                   CFG$alerts$sms$sender, format(Sys.time(), "%Y-%m-%d %H:%M"))
    phone <- Sys.getenv("SMS_PHONE_NATIONAL")
    status <- send_sms(phone, msg, CFG)
    con <- db_connect(DATA_DIR)
    DBI::dbWriteTable(con, "sms_log", data.frame(
      alert_id = "TEST", recipient = "National surveillance focal point",
      phone = mask_phone(phone), status = status,
      sent_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), message = msg), append = TRUE)
    DBI::dbDisconnect(con)
    showNotification(paste("Test SMS:", status), type = "message")
  })

  # ---- data quality
  output$quality_heatmap <- renderPlotly({
    d <- dk()
    d$code <- ifelse(!d$reported, 0, ifelse(d$timely, 2, 1))
    d$status <- c("missing", "late", "on time")[d$code + 1]
    order <- unique(d$district[order(d$region, d$district)])
    d$district <- factor(d$district, levels = rev(order))
    plot_ly(d, x = ~epi_week_label, y = ~district, z = ~code, text = ~status, type = "heatmap",
            hovertemplate = "%{y}, %{x}: %{text}<extra></extra>", showscale = FALSE,
            colorscale = list(c(0, "#d9534f"), c(0.33, "#d9534f"), c(0.34, "#e8a33d"),
                              c(0.66, "#e8a33d"), c(0.67, "#4caf7d"), c(1, "#4caf7d")),
            zmin = 0, zmax = 2, xgap = 1, ygap = 1) |>
      layout(margin = list(l = 130, r = 10, t = 30, b = 60),
             xaxis = list(title = "", tickangle = -60), yaxis = list(title = ""),
             annotations = list(list(x = 1, y = 1.08, xref = "paper", yref = "paper",
                                     xanchor = "right", showarrow = FALSE,
                                     text = paste("<span style='color:#4caf7d'>&#9632;</span> on time",
                                                  "<span style='color:#e8a33d'>&#9632;</span> late",
                                                  "<span style='color:#d9534f'>&#9632;</span> missing")))) |>
      config(displaylogo = FALSE)
  })
  output$rule_table <- renderDT({
    q <- db()$quality_rules
    datatable(data.frame(Rule = q$description, Type = q$severity, Rows = q$rows_failed,
                         Share = pct(q$rows_failed / q$rows_checked)),
              rownames = FALSE, options = list(dom = "t", pageLength = 20)) |>
      formatStyle("Type", color = styleEqual(c("error", "warning"), c("#d9534f", "#e8a33d")))
  })
  output$rejected_table <- renderDT({
    r <- db()$reports_rejected
    datatable(r[, c("status", "errors", "source_file", "district_raw", "disease_raw", "epi_week_raw",
                    "suspected", "confirmed", "deaths", "tested", "positive")],
              rownames = FALSE,
              colnames = c("Status", "Reason", "File", "District", "Disease", "Week", "Suspected",
                           "Confirmed", "Deaths", "Tested", "Positive"),
              options = list(pageLength = 8, scrollX = TRUE))
  })
  output$etl_table <- renderDT({
    r <- db()$etl_runs
    datatable(r[nrow(r):1, ], rownames = FALSE, options = list(dom = "tp", pageLength = 5))
  })

  # ---- reports and downloads
  output$pandoc_note <- renderUI({
    if (rmarkdown::pandoc_available()) return(NULL)
    div(class = "alert alert-warning small mt-2",
        "Pandoc is needed to build the report. It comes with RStudio, or install it from pandoc.org.")
  })
  output$dl_report <- downloadHandler(
    filename = function() sprintf("situation_report_%s_%s.html", input$disease, input$week),
    content = function(file) {
      withProgress(message = "Building the report...", value = 0.5, {
        # Work out every path before rendering: render() changes the working directory
        params <- list(data_dir = normalizePath(DATA_DIR), config_dir = normalizePath("config"),
                       code_dir = normalizePath("R"), disease = input$disease, week = input$week)
        tmp <- file.path(tempdir(), "situation_report.Rmd")
        file.copy("reports/situation_report.Rmd", tmp, overwrite = TRUE)
        out <- rmarkdown::render(tmp, output_file = "situation_report.html",
                                 output_dir = tempdir(), quiet = TRUE,
                                 envir = new.env(), params = params)
        file.copy(out, file, overwrite = TRUE)
      })
    }
  )
  csv_download <- function(name, data_fun) downloadHandler(
    filename = function() paste0(name, ".csv"),
    content = function(file) utils::write.csv(to_db(data_fun()), file, row.names = FALSE)
  )
  output$dl_district <- csv_download("kpi_district_week", function() db()$kpi_district_week)
  output$dl_region <- csv_download("kpi_region_week", function() db()$kpi_region_week)
  output$dl_alerts <- csv_download("alerts", function() db()$alerts)
}

shinyApp(ui, server)
