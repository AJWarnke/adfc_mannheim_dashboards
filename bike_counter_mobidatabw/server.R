# ════════════════════════════════════════════════════════════
# Cloud Run Job "bike-counter-refresh" manuell starten
# Entspricht: gcloud run jobs execute bike-counter-refresh \
#               --region europe-west3 --project adfc-483617
# aber per REST-API (kein gcloud-SDK im Container nötig) und ohne
# --wait: der Start kehrt sofort zurück, die App blockiert nicht.
# Keine zusätzlichen Pakete: nutzt httr und gcs_token() aus global.R
# (Token vom Cloud-Run-Metadata-Server = Service Account des Dienstes).
# ════════════════════════════════════════════════════════════
GCP_PROJECT        <- "adfc-483617"
GCP_REGION         <- "europe-west3"
GCP_JOB            <- "bike-counter-refresh"
REFRESH_COOLDOWN_H <- 12
CLOUD_RUN_JOB_URL  <- sprintf(
  "https://run.googleapis.com/v2/projects/%s/locations/%s/jobs/%s",
  GCP_PROJECT, GCP_REGION, GCP_JOB
)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# Prozessweite Sperre: verhindert, dass zwei Sitzungen kurz nacheinander
# starten, bevor die API die neue Ausführung schon meldet.
.refresh_guard <- new.env()
.refresh_guard$last_trigger <- as.POSIXct(NA, tz = "UTC")

# Aufruf der Cloud-Run-API; gibt die geparste JSON-Antwort zurück.
gcp_request <- function(url, method = c("GET", "POST")) {
  method <- match.arg(method)
  auth   <- httr::add_headers(Authorization = paste("Bearer", gcs_token()))
  res <- if (method == "GET") {
    httr::GET(url, auth, httr::timeout(20))
  } else {
    httr::POST(url, auth, httr::content_type_json(), body = "{}", httr::timeout(20))
  }
  parsed <- tryCatch(httr::content(res, as = "parsed", type = "application/json"),
                     error = function(e) NULL)
  if (httr::status_code(res) >= 300) {
    msg <- if (!is.null(parsed$error$message)) parsed$error$message else ""
    stop("Cloud-Run-API HTTP ", httr::status_code(res), ": ", msg)
  }
  parsed
}

parse_rfc3339 <- function(x) {
  if (is.null(x) || !nzchar(x)) return(as.POSIXct(NA, tz = "UTC"))
  as.POSIXct(sub("(\\.[0-9]+)?Z$", "", x), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
}

# Status der letzten Ausführung + ob ein neuer Start erlaubt ist.
# Gezählt wird JEDE Ausführung (auch geplante Läufe), damit die Quelle
# höchstens alle 12 Stunden abgefragt wird.
fetch_refresh_job_state <- function() {
  tryCatch({
    job <- gcp_request(CLOUD_RUN_JOB_URL)
    ex  <- job$latestCreatedExecution

    times <- c(parse_rfc3339(ex$createTime), .refresh_guard$last_trigger)
    last  <- if (all(is.na(times))) as.POSIXct(NA, tz = "UTC") else max(times, na.rm = TRUE)
    status  <- ex$completionStatus %||% "UNBEKANNT"
    running <- status %in% c("EXECUTION_RUNNING", "EXECUTION_PENDING")
    next_allowed <- last + REFRESH_COOLDOWN_H * 3600

    list(
      ok           = TRUE,
      status       = status,
      running      = running,
      execution    = basename(ex$name %||% ""),
      last_start   = last,
      last_end     = parse_rfc3339(ex$completionTime),
      next_allowed = next_allowed,
      allowed      = !running && (is.na(last) || Sys.time() >= next_allowed)
    )
  }, error = function(e) list(ok = FALSE, allowed = FALSE, error = conditionMessage(e)))
}

# Startet den Job. Prüft die Sperre unmittelbar vorher noch einmal frisch.
trigger_refresh_job <- function() {
  state <- fetch_refresh_job_state()
  if (!isTRUE(state$ok)) stop(state$error)
  if (!isTRUE(state$allowed))
    stop("Aktualisierung l\u00e4uft bereits oder liegt weniger als ",
         REFRESH_COOLDOWN_H, " Stunden zur\u00fcck.")

  previous <- .refresh_guard$last_trigger
  .refresh_guard$last_trigger <- Sys.time()
  tryCatch({
    op <- gcp_request(paste0(CLOUD_RUN_JOB_URL, ":run"), method = "POST")
    basename(op$metadata$name %||% "")
  }, error = function(e) {
    .refresh_guard$last_trigger <- previous   # Start fehlgeschlagen -> Sperre zurücknehmen
    stop(e)
  })
}


server <- function(input, output, session) {
  data_ready <- reactiveVal(FALSE)

  showModal(modalDialog(
    title = "Verbinde mit Databricks …",
    "Der SQL-Warehouse startet gerade. Beim ersten Aufruf kann das bis zu ~1 Minute dauern. Bitte warten …",
    footer = NULL, easyClose = FALSE
  ))

  session$onFlushed(function() {
    load_app_data()                 # blocking, but the modal is already visible
    sel <- pick_default(STANDORT_CHOICES)
    for (id in standort_dropdowns)
      updateSelectInput(session, id, choices = STANDORT_CHOICES, selected = sel)
    updateSelectInput(session, "monthly_standort_compare_ym",
                      choices = ym_choices, selected = ym_choices[1])
    data_ready(TRUE)
    removeModal()
  }, once = TRUE)

  # ════════════════════════════════════════════════════════════
  # 1. ARCHITECTURE — list of Standort dropdowns. They are now
  # populated in the onFlushed() callback above, AFTER load_app_data()
  # has run. The previous observe()/local ym_choices were removed:
  # they executed before the data existed, and the local ym_choices
  # shadowed the global one set by load_app_data(), which left the
  # year-month dropdown empty.
  # ════════════════════════════════════════════════════════════
  standort_dropdowns <- c(
    "analysis_standort", "last14_station",
    "cumulative_standort", "cumulative_partial_standort",
    "cumulative_bar_standort", "raw_standort", "monthly_bar_standort"
  )

  # ---- Übersicht ----
  output$overview_n_standorte <- renderValueBox({
    req(data_ready())
    valueBox(
      value = length(unique(bike_counter$Standort)),
      subtitle = "Anzahl Standorte",
      icon = icon("map-marker"), color = "blue"
    )
  })

  output$overview_latest_obs <- renderValueBox({
    req(data_ready())
    latest <- max(bike_counter$date, na.rm = TRUE)
    valueBox(
      value = format(latest, "%d.%m.%Y"),
      subtitle = "Letzte Beobachtung",
      icon = icon("calendar-check"), color = "green"
    )
  })

  output$overview_total_obs <- renderValueBox({
    req(data_ready())
    valueBox(
      value = format(nrow(bike_counter), big.mark = ".", decimal.mark = ","),
      subtitle = "Gesamte Datensätze",
      icon = icon("database"), color = "purple"
    )
  })

  output$overview_standort_table <- renderDT({
    req(data_ready())
    df_summary <- bike_counter %>%
      group_by(Standort) %>%
      summarise(
        Erste_Beobachtung  = format(min(date, na.rm = TRUE), "%d.%m.%Y"),
        Letzte_Beobachtung = format(max(date, na.rm = TRUE), "%d.%m.%Y"),
        Anzahl_Datensaetze = n(),
        .groups = "drop"
      ) %>%
      arrange(Standort) %>%
      rename(
        `Erste Beobachtung`  = Erste_Beobachtung,
        `Letzte Beobachtung` = Letzte_Beobachtung,
        `Anzahl Datensätze`  = Anzahl_Datensaetze
      )

    datatable(
      df_summary, rownames = FALSE,
      options = list(pageLength = 25, dom = "ft",
                     language = list(search = "Suchen"), scrollX = TRUE),
      class = "cell-border stripe compact"
    ) %>% formatStyle("Standort", fontWeight = "bold")
  })

  # ---- Karte ----
  output$site_map <- renderLeaflet({
	req(data_ready())
    leaflet(data = sites_unique) %>%
      addTiles() %>%
      addMarkers(~longitude, ~latitude, label = ~name,
                 clusterOptions = markerClusterOptions())
  })

  # ---- Helper plot functions (base R) ----
  plot_yearly_bars <- function(df, title) {
    yearly_sums <- aggregate(counter ~ year, data = df, sum, na.rm = TRUE)
    par(mar = c(5, 6, 4, 2) + 0.1)
    barplot(
      height = yearly_sums$counter, names.arg = yearly_sums$year,
      xlab = "Jahr", ylab = "", main = title, col = COL_PRIMARY, yaxt = "n"
    )
    yticks <- axTicks(2)
    axis(2, at = yticks,
         labels = format(yticks, scientific = FALSE, big.mark = ".", decimal.mark = ","),
         las = 1)
  }

  plot_quarter_ts <- function(df, title) {
    df$quarter <- lubridate::quarter(df$date)
    q_avg <- aggregate(counter ~ year + quarter, data = df, FUN = sum, na.rm = TRUE)
    q_avg$quarter_start <- as.Date(paste0(q_avg$year, "-", (q_avg$quarter - 1) * 3 + 1, "-01"))
    q_avg$date_mid <- q_avg$quarter_start + 45
    q_avg <- q_avg[order(q_avg$date_mid), ]
    plot(q_avg$date_mid, q_avg$counter, type = "b",
         xlab = "Quartal", ylab = "Radfahrer pro Quartal",
         main = title, col = "darkred", pch = 19, xaxt = "n")
    axis(1, at = q_avg$date_mid,
         labels = paste0(q_avg$year, " Q", q_avg$quarter), las = 2, cex.axis = 0.8)
  }

  plot_month_ts <- function(df, title) {
    current_year  <- lubridate::year(Sys.Date())
    current_month <- lubridate::month(Sys.Date())
    df <- df[!(df$year == current_year & df$month == current_month), ]
    m_sum <- aggregate(counter ~ year + month, data = df, FUN = sum, na.rm = TRUE)
    m_sum$month_start <- as.Date(sprintf("%d-%02d-01", m_sum$year, m_sum$month))
    m_sum$date_mid <- m_sum$month_start + 14
    m_sum <- m_sum[order(m_sum$date_mid), ]
    par(mar = c(5, 6, 4, 2) + 0.1)
    plot(m_sum$date_mid, m_sum$counter, type = "l",
         xlab = "Monat", ylab = "", main = title, col = "darkgreen", lwd = 2, yaxt = "n")
    grid(nx = NA, ny = NULL, lty = 2, col = "lightgray")
    yticks <- axTicks(2)
    axis(2, at = yticks,
         labels = format(yticks, scientific = FALSE, big.mark = ".", decimal.mark = ","),
         las = 1)
  }

  # ---- Standort Analysis ----
  output$analysis_barplot <- renderPlot({
    req(data_ready())
    req(input$analysis_standort)
    plot_yearly_bars(get_standort(input$analysis_standort),
                     paste("Anzahl Radfahrende -", input$analysis_standort))
  })
  output$analysis_quarter_ts <- renderPlot({
    req(data_ready())
    req(input$analysis_standort)
    plot_quarter_ts(get_standort(input$analysis_standort),
                    paste("Quartalsverlauf -", input$analysis_standort))
  })
  output$analysis_month_ts <- renderPlot({
    req(data_ready())
    req(input$analysis_standort)
    plot_month_ts(get_standort(input$analysis_standort),
                  paste("Monatsverlauf -", input$analysis_standort))
  })

  # ════════════════════════════════════════════════════════════
  # 1. ARCHITECTURE — single helper renders ALL cumulative line
  # charts. Collapses ~150 duplicated lines into one function.
  # ════════════════════════════════════════════════════════════
  render_cumulative_lines <- function(df, max_doy = Inf, title, x_range = NULL,
                                      tickvals = MONTH_STARTS, ticktext = MONTH_ABBR_DE) {
    daily <- compute_cumulative(df, max_doy)
    if (is.null(daily)) return(NULL)

    # order legend by final cumulative total (descending)
    totals <- tapply(daily$cumulative, daily$year, max)
    ordered_years <- names(sort(totals, decreasing = TRUE))

    fig <- plot_ly()
    for (yr in ordered_years) {
      yd <- daily[daily$year == as.integer(yr), ]
      yd <- yd[order(yd$day_of_year), ]
      if (nrow(yd) == 0) next
      fig <- add_trace(
        fig, data = yd, x = ~day_of_year, y = ~cumulative,
        type = "scatter", mode = "lines", name = yr, line = list(width = 2),
        hovertemplate = paste0("Jahr: ", yr,
                               "<br>Tag: %{x}<br>Kumuliert: %{y:,.0f}<extra></extra>")
      )
    }

    if (is.null(x_range)) x_range <- c(1, 366)
    fig %>%
      plotly::layout(
        title = title,
        xaxis = list(title = "Tag des Jahres", tickmode = "array",
                     tickvals = tickvals, ticktext = ticktext, range = x_range),
        yaxis = list(title = "Kumulierte Summe der Radfahrer", separatethousands = TRUE),
        hovermode = "closest",
        legend = list(title = list(text = "Jahr"), orientation = "v",
                      x = 0.02, y = 0.98, bgcolor = "rgba(255,255,255,0.8)",
                      bordercolor = "gray", borderwidth = 1)
      ) %>%
      style_plot()
  }

  output$cumulative_plot <- renderPlotly({
    req(data_ready())
    req(input$cumulative_standort)
    render_cumulative_lines(
      get_standort(input$cumulative_standort),
      title = paste("Jahresvergleich kumulativ (gesamtes Jahr) -", input$cumulative_standort)
    )
  })

  output$cumulative_partial_plot <- renderPlotly({
    req(data_ready())
    req(input$cumulative_partial_standort)
    df <- get_standort(input$cumulative_partial_standort)
    if (nrow(df) == 0) return(NULL)
    max_doy <- max(lubridate::yday(max(df$date, na.rm = TRUE)) - 1L, 1L)
    ref_date_str <- format(max(df$date, na.rm = TRUE) - 1, "%d.%m.")
    vis <- MONTH_STARTS <= max_doy
    render_cumulative_lines(
      df, max_doy = max_doy,
      title = paste0("Jahresvergleich kumulativ (bis Tag ", max_doy, " / ",
                     ref_date_str, ") - ", input$cumulative_partial_standort),
      x_range = c(1, max_doy),
      tickvals = MONTH_STARTS[vis], ticktext = MONTH_ABBR_DE[vis]
    )
  })

  output$cumulative_bar_plot <- renderPlotly({
    req(data_ready())
    req(input$cumulative_bar_standort)
    df <- get_standort(input$cumulative_bar_standort)
    df <- df[!is.na(df$counter), ]
    if (nrow(df) == 0) return(NULL)

    max_date <- max(df$date, na.rm = TRUE)
    max_doy  <- max(lubridate::yday(max_date) - 1L, 1L)
    ref_date_str <- format(max_date - 1, "%d.%m.")

    year_sums <- aggregate(counter ~ year,
                           data = df[df$day_of_year <= max_doy, ], FUN = sum, na.rm = TRUE)
    year_sums <- year_sums[order(year_sums$year), ]
    year_sums$year <- as.character(year_sums$year)

    current_year <- as.character(lubridate::year(max_date))
    bar_colors <- ifelse(year_sums$year == current_year, COL_HIGHLIGHT, COL_PRIMARY)

    plot_ly(
      data = year_sums, x = ~year, y = ~counter, type = "bar",
      marker = list(color = bar_colors),
      hovertemplate = paste0("Jahr: %{x}<br>Kumuliert (bis Tag ", max_doy, " / ",
                             ref_date_str, "): %{y:,.0f}<extra></extra>")
    ) %>%
      plotly::layout(
        title = paste0("Jahresvergleich kumulativ (bis Tag ", max_doy, " / ",
                       ref_date_str, ") - ", input$cumulative_bar_standort),
        xaxis = list(title = "Jahr", type = "category"),
        yaxis = list(title = "Kumulierte Summe der Radfahrer", separatethousands = TRUE),
        hovermode = "closest"
      ) %>%
      style_plot()
  })

  # ---- Raw Data Explorer ----
  observeEvent(input$raw_standort, {
    req(data_ready())
    df <- get_standort(input$raw_standort)
    if (nrow(df) > 0) {
      min_date <- min(df$date, na.rm = TRUE)
      max_date <- max(df$date, na.rm = TRUE)
      updateDateRangeInput(session, "raw_daterange",
                           start = min_date, end = max_date,
                           min = min_date, max = max_date)
    }
  })

  output$raw_timeseries <- renderPlot({
    req(data_ready())
    req(input$raw_standort, input$raw_daterange)
    df <- get_standort(input$raw_standort)
    df <- df[df$date >= input$raw_daterange[1] & df$date <= input$raw_daterange[2], ]

    if (nrow(df) == 0) {
      plot.new(); text(0.5, 0.5, "Keine Daten für den ausgewählten Zeitraum", cex = 1.5)
      return()
    }

    df$ts <- as.POSIXct(df$date)
    df <- df[order(df$ts), ]
    plot(df$ts, df$counter, type = "l",
         xlab = "Jahr", ylab = "Anzahl Radfahrer (pro Stunde)",
         main = paste("Rohdaten Zeitreihe -", input$raw_standort),
         col = COL_PRIMARY, lwd = 1.5, xaxt = "n")
    grid(nx = NA, ny = NULL)
    years <- seq(lubridate::year(min(df$ts)), lubridate::year(max(df$ts)), by = 1)
    abline(v = as.POSIXct(paste0(years, "-01-01")), col = "gray40", lwd = 1, lty = 2)
    axis(1, at = as.POSIXct(paste0(years, "-01-01")), labels = years)
  })

  # ════════════════════════════════════════════════════════════
  # 1. ARCHITECTURE — build the 24-month wide table ONCE (reactive)
  # and reuse it for both the DT output and the CSV download, so
  # they can never disagree.
  # ════════════════════════════════════════════════════════════
  monthly_wide <- reactive({ req(data_ready()); build_monthly_wide(bike_counter, 24) })

  output$monthlyStationTable <- renderDT({
    wide_table <- monthly_wide()
    datatable(
      wide_table,
      extensions = c("Buttons", "FixedColumns"),   # 2. BUGFIX: dom "B" + frozen col need these
      options = list(
        pageLength = 25, scrollX = TRUE, scrollY = "600px",
        fixedColumns = list(leftColumns = 1),
        dom = "Bfrtip",
        buttons = c("copy", "csv", "excel"),
        language = list(
          search = "Suchen:", lengthMenu = "Zeige _MENU_ Einträge",
          info = "Zeige _START_ bis _END_ von _TOTAL_ Standorten",
          paginate = list(first = "Erste", last = "Letzte",
                          `next` = "Nächste", previous = "Vorherige")
        )
      ),
      rownames = FALSE, class = "cell-border stripe compact"
    ) %>%
      formatStyle(columns = names(wide_table), fontSize = "12px") %>%
      formatStyle("Standort", fontWeight = "bold", backgroundColor = "#f5f5f5")
  })

  output$downloadMonthlyTable <- downloadHandler(
    filename = function() paste0("monatsübersicht_radfahrer_", Sys.Date(), ".csv"),
    content  = function(file) write.csv(monthly_wide(), file, row.names = FALSE, fileEncoding = "UTF-8")
  )

  # ---- Monthly Barchart (Monatsbalken) ----
  output$monthly_bar_plot <- renderPlotly({
    req(data_ready())
    req(input$monthly_bar_standort, input$monthly_bar_month)

    selected_month <- as.integer(input$monthly_bar_month)
    selected_month_label <- MONTH_FULL_DE[selected_month]

    df <- get_standort(input$monthly_bar_standort)
    if (nrow(df) == 0)
      return(plotly_empty() %>% plotly::layout(title = "Keine Daten für diesen Standort"))
    df$dom <- as.integer(format(df$date, "%d"))

    max_date      <- max(df$date, na.rm = TRUE)
    current_month <- as.integer(format(max_date, "%m"))
    cutoff_day    <- as.integer(format(max_date, "%d")) - 1L
    subtitle_txt  <- ""

    if (selected_month == current_month) {
      if (cutoff_day < 1)
        return(plotly_empty() %>% plotly::layout(
          title = paste0("Keine vollständigen Daten für ",
                         selected_month_label, " - ", input$monthly_bar_standort)))
      df <- df[df$dom <= cutoff_day, ]
      subtitle_txt <- paste0(" (nur bis zum ", cutoff_day, ". des Monats)")
    }

    df_plot <- df %>%
      filter(month == selected_month) %>%
      group_by(year) %>%
      summarise(total = sum(counter, na.rm = TRUE), .groups = "drop") %>%
      arrange(year)

    if (nrow(df_plot) == 0)
      return(plotly_empty() %>% plotly::layout(
        title = paste0("Keine Daten für ", selected_month_label,
                       " - ", input$monthly_bar_standort)))

    df_plot$year <- as.character(df_plot$year)
    plot_ly(data = df_plot, x = ~year, y = ~total, type = "bar",
            marker = list(color = COL_PRIMARY),
            hovertemplate = paste0("Jahr: %{x}<br>Monat: ", selected_month_label,
                                   "<br>Summe: %{y:,.0f}<extra></extra>")) %>%
      plotly::layout(
        title = paste0("Monatssummen - ", input$monthly_bar_standort,
                       " - ", selected_month_label, subtitle_txt),
        xaxis = list(title = "Jahr", type = "category"),
        yaxis = list(title = "Summe Radfahrende", separatethousands = TRUE)
      ) %>%
      style_plot()
  })

  # ---- Standortvergleich Monat ----
  monthly_compare_df <- reactive({
    req(data_ready())
    req(input$monthly_standort_compare_ym)
    bike_counter %>%
      mutate(year_month = sprintf("%04d-%02d", year, month)) %>%
      filter(year_month == input$monthly_standort_compare_ym) %>%
      group_by(Standort) %>%
      summarise(total = sum(counter, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(total))
  })

  output$monthly_standort_compare_plot <- renderPlotly({
    df <- monthly_compare_df()
    if (nrow(df) == 0)
      return(plotly_empty() %>% plotly::layout(title = "Keine Daten für diesen Monat"))
    df$Standort <- factor(df$Standort, levels = df$Standort)
    plot_ly(data = df, x = ~Standort, y = ~total, type = "bar",
            marker = list(color = COL_PRIMARY),
            hovertemplate = "Standort: %{x}<br>Summe: %{y:,.0f}<extra></extra>") %>%
      plotly::layout(
        title = paste0("Standortvergleich - ", input$monthly_standort_compare_ym),
        xaxis = list(title = "Standort", tickangle = -40),
        yaxis = list(title = "Summe Radfahrende", separatethousands = TRUE)
      ) %>%
      style_plot()
  })

  output$monthly_standort_compare_table <- renderDT({
    df <- monthly_compare_df() %>%
      transmute(Standort, `Summe Radfahrende` = round(total, -3)) %>%
      arrange(desc(`Summe Radfahrende`))
    datatable(
      df, rownames = FALSE,
      options = list(pageLength = 25, dom = "ft",
                     language = list(search = "Suchen:"), scrollX = TRUE),
      class = "cell-border stripe compact"
    ) %>%
      formatStyle("Standort", fontWeight = "bold") %>%
      formatCurrency("Summe Radfahrende", currency = "", interval = 3,
                     mark = ".", digits = 0)
  })

  # ════════════════════════════════════════════════════════════
  # ---- Letzte 14 Tage (Management-Ansicht) ----
  # Eine gemeinsame reactive() speist KPI-Kacheln UND Plot, damit
  # Zahlen in Kacheln, Titel und Grafik immer übereinstimmen.
  #   * Aktuelles Jahr kräftig (Orange), Vorjahr als Referenzlinie (Blau)
  #   * ältere Jahre nur noch als graue Spanne (min–max) + Ø-Linie
  #   * Vergleich wahlweise wochentagsgleich (52 Wochen versetzt) oder
  #     kalendergleich – Radverkehr hängt stark vom Wochentag ab
  #   * letzter (meist unvollständiger) Tag wird wie in den anderen
  #     Tabs abgeschnitten, damit die Kurve am Ende nicht "einbricht"
  # ════════════════════════════════════════════════════════════
  WOCHENTAG_DE  <- c("So", "Mo", "Di", "Mi", "Do", "Fr", "Sa")
  DELTA_NEUTRAL <- 0.03   # |Veränderung| < 3 % gilt als "stabil" (neutrale Kachel)

  fmt_int <- function(x) format(round(x), big.mark = ".", decimal.mark = ",",
                                scientific = FALSE, trim = TRUE)
  fmt_pct <- function(x) sub(".", ",", sprintf("%+.1f %%", 100 * x), fixed = TRUE)

  # Veränderung über alle Tage, für die beide Werte vorliegen
  pct_change <- function(cur, ref) {
    if (is.null(ref)) return(NA_real_)
    ok <- !is.na(cur) & !is.na(ref)
    if (!any(ok) || sum(ref[ok]) == 0) return(NA_real_)
    sum(cur[ok]) / sum(ref[ok]) - 1
  }

  last14_data <- reactive({
    req(data_ready(), input$last14_station)
    mode <- if (is.null(input$last14_basis)) "weekday" else input$last14_basis

    df <- get_standort(input$last14_station)
    df <- df[!is.na(df$counter), ]
    shiny::validate(shiny::need(nrow(df) > 0, "Keine Daten f\u00fcr diesen Standort"))

    daily    <- aggregate(counter ~ date, data = df, FUN = sum)
    end_date <- max(daily$date) - 1L                # letzter vollständiger Tag
    window   <- seq(end_date - 13L, end_date, by = "day")
    cur_year <- lubridate::year(end_date)
    n_back   <- cur_year - lubridate::year(min(daily$date))

    lookup <- function(dates) daily$counter[match(dates, daily$date)]
    shift  <- function(k) {
      if (mode == "weekday") window - 364L * k      # gleiche Wochentage
      else lubridate::add_with_rollback(window, lubridate::years(-k))
    }

    current <- lookup(window)
    shiny::validate(shiny::need(any(!is.na(current)),
                  "Keine Daten im aktuellen 14-Tage-Fenster"))

    prior <- lapply(seq_len(max(n_back, 0)), function(k) {
      dts <- shift(k); v <- lookup(dts)
      if (all(is.na(v))) NULL else list(year = cur_year - k, dates = dts, values = v)
    })
    prior <- Filter(Negate(is.null), prior)

    # Spanne und Ø nur aus Vorjahren mit vollständigem Fenster
    complete   <- vapply(prior, function(p) !anyNA(p$values), logical(1))
    hist       <- prior[complete]
    hist_mat   <- if (length(hist)) do.call(cbind, lapply(hist, `[[`, "values")) else NULL
    prev       <- if (length(prior) && prior[[1]]$year == cur_year - 1) prior[[1]] else NULL

    list(
      station    = input$last14_station,
      mode       = mode,
      window     = window,
      end_date   = end_date,
      cur_year   = cur_year,
      current    = current,
      prev       = prev,
      hist_years = vapply(hist, `[[`, numeric(1), "year"),
      hist_min   = if (!is.null(hist_mat)) apply(hist_mat, 1, min) else NULL,
      hist_max   = if (!is.null(hist_mat)) apply(hist_mat, 1, max) else NULL,
      hist_mean  = if (!is.null(hist_mat)) rowMeans(hist_mat) else NULL
    )
  })

  # ---- KPI-Kacheln ----
  delta_box <- function(chg, label) {
    if (is.na(chg))
      return(valueBox("\u2013", label, icon = icon("minus"), color = "navy"))
    col <- if (abs(chg) < DELTA_NEUTRAL) "navy" else if (chg > 0) "green" else "red"
    ico <- if (abs(chg) < DELTA_NEUTRAL) "arrow-right" else if (chg > 0) "arrow-up" else "arrow-down"
    valueBox(fmt_pct(chg), label, icon = icon(ico), color = col)
  }

  output$last14_kpi_total <- renderValueBox({
    d <- last14_data()
    valueBox(
      fmt_int(sum(d$current, na.rm = TRUE)),
      paste0("Radfahrende ", format(d$window[1], "%d.%m."), " \u2013 ",
             format(d$end_date, "%d.%m.%Y")),
      icon = icon("bicycle"), color = "orange"
    )
  })

  output$last14_kpi_prev <- renderValueBox({
    d <- last14_data()
    delta_box(pct_change(d$current, d$prev$values),
              paste0("gg\u00fc. Vorjahr (", d$cur_year - 1, ")"))
  })

  output$last14_kpi_hist <- renderValueBox({
    d <- last14_data()
    n <- length(d$hist_years)
    if (n < 2)
      return(valueBox("\u2013", "gg\u00fc. \u00d8 Vorjahre (zu wenig Historie)",
                      icon = icon("minus"), color = "navy"))
    delta_box(pct_change(d$current, d$hist_mean),
              paste0("gg\u00fc. \u00d8 ", n, " Vorjahre (", min(d$hist_years), "\u2013",
                     max(d$hist_years), ")"))
  })

  output$last14_kpi_peak <- renderValueBox({
    d <- last14_data()
    i <- which.max(d$current)
    valueBox(
      fmt_int(d$current[i]),
      paste0("St\u00e4rkster Tag: ", WOCHENTAG_DE[as.POSIXlt(d$window[i])$wday + 1L],
             " ", format(d$window[i], "%d.%m.")),
      icon = icon("trophy"), color = "light-blue"
    )
  })

  # ---- Plot ----
  output$last14_plot <- renderPlotly({
    d <- last14_data()

    wday  <- as.POSIXlt(d$window)$wday
    x_lbl <- paste(WOCHENTAG_DE[wday + 1L], format(d$window, "%d.%m."))
    x     <- factor(x_lbl, levels = x_lbl)       # Kategorie-Achse, Index 0..13
    cur_dates <- format(d$window, "%d.%m.%Y")

    # Wochenenden dezent hinterlegen
    we_shapes <- lapply(which(wday %in% c(0, 6)) - 1L, function(i) list(
      type = "rect", xref = "x", yref = "paper", layer = "below",
      x0 = i - 0.5, x1 = i + 0.5, y0 = 0, y1 = 1,
      fillcolor = "rgba(148,163,184,0.12)", line = list(width = 0)
    ))

    fig <- plot_ly()

    # Graue Spanne + Ø der Vorjahre (erst ab 2 vollständigen Vorjahren sinnvoll)
    n_hist <- length(d$hist_years)
    if (n_hist >= 2) {
      yrs <- paste0(min(d$hist_years), "\u2013", max(d$hist_years))
      fig <- fig %>%
        add_trace(x = x, y = d$hist_max, type = "scatter", mode = "lines",
                  line = list(width = 0), hoverinfo = "skip",
                  showlegend = FALSE, legendgroup = "band") %>%
        add_trace(x = x, y = d$hist_min, type = "scatter", mode = "lines",
                  line = list(width = 0), fill = "tonexty",
                  fillcolor = "rgba(100,116,139,0.16)", legendgroup = "band",
                  name = paste0("Spanne Vorjahre (", yrs, ")"),
                  customdata = d$hist_max,
                  hovertemplate = "Spanne Vorjahre: %{y:,.0f} \u2013 %{customdata:,.0f}<extra></extra>") %>%
        add_trace(x = x, y = d$hist_mean, type = "scatter", mode = "lines",
                  line = list(color = "#64748B", width = 2, dash = "dash"),
                  name = paste0("\u00d8 ", n_hist, " Vorjahre"),
                  hovertemplate = "\u00d8 Vorjahre: %{y:,.0f}<extra></extra>")
    }

    # Vorjahr als Referenzlinie
    if (!is.null(d$prev)) {
      fig <- fig %>%
        add_trace(x = x, y = d$prev$values, type = "scatter", mode = "lines",
                  line = list(color = COL_PRIMARY, width = 2),
                  name = paste0(d$prev$year,
                                if (d$mode == "weekday") " (gleiche Wochentage)" else ""),
                  customdata = format(d$prev$dates, "%d.%m.%Y"),
                  hovertemplate = paste0(d$prev$year,
                                         ": %{y:,.0f} (%{customdata})<extra></extra>"))
    }

    # Aktuelles Jahr – kräftig, zuletzt gezeichnet (liegt oben)
    fig <- fig %>%
      add_trace(x = x, y = d$current, type = "scatter", mode = "lines+markers",
                line   = list(color = COL_HIGHLIGHT, width = 4),
                marker = list(color = COL_HIGHLIGHT, size = 9,
                              line = list(color = "#FFFFFF", width = 1.5)),
                name = as.character(d$cur_year),
                customdata = cur_dates,
                hovertemplate = paste0("<b>", d$cur_year,
                                       ": %{y:,.0f}</b> (%{customdata})<extra></extra>"))

    # Headline: die eine Botschaft fürs Management
    total <- sum(d$current, na.rm = TRUE)
    chg   <- pct_change(d$current, d$prev$values)
    headline <- paste0(
      "<b>", d$station, "</b>: ", fmt_int(total), " Radfahrende in den letzten 14 Tagen",
      if (!is.na(chg)) paste0(" \u00b7 <b>", fmt_pct(chg), "</b> gg\u00fc. Vorjahr") else ""
    )

    # Direktes Label am letzten Wert + Quellenzeile
    last_i <- max(which(!is.na(d$current)))
    annotations <- list(
      list(x = last_i - 1L, y = d$current[last_i], xref = "x", yref = "y",
           text = paste0("<b>", fmt_int(d$current[last_i]), "</b>"),
           showarrow = FALSE, xanchor = "left", xshift = 10,
           font = list(size = 13, color = "#1F2937")),
      list(x = 0, y = -0.2, xref = "paper", yref = "paper",
           xanchor = "left", yanchor = "top", showarrow = FALSE,
           font = list(size = 11, color = "#64748B"),
           text = paste0("Quelle: MobiData BW (Eco-Counter) \u00b7 Stand: ",
                         format(d$end_date, "%d.%m.%Y"), " \u00b7 ",
                         if (d$mode == "weekday")
                           "Vorjahre um 52 Wochen versetzt (gleiche Wochentage)"
                         else "Vorjahre kalendergleich",
                         " \u00b7 grau hinterlegt: Wochenende"))
    )

    fig %>%
      style_plot() %>%                      # Haus-Stil zuerst, eigene Angaben gewinnen
      plotly::layout(
        title = list(text = headline, x = 0.01, xanchor = "left",
                     y = 0.97, yref = "container", font = list(size = 18)),
        separators  = ",.",                 # deutsches Zahlenformat: 12.345
        shapes      = we_shapes,
        annotations = annotations,
        xaxis = list(title = "", type = "category", showgrid = FALSE,
                     range = c(-0.5, 13.9), fixedrange = TRUE),
        yaxis = list(title = "Radfahrende pro Tag", rangemode = "tozero",
                     tickformat = ",.0f", gridcolor = "#E5E7EB",
                     zeroline = FALSE, fixedrange = TRUE),
        hovermode = "x unified",
        legend = list(orientation = "h", x = 0, xanchor = "left",
                      y = 1.02, yanchor = "bottom",
                      bgcolor = "rgba(0,0,0,0)", font = list(size = 12)),
        margin = list(t = 100, b = 110, l = 70, r = 40)
      ) %>%
      plotly::config(displaylogo = FALSE,
                     modeBarButtonsToRemove = c("zoom2d", "pan2d", "select2d", "lasso2d",
                                                "zoomIn2d", "zoomOut2d", "autoScale2d",
                                                "resetScale2d", "hoverClosestCartesian",
                                                "hoverCompareCartesian", "toggleSpikelines"),
                     toImageButtonOptions = list(format = "png", filename = "letzte_14_tage",
                                                 width = 1400, height = 700, scale = 2))
  })

# ---- Pipeline-Status (Delta-History + Datenstand) ----
  job_status_data <- reactive({
    fetch_pipeline_status()
  }) |> bindCache(as.integer(Sys.time()) %/% 300L)
 
  output$job_status_table <- renderUI({
    job <- job_status_data()
    if (is.null(job) || (!is.null(job$error) && nchar(job$error) > 0)) {
      return(tags$div(
        tags$p("Kein Pipeline-Status verf\u00fcgbar (Fehler):"),
        tags$pre(if (is.null(job)) "job == NULL" else job$error)
      ))
    }
 
    ok         <- isTRUE(job$ok)
    status_col <- if (ok) "#2e7d32" else "#c62828"
    status_ico <- if (ok) icon("check-circle") else icon("times-circle")
    safe_val   <- function(x) if (is.null(x) || is.na(x) || x == "") "\u2014" else x
 
    # Klartext statt Statuscode: was bedeutet rot konkret?
    hint <- switch(job$status,
      "AKTUELL"        = "Pipeline l\u00e4uft, Daten sind frisch.",
      "KEIN LAUF"      = paste0("Seit ", job$write_age, " kein Schreibvorgang. ",
                                "Job eco_counter_mobidatabw_daily_load pr\u00fcfen."),
      "DATEN VERALTET" = paste0("Pipeline l\u00e4uft, liefert aber keine neuen Daten ",
                                "(Datenstand ", job$data_age, " alt). Quelle MobiData BW pr\u00fcfen."),
      "UNBEKANNT"      = "Status nicht ermittelbar \u2014 Delta-History unvollst\u00e4ndig.",
      ""
    )
 
    rows <- list(
      list("Pipeline",              safe_val(job$job_name)),
      list("Status",                tags$span(
                                      style = paste0("color:", status_col, "; font-weight:bold;"),
                                      status_ico, " ", job$status)),
      list("Letzter Schreibvorgang", paste0(safe_val(job$last_write), " (", job$write_age, ")")),
      list("Datenstand",            paste0(safe_val(job$max_date), " (", job$data_age, " alt)")),
      list("Zeilen in Tabelle",     safe_val(job$rows_total)),
      list("Z\u00e4hlstellen",      safe_val(job$counters)),
      list("Delta-Version",         paste0(safe_val(job$version), " (", safe_val(job$operation), ")")),
      list("Hinweis",               hint)
    )
 
    tbl_rows <- lapply(rows, function(r) {
      tags$tr(
        tags$td(style = "font-weight:bold; padding: 6px 16px 6px 8px; white-space:nowrap;", r[[1]]),
        tags$td(r[[2]])
      )
    })
    tags$table(style = "border-collapse: collapse;", do.call(tagList, tbl_rows))
  })

  # ---- Daten manuell aktualisieren (Cloud Run Job) ----
  refresh_tick  <- reactiveVal(0)
  refresh_state <- reactive({
    refresh_tick()
    invalidateLater(60 * 1000)      # jede Minute neu, nur solange der Tab sichtbar ist
    fetch_refresh_job_state()
  })

  output$refresh_panel <- renderUI({
    st <- refresh_state()
    if (!isTRUE(st$ok)) {
      return(tags$div(
        tags$p(style = "color:#c62828;", icon("triangle-exclamation"),
               " Status des Cloud-Run-Jobs nicht abrufbar:"),
        tags$pre(st$error)
      ))
    }

    fmt_ts <- function(t) if (is.na(t)) "\u2014" else
      format(t, "%d.%m.%Y %H:%M Uhr", tz = "Europe/Berlin")
    labels <- c(EXECUTION_SUCCEEDED = "erfolgreich",
                EXECUTION_FAILED    = "fehlgeschlagen",
                EXECUTION_RUNNING   = "l\u00e4uft",
                EXECUTION_PENDING   = "wartet auf Start",
                EXECUTION_CANCELLED = "abgebrochen")
    status_txt <- unname(labels[st$status])
    if (is.na(status_txt)) status_txt <- "\u2014"

    hint <- if (st$running) {
      "Aktualisierung l\u00e4uft gerade. Danach die Seite neu laden, um die neuen Daten zu sehen."
    } else if (!st$allowed) {
      paste0("N\u00e4chste Aktualisierung m\u00f6glich ab ", fmt_ts(st$next_allowed),
             " (h\u00f6chstens einmal alle ", REFRESH_COOLDOWN_H, " Stunden).")
    } else {
      "Startet den Ladejob f\u00fcr neue Z\u00e4hldaten. Dauert einige Minuten."
    }

    rows <- list(
      list("Letzter Lauf gestartet", fmt_ts(st$last_start)),
      list("Letzter Lauf beendet",   fmt_ts(st$last_end)),
      list("Ergebnis",               status_txt),
      list("Ausf\u00fchrung",        if (nzchar(st$execution)) st$execution else "\u2014"),
      list("Datenstand in der App",  paste0(
        if (is.na(data_max_date)) "\u2014" else format(data_max_date, "%d.%m.%Y"),
        " (geladen ", fmt_ts(data_loaded_at), ")"))
    )
    tbl <- tags$table(
      style = "border-collapse: collapse; margin-bottom: 12px;",
      do.call(tagList, lapply(rows, function(r) tags$tr(
        tags$td(style = "font-weight:bold; padding: 6px 16px 6px 8px; white-space:nowrap;", r[[1]]),
        tags$td(r[[2]])
      )))
    )

    btn <- actionButton("refresh_job_btn", "Daten jetzt aktualisieren",
                        icon = icon("rotate"), class = "btn-primary")
    if (!st$allowed) btn <- tagAppendAttributes(btn, disabled = NA)

    btn_check <- actionButton("snapshot_check_btn", "Neuen Snapshot pr\u00fcfen",
                              icon = icon("cloud-arrow-down"))

    tagList(tbl, btn, " ", btn_check,
            tags$p(style = "margin-top:10px; color:#64748B;", hint),
            tags$p(style = "color:#64748B;",
                   "\u201eNeuen Snapshot pr\u00fcfen\u201c holt einen fertigen Ladelauf sofort in die App, ",
                   "ohne den Job erneut zu starten."))
  })

  # Sofort in GCS nachsehen, ob der Job einen neueren Snapshot geschrieben hat
  observeEvent(input$snapshot_check_btn, {
    reloaded <- tryCatch(load_app_data(check_now = TRUE), error = function(e) e)
    stand <- if (is.na(data_max_date)) "\u2014" else format(data_max_date, "%d.%m.%Y")
    if (inherits(reloaded, "error")) {
      showNotification(paste("Pr\u00fcfung fehlgeschlagen:", conditionMessage(reloaded)),
                       type = "error", duration = 10)
    } else if (isTRUE(reloaded)) {
      showNotification(paste0("Neue Daten geladen (Datenstand ", stand, "). Seite wird neu geladen \u2026"),
                       type = "message", duration = 3)
      session$reload()          # damit Auswahllisten und alle Grafiken die neuen Daten zeigen
    } else {
      showNotification(paste0("Kein neuerer Snapshot vorhanden. Die App ist aktuell (Datenstand ",
                              stand, ")."), type = "message", duration = 8)
    }
  })

  observeEvent(input$refresh_job_btn, {
    showModal(modalDialog(
      title = "Daten aktualisieren?",
      paste0("Startet den Cloud-Run-Job \u201e", GCP_JOB, "\u201c. ",
             "Danach ist f\u00fcr ", REFRESH_COOLDOWN_H,
             " Stunden keine weitere manuelle Aktualisierung m\u00f6glich."),
      footer = tagList(
        modalButton("Abbrechen"),
        actionButton("refresh_job_confirm", "Jetzt starten", class = "btn-primary")
      ),
      easyClose = TRUE
    ))
  })

  observeEvent(input$refresh_job_confirm, {
    removeModal()
    res <- tryCatch(trigger_refresh_job(), error = function(e) e)
    if (inherits(res, "error")) {
      showNotification(paste("Start fehlgeschlagen:", conditionMessage(res)),
                       type = "error", duration = 12)
    } else {
      showNotification(
        paste0("Aktualisierung gestartet", if (nzchar(res)) paste0(" (", res, ")") else "",
               ". Neue Daten erscheinen nach Abschluss und Neuladen der Seite."),
        type = "message", duration = 12)
    }
    refresh_tick(refresh_tick() + 1)
  })


  # ---- Stationsvergleich ----
  output$station_compare_plot <- renderPlotly({
    req(data_ready())
    req(input$compare_daterange)
    df <- bike_counter[bike_counter$date >= input$compare_daterange[1] &
                         bike_counter$date <= input$compare_daterange[2], ]
    if (nrow(df) == 0)
      return(plotly_empty() %>% plotly::layout(title = "Keine Daten für den ausgewählten Zeitraum"))

    date_label <- paste0(format(input$compare_daterange[1], "%d.%m.%Y"), " – ",
                         format(input$compare_daterange[2], "%d.%m.%Y"))
    agg <- input$compare_aggregation

    if (agg == "total") {
      df_agg <- aggregate(counter ~ Standort, data = df, FUN = sum, na.rm = TRUE)
      df_agg <- df_agg[order(-df_agg$counter), ]
      df_agg$Standort <- factor(df_agg$Standort, levels = df_agg$Standort)
      fig <- plot_ly(data = df_agg, x = ~Standort, y = ~counter, type = "bar",
                     marker = list(color = COL_PRIMARY),
                     hovertemplate = "Standort: %{x}<br>Summe: %{y:,.0f}<extra></extra>") %>%
        plotly::layout(title = paste0("Stationsvergleich: ", date_label),
                       xaxis = list(title = "Standort", tickangle = -40),
                       yaxis = list(title = "Summe Radfahrende", separatethousands = TRUE))
    } else if (agg == "year") {
      df$yr <- as.character(df$year)
      df_agg <- aggregate(counter ~ Standort + yr, data = df, FUN = sum, na.rm = TRUE)
      fig <- plot_ly(data = df_agg, x = ~Standort, y = ~counter, color = ~yr, type = "bar",
                     hovertemplate = "Standort: %{x}<br>Summe: %{y:,.0f}<extra></extra>") %>%
        plotly::layout(barmode = "group",
                       title = paste0("Stationsvergleich nach Jahr: ", date_label),
                       xaxis = list(title = "Standort", tickangle = -40),
                       yaxis = list(title = "Summe Radfahrende", separatethousands = TRUE),
                       legend = list(title = list(text = "Jahr")))
    } else {
      df$period <- format(df$date, "%Y-%m")
      df_agg <- aggregate(counter ~ Standort + period, data = df, FUN = sum, na.rm = TRUE)
      df_agg <- df_agg[order(df_agg$period), ]
      fig <- plot_ly(data = df_agg, x = ~Standort, y = ~counter, color = ~period, type = "bar",
                     hovertemplate = "Standort: %{x}<br>Monat: %{legendgroup}<br>Summe: %{y:,.0f}<extra></extra>") %>%
        plotly::layout(barmode = "group",
                       title = paste0("Stationsvergleich nach Monat: ", date_label),
                       xaxis = list(title = "Standort", tickangle = -40),
                       yaxis = list(title = "Summe Radfahrende", separatethousands = TRUE),
                       legend = list(title = list(text = "Monat")))
    }
    style_plot(fig)
  })
}