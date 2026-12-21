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

  # ---- Last 14 Days ----
    # ---- Last 14 Days ----
  output$last14_plot <- renderPlotly({
    req(data_ready())
    req(input$last14_station)
    df_station <- get_standort(input$last14_station)
    if (nrow(df_station) == 0) {
      return(plotly_empty() %>% plotly::layout(title = "Keine Daten f\u00fcr diesen Standort"))
    }

    daily_all <- aggregate(counter ~ year + date + day_of_year,
                           data = df_station, FUN = sum, na.rm = TRUE)
    max_date_all <- max(daily_all$date, na.rm = TRUE)
    current_year <- as.character(lubridate::year(max_date_all))
    window_dates <- seq(max_date_all - 13L, max_date_all, by = "day")
    window_md    <- format(window_dates, "%m-%d")

    years <- sort(unique(daily_all$year), decreasing = TRUE)
    if (length(years) == 0) return(NULL)

    plot_list <- list()
    for (y in years) {
      yr_data <- daily_all[daily_all$year == y, ]
      if (nrow(yr_data) == 0) next
      yr_data$md <- format(yr_data$date, "%m-%d")
      win_y <- yr_data[yr_data$md %in% window_md, ]
      if (nrow(win_y) == 0) next
      win_y$day_index <- match(win_y$md, window_md)
      win_y <- win_y[!is.na(win_y$day_index), ]
      if (nrow(win_y) > 0) {
        plot_list[[as.character(y)]] <- win_y[order(win_y$day_index), ]
      }
    }
    if (length(plot_list) == 0) return(NULL)

    # Sortierung: Vorjahre zuerst zeichnen, aktuelles Jahr zuletzt (liegt dann optisch oben)
    other_years <- sort(setdiff(names(plot_list), current_year))
    draw_order  <- c(other_years, intersect(current_year, names(plot_list)))

    # Dezente Farbpalette f\u00fcr die Vorjahre (ohne Orange, damit das aktuelle Jahr raussticht)
    other_cols <- grDevices::colorRampPalette(
      c("#94A3B8", "#64748B", "#3B82F6", "#0EA5E9", "#10B981", "#8B5CF6")
    )(max(length(other_years), 1))
    names(other_cols) <- other_years

    x_labels <- format(window_dates, "%d.%m.")

    fig <- plot_ly()
    for (yr in draw_order) {
      d <- plot_list[[yr]]
      d$date_fmt <- format(d$date, "%d.%m.%Y")
      is_curr <- (yr == current_year)

      fig <- add_trace(
        fig,
        data = d,
        x = ~day_index,
        y = ~counter,
        type = "scatter",
        mode = "lines+markers",
        name = if (is_curr) paste0(yr, " (aktuell)") else yr,
        text = ~date_fmt,
        line = list(
          color = if (is_curr) COL_HIGHLIGHT else other_cols[[yr]],
          width = if (is_curr) 4.5 else 1.8
        ),
        marker = list(
          color = if (is_curr) COL_HIGHLIGHT else other_cols[[yr]],
          size  = if (is_curr) 10 else 6,
          line  = if (is_curr) list(color = "#FFFFFF", width = 1.5) else list(width = 0)
        ),
        opacity = if (is_curr) 1.0 else 0.55,
        hovertemplate = "%{y:,.0f} Radfahrende (%{text})<extra>%{fullData.name}</extra>"
      )
    }

    fig %>%
      plotly::layout(
        title = paste("Letzte verf\u00fcgbare 14 Tage -", input$last14_station),
        xaxis = list(
          title    = "Datum im 14-Tage-Fenster (Bezug: aktuelles Jahr)",
          tickmode = "array",
          tickvals = 1:14,
          ticktext = x_labels,
          range    = c(0.6, 14.4)
        ),
        yaxis = list(
          title = "Summe Radfahrende pro Tag",
          separatethousands = TRUE,
          rangemode = "tozero"
        ),
        hovermode = "x unified",
        legend = list(
          title       = list(text = "Jahr"),
          orientation = "v",
          x = 0.01, y = 0.99,
          bgcolor     = "rgba(255,255,255,0.85)",
          bordercolor = "#D6DBE1",
          borderwidth = 1
        )
      ) %>%
      style_plot()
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