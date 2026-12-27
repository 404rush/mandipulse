#' Mandi Pulse dashboard
#'
#' A Shiny app with five pages:
#'
#' * **This week**: per-crop summary, markets outside their normal range,
#'   markets likely to follow a shock, and a diagram of which markets lead
#'   which.
#' * **Market explorer**: one market's recent prices against its normal
#'   range, with forecasts for the coming weeks.
#' * **All India**: every reporting market by state, with the ones on watch
#'   or alert in the last two weeks.
#' * **Forecasts**: every market's forecasts and how accurate the model has
#'   been on data it was not tuned on.
#' * **About**: method, data sources, credits and links to the bulletin
#'   and the Telegram channel.
#'
#' It reads the weekly analysis tables from [mp_data_source()], which by
#' default is the project's GitHub repository, so a deployed copy stays up
#' to date without being redeployed.
#'
#' @param source,ttl Passed to [mp_load_dashboard()].
#' @return A Shiny app object. `mp_run_app()` runs it.
#' @export
mp_app <- function(source = mp_data_source(), ttl = 3600) {
  rlang::check_installed(c("shiny", "bslib", "ggplot2"))
  shiny::addResourcePath("mp-www", system.file("app", "www", package = "mandipulse"))
  shiny::shinyApp(mp_app_ui(), mp_app_server(source, ttl))
}

#' @rdname mp_app
#' @param ... Passed to [shiny::runApp()], such as `port`.
#' @export
mp_run_app <- function(source = mp_data_source(), ...) {
  shiny::runApp(mp_app(source), ...)
}

#' @rdname mp_app
#' @export
mp_app_ui <- function() {
  theme <- bslib::bs_theme(version = 5, bootswatch = "cosmo", primary = "#257de0",
                           base_font = bslib::font_collection("system-ui", "-apple-system",
                                                              "Segoe UI", "Roboto", "sans-serif"))
  card <- function(title, ...) bslib::card(bslib::card_header(title), ...)

  bslib::page_navbar(
    title = "Mandi Pulse",
    theme = theme,
    fillable = FALSE,
    header = shiny::tags$head(shiny::tags$style(shiny::HTML(
      ".mp-muted{color:#666;font-size:.9rem}.mp-signal-alert{color:#b42318;font-weight:600}
       .mp-signal-watch{color:#a8521f;font-weight:600}"
    ))),
    bslib::nav_panel(
      "This week",
      shiny::uiOutput("as_of"),
      shiny::uiOutput("crop_boxes"),
      card("Markets outside their normal range",
           shiny::p(class = "mp-muted", mp_alert_meaning()),
           shiny::uiOutput("flagged")),
      card("Ripple watch: markets that may move next", shiny::uiOutput("ripple")),
      card(
        "Who leads whom",
        shiny::radioButtons("net_commodity", NULL, c("Onion", "Tomato", "Potato"), inline = TRUE),
        shiny::checkboxInput("net_stable", "Only links that hold in at least two-thirds of 6-year windows since 2008",
                             TRUE),
        shiny::plotOutput("network", height = "auto")
      )
    ),
    bslib::nav_panel(
      "Market explorer",
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          shiny::selectInput("commodity", "Crop", c("Onion", "Tomato", "Potato")),
          shiny::selectInput("market", "Market", character()),
          shiny::sliderInput("weeks", "Weeks of history", min = 26, max = 110, value = 104, step = 13),
          shiny::uiOutput("market_links")
        ),
        card("Price against its normal range", shiny::plotOutput("market_plot", height = "420px")),
        bslib::layout_columns(
          card("Latest reading", shiny::tableOutput("market_latest")),
          card("Forecast", shiny::tableOutput("market_forecast"))
        )
      )
    ),
    bslib::nav_panel(
      "All India",
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          shiny::selectInput("india_commodity", "Crop", c("Onion", "Tomato", "Potato")),
          shiny::selectInput("india_state", "State", "All states"),
          shiny::checkboxInput("india_flagged", "Only markets on watch or alert", TRUE),
          shiny::uiOutput("india_note")
        ),
        card("Map", shiny::plotOutput("india_map", height = "620px")),
        card("By state", shiny::tableOutput("india_states")),
        card("Markets", shiny::tableOutput("india_markets"))
      )
    ),
    bslib::nav_panel(
      "Forecasts",
      card("Next four weeks", shiny::uiOutput("forecast_note"), shiny::tableOutput("forecast_table")),
      card("How accurate are the forecasts?",
           shiny::p(class = "mp-muted",
                    "Errors on 2019 to 2025, data that was not used to choose the model. Every",
                    "forecast was made with only the data available at the time."),
           shiny::tableOutput("accuracy"))
    ),
    bslib::nav_panel(
      "Accuracy",
      card("Are the 80% ranges right?",
           shiny::p(class = "mp-muted",
                    "Backtest forecasts from 2019 on, made with only the data of their time. A",
                    "good 80% range holds about 80% of outcomes, with misses split evenly below",
                    "and above. Crisis weeks are those inside a documented price crisis."),
           shiny::radioButtons("acc_crop", NULL, c("All", "Onion", "Tomato", "Potato"), inline = TRUE),
           shiny::tableOutput("acc_calibration")),
      card("Accuracy by market",
           shiny::radioButtons("acc_h", "Weeks ahead", 1:4, selected = 2, inline = TRUE),
           shiny::tableOutput("acc_markets")),
      card("Since the rules were frozen",
           shiny::p(class = "mp-muted",
                    sprintf(paste("On %s the alert thresholds, seasonal norm and forecast model were",
                                  "frozen. Forecasts published after that could not have shaped the",
                                  "rules, so this is the cleanest test. The backtest columns show 2019",
                                  "onwards for comparison."), format(mp_frozen_on(), "%d %B %Y"))),
           shiny::tableOutput("acc_freeze")),
      card("Price rises nobody picked",
           shiny::p(class = "mp-muted",
                    "Spikes found by a fixed rule: a price at least 30% higher than four weeks",
                    "earlier and at least 30% above the usual price for that month in the three",
                    "years before. Rises inside the 9 documented crises are left out, because",
                    "those were used to set the thresholds. Caught: a watch or alert from four",
                    "weeks before the rise starts to four weeks after."),
           shiny::tableOutput("acc_objective")),
      card("Live record: every published forecast",
           shiny::p(class = "mp-muted",
                    "Each forecast is logged when it is published and never changed. Once its",
                    "week has a real price, it is scored here against what happened and",
                    "against \"no change\"."),
           shiny::tableOutput("acc_live"),
           shiny::selectInput("acc_market", "Market", "All markets"),
           shiny::tableOutput("acc_record"))
    ),
    bslib::nav_panel(
      "Net price",
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          width = 300,
          shiny::selectInput("np_crop", "Crop", c("Onion", "Tomato", "Potato")),
          shiny::selectizeInput("np_from", "Your nearest mandi", choices = NULL),
          shiny::sliderInput("np_km", "Furthest mandi (km, straight line)", 25, 1000, 300, step = 25),
          shiny::numericInput("np_transport", "Transport (\u20b9 per quintal per 100 km)", 0, min = 0),
          shiny::numericInput("np_commission", "Commission (%)", 0, min = 0, max = 50, step = 0.5),
          shiny::numericInput("np_fees", "Market fees and other charges (%)", 0, min = 0, max = 50, step = 0.5),
          shiny::numericInput("np_loss", "Weight lost on the way (%)", 0, min = 0, max = 50, step = 0.5),
          shiny::radioButtons("np_h", "Forecast for panel mandis", c("2 weeks" = 2, "3 weeks" = 3, "4 weeks" = 4),
                              inline = TRUE)
        ),
        card("What you would keep per quintal", shiny::uiOutput("np_note"), shiny::tableOutput("np_table"))
      )
    ),
    bslib::nav_panel(
      "About",
      card(
        "How it works",
        shiny::p("Daily wholesale prices from Agmarknet (via data.gov.in) are combined with",
                 "two decades of history from CEDA, Ashoka University, for a panel of major",
                 "producing and consuming markets. Each week, each market's price is compared",
                 "with what is normal for that time of year: its seasonal pattern plus its",
                 "level over the past year. A market is on watch at 1.5 robust standard",
                 "deviations from normal and on alert at 2.25, both also needing a 15% gap."),
        shiny::p("Spillovers come from Granger tests on weekly price changes since 2008.",
                 "Forecasts average 'no change' with a model that expects prices to drift back",
                 "toward normal and follows the market that usually leads this one. One week",
                 "ahead the forecast is, in effect, 'no change'; its value is at 2 to 4 weeks."),
        shiny::p("Markets outside the panel with only a year or two of reports borrow the",
                 "seasonal pattern of long-history markets of the same crop in their state",
                 "('borrowed' norm). Their readings are always low confidence."),
        shiny::p(shiny::strong("Wholesale, not farm-gate."), "These are modal wholesale prices",
                 "at each mandi. A farmer gets less, after transport, commission, market fees",
                 "and grading; MandiPulse does not estimate those costs. Arrival volumes come",
                 "only from CEDA's archive, so they lag months behind prices."),
        shiny::p(shiny::a("Weekly bulletin", href = "https://404rush.github.io/mandipulse/",
                          target = "_blank"), " | ",
                 shiny::a("Alerts on Telegram", href = "https://t.me/mandipulseupdates",
                          target = "_blank"), " | ",
                 shiny::a("Code and full method on GitHub", href = "https://github.com/404rush/mandipulse",
                          target = "_blank")),
        shiny::p(class = "mp-muted", "Built by Arush Giri. Not financial or trading advice.")
      ),
      card(
        "Data and credits",
        shiny::p("Agmarknet, Directorate of Marketing and Inspection, Ministry of Agriculture",
                 "and Farmers Welfare, via the Open Government Data Platform India",
                 "(Government Open Data License, India)."),
        shiny::p("\u201cCEDA Agri Market Data (CEDA-AMD)\u201d. Centre for Economic Data & Analysis,",
                 "Ashoka University, https://ceda.ashoka.edu.in/agmarknet. CEDA does not endorse",
                 "this analysis."),
        shiny::img(src = "mp-www/ceda-logo-wide.png", alt = "CEDA logo", style = "width:220px"),
        shiny::uiOutput("data_info"),
        shiny::div(shiny::actionButton("reload", "Reload data", class = "btn-sm btn-outline-primary mt-2",
                                       style = "width:auto"))
      )
    ),
    bslib::nav_spacer(),
    bslib::nav_item(shiny::a("Telegram alerts", href = "https://t.me/mandipulseupdates", target = "_blank")),
    bslib::nav_item(shiny::a("GitHub", href = "https://github.com/404rush/mandipulse", target = "_blank"))
  )
}

#' @rdname mp_app
#' @export
mp_app_server <- function(source = mp_data_source(), ttl = 3600) {
  function(input, output, session) {
    reload <- shiny::reactiveVal(0)
    shiny::observeEvent(input$reload, reload(reload() + 1))
    d <- shiny::reactive({
      # "Reload data" fetches fresh files, but at most once a minute for
      # everyone, so repeated clicks can't hammer the data host.
      force_reload <- reload() > 0
      mp_load_dashboard(source, ttl = if (force_reload) min(ttl, 60) else ttl)
    })
    logo <- system.file("app", "www", "ceda-logo.png", package = "mandipulse")
    caption <- paste("Data: Agmarknet via data.gov.in (GODL-India) and CEDA, Ashoka University",
                     "(CEDA Agri Market Data).")
    name_of <- function(id) {
      p <- d()$panel
      nm <- p$live_market[match(id, p$series_id)]
      ifelse(is.na(nm), id, nm)
    }
    policy <- mp_policy_events()
    pct <- function(x) ifelse(is.na(x), "", sprintf("%+.0f%%", 100 * x))
    rs <- function(x) ifelse(is.na(x), "", sprintf("\u20b9%.1f", x / 100))

    # ---- This week ---------------------------------------------------------
    output$as_of <- shiny::renderUI({
      shiny::p(class = "mp-muted mt-3",
               paste0("Latest data: week of ", format(d()$as_of, "%d %B %Y"), "."))
    })

    output$crop_boxes <- shiny::renderUI({
      b <- d()$breadth
      if (nrow(b) == 0) return(shiny::p(class = "mp-muted", "Crop summaries are not available right now."))
      boxes <- lapply(seq_len(nrow(b)), function(i) {
        r <- b[i, ]
        value <- if (r$current == 0) "No current readings" else
          paste0(pct(r$median_pct_vs_norm), " vs normal")
        detail <- paste0(r$current, " of ", r$markets, " markets reporting; ",
                         r$alerts, " on alert, ", r$watches, " on watch",
                         if (r$low_confidence > 0) paste0("; ", r$low_confidence, " low confidence") else "")
        bslib::value_box(title = r$commodity, value = value, shiny::p(detail),
                         theme = if (r$alerts > 0) "danger" else if (r$watches > 0) "warning" else "light")
      })
      do.call(bslib::layout_columns, c(boxes, list(col_widths = 4)))
    })

    output$flagged <- shiny::renderUI({
      a <- mp_api_alerts(d())$alerts
      if (nrow(a) == 0) return(shiny::p("No market is outside its normal range this week."))
      shiny::tagList(lapply(seq_len(nrow(a)), function(i) {
        r <- a[i, ]
        weeks <- if (isTRUE(r$weeks_running > 1)) paste(r$weeks_running, "weeks running") else
          "first week"
        # One string: separate tags would put spaces before the punctuation.
        esc <- htmltools::htmlEscape
        shiny::p(shiny::HTML(paste0(
          '<span class="mp-signal-', esc(r$signal), '">', esc(tools::toTitleCase(r$signal)),
          "</span> <strong>", esc(r$name), " ", esc(tolower(r$commodity)), "</strong>: price ",
          if (r$direction %in% "crash") "far below" else "far above", " normal. ",
          sprintf("\u20b9%.1f/kg against a normal \u20b9%.1f (%+.0f%%), ",
                  r$price_rs_kg, r$normal_rs_kg, r$pct_vs_normal),
          weeks, ", ", esc(r$confidence), " confidence."
        )))
      }))
    })

    output$ripple <- shiny::renderUI({
      r <- d()$ripple
      if (nrow(r) == 0) {
        return(shiny::p("No market that usually leads others is on watch or alert this week."))
      }
      shiny::tagList(lapply(unique(r$source), function(src) {
        x <- r[r$source == src, ]
        esc <- htmltools::htmlEscape
        shiny::p(shiny::HTML(paste0(
          "<strong>", esc(name_of(src)), " ", esc(tolower(x$commodity[1])), "</strong> is on ",
          esc(x$source_signal[1]), ". Usually followed by: ",
          paste0(esc(name_of(x$follower)), " (", round(100 * x$pass_through),
                 "% of a move within a month; now ", pct(x$follower_pct_vs_norm),
                 " vs normal)", collapse = ", "), "."
        )))
      }))
    })

    # On a phone the legend goes under the diagram, so the market names fit.
    narrow <- shiny::reactive({
      w <- session$clientData$output_network_width
      !is.null(w) && w < 640
    })
    output$network <- shiny::renderPlot({
      sp <- d()$spillovers
      st <- d()$stability
      if (isTRUE(input$net_stable) && nrow(st) > 0) sp <- mp_stable_spillovers(sp, st)
      mp_plot_network(d()$panel, sp, d()$latest, input$net_commodity,
                      legend = if (narrow()) "bottom" else "right")
    }, res = 96, height = function() if (narrow()) 560 else 380)

    # ---- Market explorer -----------------------------------------------------
    shiny::observeEvent(list(input$commodity, d()), {
      shiny::req(input$commodity)
      p <- d()$panel
      ids <- p$series_id[p$commodity == input$commodity]
      shiny::updateSelectInput(session, "market",
                               choices = stats::setNames(ids, paste0(name_of(ids), " (", p$role[match(ids, p$series_id)], ")")))
    })

    output$market_plot <- shiny::renderPlot({
      shiny::req(input$market)
      plot <- mp_plot_shocks(d()$recent, d()$panel, input$commodity, weeks = input$weeks,
                             series = input$market, forecasts = d()$forecasts, caption = caption,
                             events = policy)
      shiny::validate(shiny::need(!is.null(plot), "No price history for this market yet."))
      mp_draw_with_logo(plot, logo, max_width = 1.3)
    }, res = 96)

    output$market_latest <- shiny::renderTable({
      shiny::req(input$market)
      l <- mp_api_latest(d())
      l <- l[l$market == input$market, ]
      shiny::validate(shiny::need(nrow(l) == 1, "No reading yet."))
      data.frame(
        ` ` = c("Week of", "Price per kg", "Normal for this time of year", "Difference",
                "z-score", "Signal", "Confidence", "Weeks since last report"),
        Value = c(format(as.Date(l$week), "%d %b %Y"), sprintf("\u20b9%.1f", l$price_rs_kg), sprintf("\u20b9%.1f", l$normal_rs_kg),
                  sprintf("%+.0f%%", l$pct_vs_normal), l$z,
                  ifelse(is.na(l$direction), l$signal, paste(l$signal, l$direction)),
                  l$confidence, l$weeks_since_data),
        check.names = FALSE
      )
    })

    output$market_forecast <- shiny::renderTable({
      shiny::req(input$market)
      f <- mp_api_forecast(d(), input$market)
      shiny::validate(shiny::need(nrow(f) > 0, "No forecast: this market has not reported in the last two weeks."))
      data.frame(
        `Week of` = format(as.Date(f$target_week), "%d %b %Y"),
        `Forecast per kg` = sprintf("\u20b9%.1f", f$forecast_rs_kg),
        `80% range` = sprintf("\u20b9%.1f to \u20b9%.1f", f$low_rs_kg, f$high_rs_kg),
        `Why` = f$why,
        check.names = FALSE
      )
    })

    output$market_links <- shiny::renderUI({
      shiny::req(input$market)
      ld <- mp_api_leaders(d())
      leads <- ld[ld$leader == input$market, ]
      follows <- ld[ld$follower == input$market, ]
      shiny::div(
        class = "mp-muted",
        if (nrow(follows) > 0) shiny::p("Usually follows: ", paste(name_of(follows$leader), collapse = ", ")),
        if (nrow(leads) > 0) shiny::p("Usually leads: ", paste(name_of(leads$follower), collapse = ", "))
      )
    })

    # ---- Forecasts -----------------------------------------------------------
    output$forecast_table <- shiny::renderTable({
      f <- d()$forecasts
      shiny::validate(shiny::need(nrow(f) > 0, "No market has reported in the last two weeks."))
      ids <- unique(f$series_id)
      cell <- function(h, id) {
        x <- f[f$series_id == id & f$h == h, ]
        if (nrow(x) == 0) return("")
        paste0(rs(x$forecast), " (", rs(x$lo), " to ", rs(x$hi), ")")
      }
      p <- d()$panel
      out <- data.frame(
        Crop = p$commodity[match(ids, p$series_id)],
        Market = name_of(ids),
        `In 1 week` = vapply(ids, function(i) cell(1, i), ""),
        `In 2 weeks` = vapply(ids, function(i) cell(2, i), ""),
        `In 4 weeks` = vapply(ids, function(i) cell(4, i), ""),
        check.names = FALSE
      )
      out[order(out$Crop, out$Market), ]
    })

    output$forecast_note <- shiny::renderUI({
      f <- d()$forecasts
      if (any(!is.na(f$note) & nzchar(f$note))) {
        shiny::p(class = "mp-muted",
                 "Some forecasts use only the seasonal pattern, because the main model needs",
                 "13 reported weeks in the past year and the live feed is still building up",
                 "after a gap in the historical data.")
      }
    })

    output$accuracy <- shiny::renderTable({
      a <- d()$accuracy
      b <- a[a$model == "blend", ]
      n <- a[a$model == "naive", ][match(b$h, a$h[a$model == "naive"]), ]
      shiny::validate(shiny::need(nrow(b) > 0, "No accuracy figures yet."))
      data.frame(
        `Weeks ahead` = b$h,
        `Typical error` = sprintf("%.1f%%", 100 * b$mape),
        `"No change" error` = sprintf("%.1f%%", 100 * n$mape),
        `In 80% range` = sprintf("%.0f%%", 100 * b$coverage),
        check.names = FALSE
      )
    })

    india_crop <- shiny::reactive(input$india_commodity %||% "Onion")
    india <- shiny::reactive({
      x <- d()$india
      x[x$commodity %in% india_crop(), ]
    })

    shiny::observe({
      states <- sort(unique(stats::na.omit(india()$state)))
      keep <- shiny::isolate(input$india_state)
      shiny::updateSelectInput(session, "india_state", choices = c("All states", states),
                               selected = if (isTRUE(keep %in% states)) keep else "All states")
    })

    output$india_note <- shiny::renderUI({
      x <- india()
      ok <- sum(x$status %in% "ok")
      shiny::p(class = "mp-muted mt-2",
               sprintf("%d markets reported a new %s price in the last five weeks. %d have a seasonal",
                       nrow(x), tolower(india_crop()), ok),
               "norm, their own or one borrowed from long-history markets of the same crop in",
               "their state. Every market reporting to Agmarknet is included, not just the panel.",
               "'Data' grades each market's reporting over the last year: A (regular, rarely",
               "repeated), B or C (often missing or repeated).", mp_alert_meaning())
    })

    output$india_map <- shiny::renderPlot({
      p <- mp_plot_india(d()$india, india_crop())
      shiny::validate(shiny::need(!is.null(p), "No located market with a current reading."))
      p
    }, res = 96)

    output$india_states <- shiny::renderTable({
      st <- d()$india_states
      st <- st[st$commodity %in% india_crop(), ]
      shiny::validate(shiny::need(nrow(st) > 0,
        "No market has enough history yet. Run the ogd-backfill workflow to build it."))
      data.frame(
        State = st$state,
        Markets = st$markets,
        `Alerts up` = st$alerts_up,
        `Alerts down` = st$alerts_down,
        `Watches up` = st$watches_up,
        `Watches down` = st$watches_down,
        `Median vs normal` = pct(st$median_pct_vs_norm),
        check.names = FALSE
      )
    })

    output$india_markets <- shiny::renderTable({
      x <- india()
      x <- x[x$status %in% "ok", ]
      state <- input$india_state %||% "All states"
      if (!state %in% c("", "All states")) x <- x[x$state %in% state, ]
      # A signal counts as current only if the market reported in the last
      # two weeks, as in the state table and the bulletin.
      if (isTRUE(input$india_flagged)) {
        x <- x[x$signal %in% c("watch", "alert") & x$weeks_since_data <= 2, ]
      }
      shiny::validate(shiny::need(nrow(x) > 0, "No markets match."))
      x <- utils::head(x, 200)
      data.frame(
        Market = x$market,
        District = x$district,
        State = x$state,
        Week = format(x$week, "%d %b"),
        `Price (per kg)` = rs(x$value),
        `Normal` = rs(x$norm_value),
        `vs normal` = pct(x$pct_vs_norm),
        Signal = ifelse(is.na(x$signal), "", x$signal),
        Norm = if ("norm_source" %in% names(x)) {
          ifelse(x$norm_source %in% "pooled", "borrowed", "own")
        } else rep("own", nrow(x)),
        Data = ifelse(is.na(x$quality_grade), "", x$quality_grade),
        check.names = FALSE
      )
    })

    # ---- Accuracy ----------------------------------------------------------
    share <- function(x) ifelse(is.na(x), "", sprintf("%.0f%%", 100 * x))
    err <- function(x) ifelse(is.na(x), "", sprintf("%.1f%%", 100 * x))

    output$acc_calibration <- shiny::renderTable({
      cal <- d()$calibration
      cal <- cal[cal$commodity %in% (input$acc_crop %||% "All"), ]
      shiny::validate(shiny::need(nrow(cal) > 0, "No calibration figures yet."))
      cal <- cal[order(cal$h, match(cal$weeks, c("All", "Ordinary", "Crisis"))), ]
      data.frame(`Weeks ahead` = cal$h, Weeks = cal$weeks, Forecasts = cal$n,
                 `Typical error` = err(cal$mape), `In 80% range` = share(cal$coverage),
                 `Below range` = share(cal$below), `Above range` = share(cal$above),
                 check.names = FALSE)
    })

    output$acc_markets <- shiny::renderTable({
      a <- d()$accuracy_by_market
      a <- a[a$model %in% "blend" & a$h %in% as.integer(input$acc_h %||% 2), ]
      shiny::validate(shiny::need(nrow(a) > 0, "No market figures yet."))
      a <- a[order(a$mape), ]
      data.frame(Market = name_of(a$series_id), Crop = tools::toTitleCase(sub("_.*", "", a$series_id)),
                 Forecasts = a$n, `Typical error` = err(a$mape),
                 `Better than "no change" by` = err(a$skill), `In 80% range` = share(a$coverage),
                 check.names = FALSE)
    })

    output$acc_freeze <- shiny::renderTable({
      f <- d()$since_freeze
      shiny::validate(shiny::need(nrow(f) > 0, "Starts with the first weekly run after the freeze."))
      data.frame(`Weeks ahead` = ifelse(is.na(f$h), "All", f$h), Scored = f$n_scored,
                 Waiting = f$n_waiting, `Typical error` = err(f$mape),
                 `"No change" error` = err(f$mape_naive), `In 80% range` = share(f$coverage),
                 `Backtest error` = err(f$backtest_mape), `Backtest in range` = share(f$backtest_coverage),
                 check.names = FALSE)
    })

    output$acc_objective <- shiny::renderTable({
      o <- d()$objective
      o <- o[o$definition %in% "spikes" & o$set %in% "outside known crises", ]
      shiny::validate(shiny::need(nrow(o) > 0, "Not computed yet."))
      per <- c("2008-2018", "2019 to freeze", "after freeze", "all periods")
      rows <- lapply(per, function(p) {
        w <- o[o$period == p & o$level == "watch", ]
        a <- o[o$period == p & o$level == "alert", ]
        if (nrow(w) == 0) return(NULL)
        data.frame(Period = p, Spikes = w$scored, `Caught at watch` = share(w$caught),
                   `Caught at alert` = share(a$caught), check.names = FALSE)
      })
      do.call(rbind, rows)
    })

    output$acc_live <- shiny::renderTable({
      l <- d()$live_accuracy
      shiny::validate(shiny::need(nrow(l) > 0, "The live record starts with the first logged week."))
      data.frame(`Weeks ahead` = l$h, Logged = l$logged, Scored = l$scored,
                 `Typical error` = err(l$mape), `"No change" error` = err(l$mape_naive),
                 `In 80% range` = share(l$coverage), check.names = FALSE)
    })

    shiny::observe({
      ids <- sort(unique(d()$record$series_id))
      shiny::updateSelectInput(session, "acc_market",
                               choices = c("All markets" = "All markets", stats::setNames(ids, name_of(ids))))
    })

    output$acc_record <- shiny::renderTable({
      r <- d()$record
      if (!identical(input$acc_market %||% "All markets", "All markets")) {
        r <- r[r$series_id %in% input$acc_market, ]
      }
      shiny::validate(shiny::need(nrow(r) > 0, "No logged forecasts yet."))
      r <- utils::head(r[order(r$target_week, decreasing = TRUE), ], 60)
      data.frame(`Week` = format(r$target_week, "%d %b %Y"), Market = name_of(r$series_id),
                 `Weeks ahead` = r$h, Forecast = rs(r$forecast),
                 `80% range` = paste(rs(r$lo), "to", rs(r$hi)), Actual = rs(r$actual),
                 Error = err(r$error), `In range` = ifelse(is.na(r$in_range), "", ifelse(r$in_range, "yes", "no")),
                 `"No change" error` = err(r$naive_error), Status = r$status, check.names = FALSE)
    }, caption = "Prices per kg. Newest 60 forecasts.")

    # ---- Net price ---------------------------------------------------------
    np_markets <- shiny::reactive({
      x <- d()$india
      x[x$commodity %in% (input$np_crop %||% "Onion") & !is.na(x$lat), ]
    })
    shiny::observe({
      x <- np_markets()
      x <- x[order(x$state, x$market), ]
      choices <- if (nrow(x) == 0) character() else
        stats::setNames(x$series_id, paste0(x$market, ", ", x$district, ", ", x$state))
      shiny::updateSelectizeInput(session, "np_from", choices = choices, server = TRUE,
                                  selected = shiny::isolate(input$np_from))
    })

    np_result <- shiny::reactive({
      shiny::req(input$np_from)
      x <- np_markets()
      shiny::validate(shiny::need(input$np_from %in% x$series_id, "Choose your nearest mandi."))
      costs <- tryCatch(
        mp_net_costs(transport = input$np_transport %||% 0, commission = (input$np_commission %||% 0) / 100,
                     fees = (input$np_fees %||% 0) / 100, loss = (input$np_loss %||% 0) / 100),
        error = function(e) NULL)
      shiny::validate(shiny::need(!is.null(costs), "Costs must be zero or more, and the percentages under 100."))
      mp_net_prices(x, input$np_from, input$np_crop %||% "Onion", costs = costs,
                    max_km = input$np_km %||% 300, forecasts = d()$forecasts, panel = d()$panel,
                    h = as.integer(input$np_h %||% 2))
    })

    output$np_note <- shiny::renderUI({
      shiny::p(class = "mp-muted",
               "Latest modal wholesale price at each mandi with a report in the last two weeks,",
               "less the costs you enter (all start at zero; MandiPulse does not know them).",
               "Distances are straight lines between district points, so roads are longer.",
               "Modal prices mix grades: a higher price elsewhere may be for better produce.",
               "Forecast ranges exist only for the 13 panel mandis.")
    })

    output$np_table <- shiny::renderTable({
      r <- np_result()
      shiny::validate(shiny::need(nrow(r) > 0, "No mandi with a recent price within that distance."))
      r <- utils::head(r, 40)
      q <- function(x) ifelse(is.na(x), "", formatC(round(x), format = "d", big.mark = ","))
      signed <- function(x) ifelse(is.na(x), "", sprintf("%+d", round(x)))
      out <- data.frame(r$market, r$district, r$state, r$km, q(r$price),
                        q(r$transport + r$charges + r$lost), q(r$net), signed(r$net_vs_from),
                        format(r$week, "%d %b"),
                        ifelse(is.na(r$net_lo), "", paste(q(r$net_lo), "to", q(r$net_hi))))
      names(out) <- c("Mandi", "District", "State", "Km", "Price (\u20b9/qtl)", "Costs (\u20b9/qtl)",
                      "You keep (\u20b9/qtl)", "vs your mandi", "Price week", "Forecast, you keep")
      out
    })

    output$data_info <- shiny::renderUI({
      shiny::p(class = "mp-muted mt-3",
               "Data source: ", d()$source, shiny::br(),
               "Loaded: ", format(d()$loaded_at, "%d %b %Y %H:%M UTC", tz = "UTC"))
    })
  }
}
