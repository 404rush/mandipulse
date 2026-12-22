test_that("the dashboard UI builds", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  ui <- mp_app_ui()
  html <- as.character(ui)
  expect_match(html, "Mandi Pulse")
  for (page in c("This week", "Market explorer", "Forecasts", "About")) {
    expect_match(html, page, fixed = TRUE)
  }
})

test_that("every dashboard output renders from real-shaped data", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("ggplot2")
  src <- test_path("fixtures", "data")

  shiny::testServer(mp_app_server(src, ttl = 0), {
    session$setInputs(net_commodity = "Onion", commodity = "Tomato", weeks = 104)
    session$setInputs(market = "tomato_azadpur")

    expect_match(as.character(output$as_of$html), "Latest data: week of")
    boxes <- as.character(output$crop_boxes$html)
    for (crop in c("Onion", "Tomato", "Potato")) expect_match(boxes, crop)
    expect_match(as.character(output$flagged$html), "normal range|watch|alert")
    expect_match(as.character(output$ripple$html), "usually|Usually")

    expect_true(nzchar(output$network$src))
    expect_true(nzchar(output$market_plot$src))
    expect_match(output$market_latest, "Week of")
    expect_match(output$market_forecast, "80% range")
    expect_match(output$forecast_table, "In 4 weeks")
    expect_match(output$accuracy, "Typical error")
    expect_match(as.character(output$data_info$html), "Data source")
    expect_match(as.character(output$market_links$html), "Usually follows")
  })
})

test_that("a market without forecasts says so instead of failing", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  src <- test_path("fixtures", "data")
  shiny::testServer(mp_app_server(src, ttl = 0), {
    session$setInputs(commodity = "Tomato", weeks = 104)
    session$setInputs(market = "tomato_kolar") # last report in 2025
    expect_error(output$market_forecast, "has not reported in the last two weeks")
  })
})

test_that("every output still renders when tables fail to load", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("ggplot2")
  dir <- withr::local_tempdir()
  file.copy(test_path("fixtures", "data"), dir, recursive = TRUE)
  src <- file.path(dir, "data")
  for (name in c("forecasts", "spillovers", "ripple_watch", "recent_prices",
                 "forecast_accuracy", "breadth", "price_episodes")) {
    unlink(file.path(src, "analysis", paste0(name, ".csv")))
  }
  for (name in c("india_latest", "india_states")) {
    unlink(file.path(src, "analysis", paste0(name, ".csv")))
  }
  outs <- c("as_of", "crop_boxes", "flagged", "ripple", "network", "market_plot",
            "market_latest", "market_forecast", "forecast_table", "forecast_note",
            "accuracy", "data_info", "market_links", "india_note", "india_states",
            "india_markets")
  shiny::testServer(mp_app_server(src, ttl = 0), {
    session$setInputs(india_commodity = "Onion", india_state = "All states", india_flagged = TRUE)
    session$setInputs(net_commodity = "Onion", commodity = "Onion", weeks = 104)
    session$setInputs(market = "onion_azadpur")
    for (o in outs) {
      # a validate() message ("no data yet") is fine; any other error is not
      err <- tryCatch({ output[[o]]; NULL }, shiny.silent.error = function(e) NULL,
                      error = function(e) if (inherits(e, "validation")) NULL else conditionMessage(e))
      expect_null(err, label = o)
    }
  })
})

test_that("the network chart draws producers, consumers and links", {
  skip_if_not_installed("ggplot2")
  d <- mp_load_dashboard(test_path("fixtures", "data"), ttl = 0)
  p <- mp_plot_network(d$panel, d$spillovers, d$latest, "Tomato")
  expect_s3_class(p, "ggplot")
  built <- ggplot2::ggplot_build(p)
  n_curves <- sum(vapply(built$data, function(x) "curvature" %in% names(x) || "xend" %in% names(x), logical(1)))
  expect_gte(n_curves, 1)
  expect_null(mp_plot_network(d$panel, d$spillovers, d$latest, "Garlic"))
})

test_that("the All India page lists flagged markets and filters by state", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  shiny::testServer(mp_app_server(test_path("fixtures", "data"), ttl = 0), {
    session$setInputs(india_commodity = "Tomato", india_state = "All states", india_flagged = TRUE)
    html <- output$india_markets
    expect_match(html, "Kolar APMC")
    expect_match(html, "Mulbagal APMC")
    expect_match(output$india_states, "Karnataka")
    expect_match(output$india_note$html, "2 markets reported tomato")

    session$setInputs(india_commodity = "Onion", india_state = "Maharashtra")
    html <- output$india_markets
    expect_match(html, "APMC Lasalgaon")
    expect_match(html, "23.5 ", fixed = TRUE)   # price per kg (the rupee sign depends on locale)
    expect_false(grepl("Bengaluru", html))       # other state
    expect_false(grepl("Faridabad", html))       # no seasonal norm yet

    session$setInputs(india_state = "All states", india_flagged = FALSE)
    expect_match(output$india_markets, "Bengaluru APMC")
  })
})
