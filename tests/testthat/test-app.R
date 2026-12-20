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
