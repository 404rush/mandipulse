#' Chart recent prices against their seasonal norm
#'
#' One small panel per market: the weekly price (blue line), its seasonal
#' norm (dashed grey) inside the watch band (light grey), and watch and
#' alert weeks marked with status colours and different point sizes, so the
#' signal never rests on colour alone. Prices are shown in rupees per kg.
#'
#' With `forecasts`, the next weeks' forecasts are added as hollow points
#' with their 80% ranges, joined to the latest reading by a dotted line.
#'
#' @param shocks Output of [mp_detect_shocks()].
#' @param panel Output of [mp_load_panel()].
#' @param commodity Commodity to draw.
#' @param weeks How many recent weeks to show.
#' @param caption Text under the chart (sources and credits).
#' @param series Optional series IDs, to draw only some markets.
#' @param forecasts Optional output of [mp_forecast_latest()].
#' @param events Optional output of [mp_policy_events()]: government
#'   measures for this crop inside the window are drawn as dotted lines.
#' @return A ggplot object, or `NULL` if there is nothing to draw.
#' @export
mp_plot_shocks <- function(shocks, panel, commodity, weeks = 104, caption = NULL,
                           series = NULL, forecasts = NULL, events = NULL) {
  rlang::check_installed("ggplot2")
  ids <- panel$series_id[panel$commodity == commodity]
  if (!is.null(series)) ids <- intersect(ids, series)
  d <- shocks[shocks$series_id %in% ids, ]
  if (nrow(d) == 0) return(NULL)
  end <- max(d$week)
  d <- d[d$week > end - 7 * weeks, ]

  lab <- paste0(panel$live_market, " (", panel$role, ")")
  d$label <- factor(lab[match(d$series_id, panel$series_id)],
                    levels = unique(lab[panel$series_id %in% ids]))
  per_kg <- function(x) x / 100
  observed <- d[!is.na(d$value), ]
  latest <- observed[stats::ave(as.numeric(observed$week), observed$series_id, FUN = max) ==
                       as.numeric(observed$week), ]
  flagged <- d[d$signal %in% c("watch", "alert"), ]
  flagged$signal <- factor(flagged$signal, levels = c("watch", "alert"),
                           labels = c("Watch", "Alert"))

  fc <- NULL
  if (!is.null(forecasts) && nrow(forecasts) > 0) {
    fc <- forecasts[forecasts$series_id %in% ids, ]
    if (nrow(fc) > 0) {
      fc$label <- factor(lab[match(fc$series_id, panel$series_id)], levels = levels(d$label))
      bridge <- rbind(
        data.frame(series_id = latest$series_id, week = latest$week, value = latest$value),
        data.frame(series_id = fc$series_id, week = fc$target_week, value = fc$forecast)
      )
      bridge$label <- factor(lab[match(bridge$series_id, panel$series_id)], levels = levels(d$label))
    } else fc <- NULL
  }
  breaks <- if (weeks <= 60) "2 months" else "6 months"

  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$week)) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = per_kg(.data$lower), ymax = per_kg(.data$upper)),
      fill = "#ebebeb", na.rm = TRUE
    ) +
    ggplot2::geom_line(ggplot2::aes(y = per_kg(.data$norm_value)),
                       colour = "#8c8c8c", linetype = "22", linewidth = 0.45, na.rm = TRUE) +
    ggplot2::geom_line(ggplot2::aes(y = per_kg(.data$value)),
                       colour = "#257de0", linewidth = 0.7, na.rm = TRUE) +
    # The latest reading, visible even when it is a single week after a gap.
    ggplot2::geom_point(data = latest, ggplot2::aes(y = per_kg(.data$value)),
                        colour = "#257de0", size = 1.9) +
    ggplot2::geom_point(
      data = flagged,
      ggplot2::aes(y = per_kg(.data$value), fill = .data$signal, size = .data$signal),
      shape = 21, colour = "white", stroke = 0.6,
      # Keep a key for both levels even when only one is on the chart
      # (ggplot2 3.5 and later drop keys for absent levels otherwise).
      show.legend = TRUE
    ) +
    ggplot2::scale_fill_manual(values = c("#f18a59", "#dc3c3d"), drop = FALSE, name = NULL) +
    ggplot2::scale_size_manual(values = c(2.2, 3.2), drop = FALSE, name = NULL) +
    ggplot2::scale_y_continuous(labels = function(x) paste0("\u20b9", x)) +
    ggplot2::facet_wrap(~label, scales = "free_y", ncol = if (length(ids) == 1) 1 else 2) +
    ggplot2::labs(x = NULL, y = "Rupees per kg (weekly median)", caption = caption) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = "#ececec", linewidth = 0.3),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0, colour = "#191919"),
      axis.text = ggplot2::element_text(colour = "#666666", size = 8.5),
      axis.title.y = ggplot2::element_text(colour = "#666666", size = 9),
      legend.position = "top",
      legend.justification = "left",
      legend.text = ggplot2::element_text(colour = "#191919", size = 9),
      plot.caption = ggplot2::element_text(colour = "#666666", size = 7.5, hjust = 0,
                                           margin = ggplot2::margin(t = 8, r = 130)),
      plot.caption.position = "plot",
      panel.spacing = ggplot2::unit(14, "pt")
    )
  if (!is.null(fc)) {
    p <- p +
      ggplot2::geom_line(data = bridge, ggplot2::aes(x = .data$week, y = per_kg(.data$value)),
                         colour = "#257de0", linetype = "13", linewidth = 0.5) +
      ggplot2::geom_linerange(data = fc, ggplot2::aes(x = .data$target_week,
                                                      ymin = per_kg(.data$lo), ymax = per_kg(.data$hi)),
                              colour = "#9cc3f0", linewidth = 0.9) +
      ggplot2::geom_point(data = fc, ggplot2::aes(x = .data$target_week, y = per_kg(.data$forecast)),
                          shape = 21, fill = "white", colour = "#257de0", size = 1.9, stroke = 0.8) +
      ggplot2::labs(subtitle = "Hollow points: forecasts for the coming weeks, with their 80% ranges") +
      ggplot2::theme(plot.subtitle = ggplot2::element_text(size = 9, colour = "#666666"))
  }
  if (!is.null(events) && nrow(events) > 0) {
    ev <- events[events$commodity == commodity & events$date >= min(d$week) & events$date <= end + 28, ]
    if (nrow(ev) > 0) {
      ev$short <- policy_label(ev$type)
      p <- p +
        ggplot2::geom_vline(data = ev, ggplot2::aes(xintercept = .data$date),
                            colour = "#7a7a7a", linetype = "dotted", linewidth = 0.4) +
        ggplot2::geom_text(data = ev, ggplot2::aes(x = .data$date, y = Inf, label = .data$short),
                           angle = 90, hjust = 1.05, vjust = -0.4, size = 2.6, colour = "#555555")
    }
  }
  if (length(ids) == 1) {
    # One market: zoom to its prices and forecasts. After a long data gap the
    # normal range can be very wide, and would otherwise squash the prices.
    top <- max(c(d$value, d$norm_value, if (!is.null(fc)) fc$hi), na.rm = TRUE) / 100
    p <- p + ggplot2::coord_cartesian(ylim = c(0, top * 1.15))
  }
  p + ggplot2::scale_x_date(date_labels = "%b %Y", date_breaks = breaks,
                            expand = ggplot2::expansion(mult = c(0.01, 0.05)))
}

#' Diagram of which markets lead which
#'
#' Producing markets in a column on the left, consuming markets on the
#' right, each filled by this week's signal, with an arrow from each leader
#' to each market that reliably follows it (one-way links from
#' [mp_spillovers()]). Arrow width grows with pass-through. A schematic
#' rather than a map: several hubs are too close together to tell apart on
#' a map of India.
#'
#' @param panel Output of [mp_load_panel()].
#' @param spillovers Output of [mp_spillovers()].
#' @param latest Output of [mp_latest_status()].
#' @param commodity Commodity to draw.
#' @param max_age Readings older than this many weeks show as "no current
#'   reading".
#' @param legend Where to put the legend: `"right"`, or `"bottom"` for
#'   narrow screens.
#' @return A ggplot object, or `NULL` if the commodity has no markets.
#' @export
mp_plot_network <- function(panel, spillovers, latest, commodity, max_age = 2,
                            legend = c("right", "bottom")) {
  legend <- match.arg(legend)
  rlang::check_installed("ggplot2")
  nodes <- panel[panel$commodity == commodity, ]
  if (nrow(nodes) == 0) return(NULL)
  l <- latest[match(nodes$series_id, latest$series_id), ]
  state <- ifelse(is.na(l$signal) | is.na(l$weeks_since_data) | l$weeks_since_data > max_age,
                  "No current reading", tools::toTitleCase(as.character(l$signal)))
  nodes$state <- factor(state, levels = c("Normal", "Watch", "Alert", "No current reading"))
  nodes$x <- ifelse(nodes$role == "producer", 0, 1)
  nodes <- nodes[order(nodes$x, nodes$live_market), ]
  nodes$y <- stats::ave(nodes$x, nodes$x, FUN = function(v) {
    k <- length(v)
    if (k == 1) 0.5 else seq(1, 0, length.out = k)
  })

  links <- spillovers[spillovers$commodity == commodity &
                        spillovers$leader %in% c(spillovers$market_a, spillovers$market_b), ]
  a_leads <- links$leader == links$market_a
  edges <- data.frame(
    from = links$leader,
    to = ifelse(a_leads, links$market_b, links$market_a),
    pt = ifelse(a_leads, links$pass_through_a_to_b, links$pass_through_b_to_a)
  )
  edges <- edges[edges$from %in% nodes$series_id & edges$to %in% nodes$series_id, ]
  i <- match(edges$from, nodes$series_id)
  j <- match(edges$to, nodes$series_id)
  # Stop arrows just short of the target point.
  edges$x <- nodes$x[i] + ifelse(nodes$x[i] == nodes$x[j], 0, 0.04)
  edges$xend <- nodes$x[j] - ifelse(nodes$x[i] == nodes$x[j], 0, 0.05)
  edges$y <- nodes$y[i]
  edges$yend <- nodes$y[j]
  across <- edges[nodes$x[i] != nodes$x[j], ]
  within <- edges[nodes$x[i] == nodes$x[j], ]

  arrow <- grid::arrow(length = grid::unit(7, "pt"), type = "closed")
  side <- ifelse(nodes$x == 0, -0.06, 1.06)
  p <- ggplot2::ggplot() +
    ggplot2::annotate("text", x = c(0, 1), y = 1.15,
                      label = c("Producing markets", "Consuming markets"),
                      size = 3.4, colour = "#666666", fontface = "bold") +
    ggplot2::geom_point(
      data = nodes, ggplot2::aes(x = .data$x, y = .data$y, fill = .data$state),
      shape = 21, size = 5, colour = "#4d4d4d", stroke = 0.4,
      show.legend = TRUE
    ) +
    ggplot2::geom_text(
      data = nodes, ggplot2::aes(x = side, y = .data$y, label = .data$live_market),
      hjust = ifelse(nodes$x == 0, 1, 0), size = 3.6, colour = "#191919"
    ) +
    ggplot2::scale_fill_manual(
      values = c(Normal = "#d9d9d9", Watch = "#f18a59", Alert = "#dc3c3d",
                 `No current reading` = "white"),
      drop = FALSE, name = "This week"
    ) +
    ggplot2::scale_linewidth(range = c(0.4, 1.6), limits = c(0, 1.2), breaks = c(0.3, 0.6, 0.9),
                             name = "Share of a move\npassed on within\na month",
                             labels = function(x) paste0(round(100 * x), "%")) +
    ggplot2::scale_x_continuous(limits = c(-0.75, 1.75)) +
    ggplot2::scale_y_continuous(limits = c(-0.1, 1.22)) +
    ggplot2::labs(caption = "Arrows point from a market to the markets whose prices follow it.") +
    ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(
      legend.position = legend,
      legend.box = if (legend == "bottom") "vertical" else NULL,
      legend.justification = if (legend == "bottom") "left" else "center",
      legend.title = ggplot2::element_text(size = 9, colour = "#191919"),
      legend.text = ggplot2::element_text(size = 9, colour = "#191919"),
      plot.caption = ggplot2::element_text(size = 8, colour = "#666666", hjust = 0)
    )
  if (nrow(across) > 0) {
    p <- p + ggplot2::geom_curve(
      data = across,
      ggplot2::aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend,
                   linewidth = .data$pt),
      colour = "#9e9e9e", curvature = 0.08, arrow = arrow
    )
  }
  if (nrow(within) > 0) {
    p <- p + ggplot2::geom_curve(
      data = within,
      ggplot2::aes(x = .data$x + 0.04, y = .data$y, xend = .data$xend + 0.04,
                   yend = .data$yend + ifelse(.data$yend < .data$y, 0.04, -0.04),
                   linewidth = .data$pt),
      colour = "#9e9e9e", curvature = -0.6, arrow = arrow
    )
  }
  # Points on top of the arrows.
  p$layers <- c(p$layers[-(2:3)], p$layers[2:3])
  p
}

#' Draw a plot with a logo in its bottom-right corner
#'
#' CEDA's terms ask for its logo at the bottom right of any visual made
#' from its data. If the logo file is missing, the plot is drawn without it
#' and a warning names the file to add.
#'
#' Blank margins around the logo are trimmed first (many logos are padded
#' into a square), then it is scaled to fit `max_width` by `max_height`
#' without distortion, so it sits in the caption band instead of covering
#' the chart.
#'
#' @param plot A ggplot object.
#' @param logo Path to a PNG logo.
#' @param max_width,max_height Largest logo size in inches.
#' @return The plot, invisibly.
#' @export
mp_draw_with_logo <- function(plot, logo = "ceda-logo.png", max_width = 1.7,
                              max_height = 0.45) {
  if (is.null(plot)) return(invisible(NULL))
  print(plot)
  if (file.exists(logo)) {
    rlang::check_installed("png")
    img <- trim_image(png::readPNG(logo))
    aspect <- nrow(img) / ncol(img)
    w <- max_width
    h <- w * aspect
    if (h > max_height) {
      h <- max_height
      w <- h / aspect
    }
    grid::grid.raster(
      img,
      x = grid::unit(1, "npc") - grid::unit(6, "pt"),
      y = grid::unit(8, "pt"),
      width = grid::unit(w, "in"),
      height = grid::unit(h, "in"),
      just = c("right", "bottom")
    )
  } else {
    warning("Logo not found at ", logo, "; CEDA's terms require it on charts.",
            call. = FALSE)
  }
  invisible(plot)
}

# Crop rows and columns that are blank (near-white or transparent).
trim_image <- function(img, threshold = 0.95) {
  if (length(dim(img)) == 2) img <- array(img, c(dim(img), 1))
  channels <- dim(img)[3]
  colour <- img[, , seq_len(min(3, channels)), drop = FALSE]
  ink <- apply(colour, c(1, 2), min) < threshold
  if (channels %in% c(2, 4)) ink <- ink & img[, , channels] > 0.05
  rows <- which(rowSums(ink) > 0)
  cols <- which(colSums(ink) > 0)
  if (length(rows) == 0 || length(cols) == 0) return(img)
  img[min(rows):max(rows), min(cols):max(cols), , drop = FALSE]
}

#' Map of India: how far each market's price is from normal
#'
#' Each market is a dot at its district point ([mp_locate_markets()]),
#' coloured by how far its latest price is from its seasonal norm: blue
#' below, grey near normal, red above (capped at 50% either way). Markets on
#' alert have a dark ring. Only markets with a norm and a report in the
#' last `max_age` weeks are drawn. The state outlines come from DataMeet's
#' state boundaries (CC BY 4.0), simplified to about 6 km.
#'
#' @param india All-India latest prices with locations ([mp_india_latest()]
#'   then [mp_locate_markets()]).
#' @param commodity Crop.
#' @param max_age Oldest report to show, in weeks.
#' @return A ggplot object, or `NULL` if no market can be drawn.
#' @export
mp_plot_india <- function(india, commodity, max_age = 2) {
  x <- india[india$commodity %in% commodity & !is.na(india$lat) & !is.na(india$pct_vs_norm) &
               india$weeks_since_data %in% seq.int(0L, as.integer(max_age)), ]
  if (nrow(x) == 0) return(NULL)
  outline <- utils::read.csv(system.file("extdata", "india_outline.csv", package = "mandipulse"))
  x <- x[order(abs(x$pct_vs_norm)), ]
  x$alert <- x$signal %in% "alert"
  ggplot2::ggplot() +
    ggplot2::geom_polygon(data = outline, ggplot2::aes(.data$lon, .data$lat, group = .data$piece),
                          fill = "#f4f4f4", colour = "#bdbdbd", linewidth = 0.25) +
    ggplot2::geom_point(data = x, ggplot2::aes(.data$lon, .data$lat, colour = .data$pct_vs_norm),
                        size = 1.8, alpha = 0.9) +
    ggplot2::geom_point(data = x[x$alert, ], ggplot2::aes(.data$lon, .data$lat),
                        shape = 21, size = 3, stroke = 0.6, colour = "#222222", fill = NA) +
    ggplot2::scale_colour_gradient2(
      low = "#2166ac", mid = "#d9d9d9", high = "#b2182b", midpoint = 0,
      limits = c(-0.5, 0.5), oob = function(v, range) pmin(pmax(v, range[1]), range[2]),
      labels = function(v) sprintf("%+.0f%%", 100 * v), name = "vs normal"
    ) +
    ggplot2::coord_quickmap(xlim = c(68, 97.5), ylim = c(6.5, 37.5)) +
    ggplot2::labs(title = paste0(commodity, ": price against normal, latest week"),
                  subtitle = sprintf("%d markets (markets in one district share a dot); ringed: on alert",
                                     nrow(x))) +
    ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(plot.subtitle = ggplot2::element_text(size = 9, colour = "#666666"),
                   legend.position = "right")
}

#' Government measures that moved tomato, onion and potato prices
#'
#' A list of export bans, export duties, minimum export prices, stock
#' limits and subsidised sales since 2019, each with its date and a link to
#' its source (mostly Press Information Bureau releases), kept in
#' `inst/extdata/policy_events.csv`. Only measures with an official or
#' clearly reported date are listed.
#'
#' @param path CSV with `date`, `commodity`, `type`, `description` and
#'   `source`.
#' @return A tibble, oldest first.
#' @export
mp_policy_events <- function(path = system.file("extdata", "policy_events.csv", package = "mandipulse")) {
  ev <- tibble::as_tibble(utils::read.csv(path, stringsAsFactors = FALSE))
  ev$date <- as.Date(ev$date)
  ev[order(ev$date), ]
}

policy_label <- function(type) {
  labels <- c(export_ban = "Export ban", export_ban_lifted = "Ban lifted",
              export_duty = "Export duty", export_duty_removed = "Duty removed",
              minimum_export_price = "Min. export price", stock_limit = "Stock limits",
              retail_sale = "Subsidised sales")
  out <- unname(labels[type])
  ifelse(is.na(out), type, out)
}
