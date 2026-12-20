#' Chart recent prices against their seasonal norm
#'
#' One small panel per market: the weekly price (blue line), its seasonal
#' norm (dashed grey) inside the watch band (light grey), and watch and
#' alert weeks marked with status colours and different point sizes, so the
#' signal never rests on colour alone. Prices are shown in rupees per kg.
#'
#' @param shocks Output of [mp_detect_shocks()].
#' @param panel Output of [mp_load_panel()].
#' @param commodity Commodity to draw.
#' @param weeks How many recent weeks to show.
#' @param caption Text under the chart (sources and credits).
#' @return A ggplot object.
#' @export
mp_plot_shocks <- function(shocks, panel, commodity, weeks = 104, caption = NULL) {
  rlang::check_installed("ggplot2")
  ids <- panel$series_id[panel$commodity == commodity]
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

  ggplot2::ggplot(d, ggplot2::aes(x = .data$week)) +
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
      shape = 21, colour = "white", stroke = 0.6
    ) +
    ggplot2::scale_fill_manual(values = c("#f18a59", "#dc3c3d"), drop = FALSE, name = NULL) +
    ggplot2::scale_size_manual(values = c(2.2, 3.2), drop = FALSE, name = NULL) +
    ggplot2::scale_y_continuous(labels = function(x) paste0("\u20b9", x)) +
    ggplot2::scale_x_date(date_labels = "%b %Y", date_breaks = "6 months") +
    ggplot2::facet_wrap(~label, scales = "free_y", ncol = 2) +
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
