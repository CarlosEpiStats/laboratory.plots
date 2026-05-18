#' plots
#' #' #' #' #' #' #' #' #' #' #' #'
#' @description A fct function
#'
#' @return The return value, if any, from executing the function.
#' @noRd
create_lab_plot <- function(
  data,
  estimate = c("median", "mean"),
  intervals = c("no", "iqr"),
  intervals_display = c("point_range", "ribbon")
) {
  estimate <- match.arg(estimate)
  intervals <- match.arg(intervals)

  dodge_width <- if (intervals == "no") 0 else 0.5

  lab_line <- ggplot2::stat_summary(
    geom = "line",
    fun = if (estimate == "median") "median" else "mean",
    position = ggplot2::position_dodge(width = dodge_width)
  )

  lab_summary <- ggplot2::stat_summary(
    fun = if (estimate == "median") median else mean,
    fun.min = if (intervals == "iqr") {
      \(z) quantile(z, 0.25)
    } else {
      NULL
    },
    fun.max = if (intervals == "iqr") {
      \(z) quantile(z, 0.75)
    } else {
      NULL
    },
    position = ggplot2::position_dodge(width = dodge_width)
  )

  data |>
    dplyr::mutate(
      lower = as.numeric(LBORNRLO),
      higher = as.numeric(LBORNRHI),
    ) |>
    ggplot2::ggplot(
      ggplot2::aes(
        x = AVISIT,
        y = LBORRES,
        group = TRTP,
        color = TRTP
      )
    ) +
    lab_line +
    lab_summary +
    ggplot2::geom_hline(
      ggplot2::aes(yintercept = higher),
      linetype = "dashed"
    ) +
    ggplot2::geom_hline(ggplot2::aes(yintercept = lower), linetype = "dashed") +
    ggplot2::facet_wrap(~LBTESTCD, scales = "free_y") +
    ggplot2::scale_color_manual(values = pal) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
    )
}

#' Create palette for plots
#' @description It uses gray for first group (usually placebo), and a sequential
#' color palette for the rest of the groups, with good contrast over white background.
#' @param levels Levels of a factor variable (the treatment arm).
#' @param gray Color for first group (usually placebo).
#' @param palette Specific palette to use.
make_palette <- function(
  levels,
  gray = "#B0B0B0",
  palette = "Blues"
) {
  n <- length(levels)
  if (n == 1) {
    return(setNames(gray, levels))
  }
  n_blues <- n - 1
  blues <- colorspace::sequential_hcl(
    n_blues,
    palette = palette,
    c = c(80, 40),
    l = c(80, 40)
  )
  cols <- c(gray, blues)
  setNames(cols, levels)
}

pal <- make_palette(levels(demo_data$TRTP))

codes <- unique(demo_data$LBTESTCD)

# Horizontal lines for normal range
hline <- function(y = 0) {
  if (length(y) == 1 && !is.na(y)) {
    list(
      type = "line",
      y0 = y,
      y1 = y,
      xref = "paper",
      x0 = 0,
      x1 = 1,
      line = list(dash = "dot")
    )
  } else {
    list(
      type = "line",
      y0 = 0,
      y1 = 0,
      xref = "paper",
      x0 = 0,
      x1 = 0
    )
  }
}


plots <- lapply(codes, function(var) {
  # Only the first plot show the legend of treatment arms,
  # to avoid duplicating the legend for each parameter
  if (var != codes[1]) {
    show_legend <- FALSE
  } else {
    show_legend <- TRUE
  }
  data <- demo_data |>
    dplyr::filter(.data$LBTESTCD == var) |>
    dplyr::summarise(
      median = median(as.numeric(.data$LBORRES), na.rm = TRUE),
      upper = mean(as.numeric(.data$LBORNRHI), na.rm = TRUE),
      lower = mean(as.numeric(.data$LBORNRLO), na.rm = TRUE),
      upper_int = quantile(
        as.numeric(.data$LBORRES),
        probs = 0.75,
        na.rm = TRUE
      ),
      lower_int = quantile(
        as.numeric(.data$LBORRES),
        probs = 0.25,
        na.rm = TRUE
      ),
      .by = c("AVISIT", "TRTP")
    ) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      x = as.numeric(factor(AVISIT)),
      group_num = as.numeric(factor(TRTP)),
      x_dodged = x + group_num / 10
    )
  lower <- unique(data$lower)
  upper <- unique(data$upper)
  data |>
    plotly::plot_ly(
      x = ~x_dodged,
      y = ~median,
      color = ~TRTP,
      colors = pal,
      type = 'scatter',
      mode = 'lines+markers',
      legendgroup = ~TRTP,
      showlegend = show_legend
    ) |>
    plotly::add_segments(
        y = ~upper_int,
        yend = ~lower_int,
        x = ~x_dodged,
        xend = ~x_dodged,
        showlegend = FALSE
    ) |>
    plotly::layout(
      shapes = list(
        hline(lower),
        hline(upper)
      ),
      xaxis = list(
        tickmode = "array",
        tickvals = seq_along(levels(data$AVISIT)),
        ticktext = levels(data$AVISIT)
      )
    ) |>
    plotly::add_annotations(
      text = var,
      x = 0.5,
      y = 1,
      yref = "paper",
      xref = "paper",
      yanchor = "bottom",
      showarrow = FALSE
    )
})

plotly::subplot(plots, nrows = 6, shareX = TRUE, titleX = FALSE)


plots[1]
