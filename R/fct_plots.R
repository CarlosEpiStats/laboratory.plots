#' plots
#' #' #' #' #' #' #' #' #' #' #'
#' @description A fct function
#'
#' @return The return value, if any, from executing the function.
#' @noRd
create_lab_plot <- function(
  data,
  estimate = c("median", "mean"),
  intervals = c("no", "iqr")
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

create_lab_plot(demo_data, estimate = "median", intervals = "iqr")