#' DHARMa diagnostic plots
#'
#' Draw the uniform Q-Q plot and residuals versus predictions from an existing
#' DHARMa simulation. The residual panel switches between a scatterplot, a
#' density display, and boxplots using the standard DHARMa selection rules.
#'
#' @details
#' Boxplots use the original category labels when they can be matched
#' unambiguously to groups of fitted predictions. Otherwise, the groups
#' retain their prediction-based labels.
#'
#' Text is rendered with marquee. The font is Arial when available and
#' the system sans-serif font otherwise. The colour scheme does not change
#' the plotted data or test results.
#'
#' @param x A DHARMa residual object created by [DHARMa::simulateResiduals()].
#' @param mode Colour scheme. Either `"light"` (the default) or `"dark"`.
#' @return `gg_dharma()` returns a patchwork object with the Q-Q plot on the
#'   left. `gg_dharma_qq()` and `gg_dharma_residuals()` return ggplot objects.
#' @examples
#' model <- lm(mpg ~ wt, data = mtcars)
#' residuals <- DHARMa::simulateResiduals(model)
#' gg_dharma(residuals)
#' gg_dharma_qq(residuals, mode = "dark")
#'
#' categorical_model <- lm(Sepal.Length ~ Species, data = iris)
#' categorical_residuals <- DHARMa::simulateResiduals(categorical_model)
#' gg_dharma_residuals(categorical_residuals)
#' @export
gg_dharma <- function(x, mode = "light") {
  style <- diagnostic_style(x, mode)
  patchwork::wrap_plots(
    qq_panel(x, style),
    residual_panel(x, style),
    nrow = 1
  ) +
    patchwork::plot_annotation(title = "DHARMa residual", theme = style$theme)
}

#' @rdname gg_dharma
#' @export
gg_dharma_qq <- function(x, mode = "light") {
  qq_panel(x, diagnostic_style(x, mode))
}

#' @rdname gg_dharma
#' @export
gg_dharma_residuals <- function(x, mode = "light") {
  residual_panel(x, diagnostic_style(x, mode))
}

#' @importFrom rlang .data
NULL

diagnostic_style <- function(x, mode) {
  if (!inherits(x, "DHARMa")) {
    stop(
      "`x` must be a DHARMa residual object from DHARMa::simulateResiduals().",
      call. = FALSE
    )
  }
  if (
    !is.character(mode) || length(mode) != 1L || !mode %in% c("light", "dark")
  ) {
    stop('`mode` must be "light" or "dark".', call. = FALSE)
  }

  family <- if ("Arial" %in% systemfonts::system_fonts()$family) {
    "Arial"
  } else {
    "sans"
  }
  style <- if (mode == "light") {
    list(
      bg = "white",
      fg = "black",
      signal = getOption("DHARMaSignalColor", "red"),
      density = "darkgrey",
      box = "lightgrey",
      diagonal = "#DF536B"
    )
  } else {
    list(
      bg = "#17191D",
      fg = "#EDEFF2",
      signal = "#FF808A",
      density = "#8F949D",
      box = "#555B66",
      diagonal = "#FF808A"
    )
  }
  style$family <- family
  theme <- ggplot2::theme_classic(base_size = 11, base_family = family) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = style$fg),
      axis.text = ggplot2::element_text(colour = style$fg),
      axis.line = ggplot2::element_line(colour = style$fg),
      axis.ticks = ggplot2::element_line(colour = style$fg),
      plot.title = ggplot2::element_text(
        hjust = 0.5,
        size = 11,
        face = "bold"
      ),
      plot.subtitle = ggplot2::element_text(hjust = 0.5, size = 9),
      plot.background = ggplot2::element_rect(fill = style$bg, colour = NA),
      panel.background = ggplot2::element_rect(fill = style$bg, colour = NA)
    )
  # Marquee gives each converted text element its own style.
  axis_elements <- grep("^axis[.](text|title)", names(theme), value = TRUE)
  for (name in axis_elements) {
    if (inherits(theme[[name]], "element_text")) {
      theme[[name]]$face <- "bold"
    }
  }
  style$theme <- marquee::marquefy_theme(theme)
  style
}

test_p_value <- function(result) {
  if (is.list(result) && length(result$p.value) == 1L) {
    result$p.value
  } else {
    NA_real_
  }
}

outlier_p_value <- function(x) {
  # DHARMa can bootstrap this test. Keep the result independent of mode
  # and leave the caller's random state intact.
  random_state <- DHARMa::getRandomState(seed = 123)
  on.exit(random_state$restoreCurrent())
  test_p_value(DHARMa::testOutliers(x, plot = FALSE))
}

qq_panel <- function(x, style) {
  observed <- sort(stats::residuals(x))
  data <- data.frame(
    expected = seq_along(observed) / (length(observed) + 1),
    observed = observed
  )
  p_values <- c(
    test_p_value(DHARMa::testUniformity(x, plot = FALSE)),
    test_p_value(DHARMa::testDispersion(x, plot = FALSE)),
    outlier_p_value(x)
  )
  significant <- !is.na(p_values) & p_values < 0.05
  status <- ifelse(
    is.na(p_values),
    "not available",
    ifelse(significant, "significant", "n.s.")
  )
  labels <- data.frame(
    x = c(0.02, 0.06, 0.98),
    y = c(0.98, 0.52, 0.02),
    hjust = c(0, 0, 1),
    vjust = c(1, 1, 0),
    colour = ifelse(significant, style$signal, style$fg),
    label = paste0(
      c("KS", "Dispersion", "Outlier"),
      " test: *p* = ",
      round(p_values, 5),
      "  \nDeviation ",
      status
    )
  )

  ggplot2::ggplot(data, ggplot2::aes(.data$expected, .data$observed)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, colour = style$diagonal) +
    ggplot2::geom_point(shape = 2, size = 1.7, colour = style$fg, alpha = 0.5) +
    marquee::geom_marquee(
      data = labels,
      ggplot2::aes(
        x = .data$x,
        y = .data$y,
        label = .data$label,
        colour = .data$colour,
        hjust = .data$hjust,
        vjust = .data$vjust
      ),
      inherit.aes = FALSE,
      family = style$family,
      size = 3
    ) +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_x_continuous(breaks = seq(0, 1, by = 0.2)) +
    ggplot2::scale_y_continuous(breaks = seq(0, 1, by = 0.2)) +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
    ggplot2::labs(x = "Expected", y = "Observed", title = "QQ plot residuals") +
    style$theme
}
