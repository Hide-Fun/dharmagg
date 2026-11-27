diagnostic_quantiles <- c(0.25, 0.5, 0.75)

residual_panel <- function(x, style) {
  residual <- stats::residuals(x)
  predicted <- x$fittedPredictedResponse
  if (length(predicted) != length(residual) || !length(predicted)) {
    stop("`x` must contain one fitted prediction per residual.", call. = FALSE)
  }
  if (is.factor(predicted) || is.character(predicted)) {
    return(categorical_panel(x, factor(predicted), style))
  }

  predictor <- rank(predicted, ties.method = "average")
  predictor <- predictor / max(predictor)
  n <- length(residual)
  n_unique <- length(unique(predictor))
  if (n_unique == 1L || (n_unique < 10L && n / n_unique > 10)) {
    return(categorical_panel(
      x,
      prediction_groups(x, predictor),
      style
    ))
  }

  data <- data.frame(predictor, residual)
  outliers <- residual %in% c(0, 1)
  modern <- "rank" %in% names(formals(DHARMa::testQuantiles))
  outlier_colour <- style$fg
  if (
    any(outliers) &&
      (!modern ||
        isTRUE(outlier_p_value(x) < 0.05))
  ) {
    outlier_colour <- style$signal
  }

  plot <- ggplot2::ggplot(data, ggplot2::aes(.data$predictor, .data$residual))
  show_density <- n > 10000L
  if (show_density) {
    plot <- plot + residual_density(data, style)
  } else {
    plot <- plot +
      ggplot2::geom_point(
        data = data[!outliers, ],
        shape = 1,
        size = 1.6,
        colour = style$fg,
        alpha = max(0.1, 1 - 3 * n / 10000)
      )
  }
  plot <- plot +
    ggplot2::geom_point(
      data = data[outliers, ],
      shape = if (show_density) 1 else 8,
      size = if (show_density) 0.9 else 1.7,
      colour = outlier_colour
    ) +
    ggplot2::scale_x_continuous(breaks = seq(0, 1, by = 0.2)) +
    ggplot2::scale_y_continuous(breaks = c(0, diagnostic_quantiles, 1)) +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
    ggplot2::labs(
      title = "DHARMa residual vs. predicted",
      x = "Model predictions (rank transformed)",
      y = "DHARMa residual"
    ) +
    style$theme

  if (n <= if (modern) 10000L else 2000L) {
    return(quantile_layers(plot, x, predictor, style, modern))
  }
  spline_colour <- if (modern) style$fg else style$signal
  guides <- if (modern) 0.5 else diagnostic_quantiles
  plot <- plot +
    ggplot2::geom_hline(
      yintercept = guides,
      linetype = "dashed",
      colour = style$fg,
      linewidth = 0.3
    )
  spline <- tryCatch(
    stats::smooth.spline(predictor, residual, df = 10),
    error = function(e) NULL
  )
  if (!is.null(spline)) {
    plot <- plot +
      ggplot2::geom_line(
        data = data.frame(predictor = spline$x, residual = spline$y),
        colour = spline_colour,
        linetype = "dashed"
      )
    if (!modern) {
      plot <- plot +
        ggplot2::geom_hline(yintercept = 0.5, colour = spline_colour)
    }
  }
  plot
}

prediction_groups <- function(x, predictor) {
  groups <- factor(predictor)
  frame <- tryCatch(stats::model.frame(x$fittedModel), error = function(e) NULL)
  if (is.null(frame) || nrow(frame) != length(predictor)) {
    return(groups)
  }
  response <- attr(stats::terms(frame), "response")
  if (isTRUE(response > 0L)) {
    frame <- frame[-response]
  }

  # Recover original labels only when a model column matches the grouping
  # exactly. Keep the prediction groups and their order in either case.
  candidates <- lapply(frame, function(column) {
    if (!is.factor(column) && !is.character(column)) {
      return(NULL)
    }
    labels <- as.character(column[match(levels(groups), groups)])
    if (
      !anyNA(labels) &&
        !anyDuplicated(labels) &&
        identical(unname(as.character(column)), labels[as.integer(groups)])
    ) {
      labels
    }
  })
  candidates <- unique(Filter(Negate(is.null), candidates))
  if (length(candidates) == 1L) {
    levels(groups) <- candidates[[1L]]
  }
  groups
}

categorical_panel <- function(x, groups, style) {
  groups <- droplevels(groups)
  # DHARMa 0.4.7 calls mtext() even with plot = FALSE.
  grDevices::pdf(NULL)
  device <- grDevices::dev.cur()
  on.exit(grDevices::dev.off(device))
  graphics::plot.new()
  tests <- DHARMa::testCategorical(x, groups, plot = FALSE)

  boxes <- graphics::boxplot(split(stats::residuals(x), groups), plot = FALSE)
  significant <- tests$uniformity$p.value.cor < 0.05
  data <- data.frame(
    group = factor(boxes$names, levels = levels(groups)),
    ymin = boxes$stats[1, ],
    lower = boxes$stats[2, ],
    middle = boxes$stats[3, ],
    upper = boxes$stats[4, ],
    ymax = boxes$stats[5, ],
    fill = ifelse(significant %in% TRUE, style$signal, style$box)
  )
  outliers <- data.frame(group = data$group[boxes$group], residual = boxes$out)
  uniformity_significant <- any(significant, na.rm = TRUE)
  subtitle <- if (uniformity_significant) {
    "Within-group deviations from uniformity significant"
  } else {
    "Within-group deviation from uniformity n.s."
  }
  levene <- tests$homogeneity[["Pr(>F)"]][1L]
  if (length(levene)) {
    status <- if (is.na(levene)) {
      "not available"
    } else if (levene < 0.05) {
      "significant"
    } else {
      "n.s."
    }
    subtitle <- c(
      subtitle,
      paste("Levene test for homogeneity of variance", status)
    )
  }
  highlight <- c(uniformity_significant, !is.na(levene) & levene < 0.05)
  subtitle[highlight] <- paste0("{.significant ", subtitle[highlight], "}")
  ggplot2::ggplot(data, ggplot2::aes(x = .data$group)) +
    ggplot2::geom_hline(
      yintercept = diagnostic_quantiles,
      linetype = "dashed",
      colour = style$fg,
      linewidth = 0.3
    ) +
    ggplot2::geom_boxplot(
      ggplot2::aes(
        ymin = .data$ymin,
        lower = .data$lower,
        middle = .data$middle,
        upper = .data$upper,
        ymax = .data$ymax,
        fill = .data$fill
      ),
      stat = "identity",
      colour = style$fg
    ) +
    ggplot2::geom_point(
      data = outliers,
      ggplot2::aes(y = .data$residual),
      shape = 1,
      size = 1.5,
      colour = style$fg
    ) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_x_discrete(labels = function(labels) {
      gsub("([[:punct:]])", paste0("\\\\", "\\1"), labels, perl = TRUE)
    }) +
    ggplot2::scale_y_continuous(breaks = c(0, diagnostic_quantiles, 1)) +
    ggplot2::coord_cartesian(ylim = c(0, 1)) +
    ggplot2::labs(
      title = "DHARMa residual vs. predicted",
      subtitle = paste(subtitle, collapse = "  \n"),
      x = "Model predictions",
      y = "DHARMa residual"
    ) +
    style$theme +
    ggplot2::theme(
      plot.subtitle = marquee::element_marquee(
        style = marquee::modify_style(
          marquee::classic_style(),
          "significant",
          color = style$signal
        )
      )
    )
}

residual_density <- function(data, style) {
  coordinates <- as.matrix(data)
  bandwidth <- diff(apply(
    coordinates,
    2,
    stats::quantile,
    probs = c(0.05, 0.95)
  )) /
    25
  bandwidth[bandwidth == 0] <- 1
  density <- KernSmooth::bkde2D(
    coordinates,
    bandwidth,
    gridsize = c(128L, 128L)
  )
  grid <- expand.grid(predictor = density$x1, residual = density$x2)
  grid$density <- pmax(0, as.vector(density$fhat))^0.25

  x_index <- 1L +
    as.integer(
      127 * (data$predictor - density$x1[1L]) / diff(range(density$x1))
    )
  y_index <- 1L +
    as.integer(127 * (data$residual - density$x2[1L]) / diff(range(density$x2)))
  sparse <- order(density$fhat[cbind(x_index, y_index)])[seq_len(100L)]
  list(
    ggplot2::geom_raster(data = grid, ggplot2::aes(fill = .data$density)),
    ggplot2::scale_fill_gradient(
      low = style$bg,
      high = style$density,
      guide = "none"
    ),
    ggplot2::geom_point(data = data[sparse, ], shape = ".", colour = style$fg)
  )
}

quantile_layers <- function(plot, x, predictor, style, modern) {
  test <- if (modern) {
    DHARMa::testQuantiles(x, predictor, plot = FALSE, rank = FALSE)
  } else {
    DHARMa::testQuantiles(x, predictor, plot = FALSE)
  }
  significant <- !is.na(test$pvals) & test$pvals <= 0.05
  status <- if (is.na(test$p.value)) {
    "Some quantile regressions failed"
  } else if (any(significant)) {
    paste(
      "Quantile deviations detected",
      if (test$p.value <= 0.05) {
        "Combined adjusted quantile test significant"
      } else {
        "Combined adjusted quantile test n.s."
      },
      sep = "  \n"
    )
  } else {
    "No significant problems detected"
  }

  for (i in seq_along(diagnostic_quantiles)) {
    colour <- if (significant[i]) style$signal else style$fg
    plot <- plot +
      ggplot2::geom_hline(
        yintercept = diagnostic_quantiles[i],
        colour = colour,
        linetype = "dashed",
        linewidth = 0.3
      )
    fitted <- test$predictions[[2L * i]]
    margin <- test$predictions[[2L * i + 1L]]
    curve <- data.frame(
      predictor = test$predictions$pred,
      residual = fitted,
      lower = fitted - margin,
      upper = fitted + margin
    )
    curve <- curve[stats::complete.cases(curve), ]
    if (nrow(curve)) {
      plot <- plot +
        ggplot2::geom_ribbon(
          data = curve,
          ggplot2::aes(ymin = .data$lower, ymax = .data$upper),
          fill = style$fg,
          alpha = 0.12
        ) +
        ggplot2::geom_line(data = curve, colour = colour, linewidth = 0.65)
    }
  }
  plot +
    ggplot2::labs(subtitle = status) +
    ggplot2::theme(
      plot.subtitle = marquee::element_marquee(
        colour = if (is.na(test$p.value) || any(significant)) {
          style$signal
        } else {
          style$fg
        }
      )
    )
}
