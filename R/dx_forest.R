zero_range <- function(x, tol = 1000 * .Machine$double.eps) {
  if (length(x) != 2) {
    stop("x must be length 2")
  }
  if (any(is.na(x))) {
    return(NA)
  }
  if (x[1] == x[2]) {
    return(TRUE)
  }
  if (all(is.infinite(x))) {
    return(FALSE)
  }
  m <- min(abs(x))
  if (m == 0) {
    return(FALSE)
  }
  abs((x[1] - x[2]) / m) < tol
}

rescale <- function(x, to = c(0, 1), from = range(x, na.rm = TRUE, finite = TRUE)) {
  if (zero_range(from) || zero_range(to)) {
    return(ifelse(is.na(x), NA, mean(to)))
  }
  (x - from[1]) / diff(from) * diff(to) + to[1]
}

#' Forest plot of odds ratios by subgroup
#'
#' Draws a table of diagnostic measures for each subgroup and for all cases,
#' with the odds ratios and their 95% confidence intervals plotted beside it.
#' The `dx` object must be created with `grouping_variables`.
#'
#' @details
#' Odds ratios are `NA` for a subgroup where every prediction is on one side
#' of the threshold or only one outcome class is present. Those subgroups are
#' listed without a point. If no odds ratio can be calculated at all, the
#' function gives an error.
#'
#' @param dx_obj An object of class dx, created with `grouping_variables`.
#' @param fraction Logical.  Should the fraction for sensitivity
#'     and specificity be shown?
#' @param breaks A numeric vector of odds ratios to show as axis ticks, also
#'     when `trans = "log10"`. Breaks outside the axis limits are dropped.
#'     If left empty, breaks are chosen within the axis limits.
#' @param limits Limits of the odds ratio axis. If left empty, the range of
#'     `breaks` is used, or limits are chosen from the 95% CIs.
#' @param tick_label_size Font size for axis labels.
#' @param return Type of object to return: "ggplot" (default) or "grid" (a
#'     gtable, which can be edited with [dx_edit_cell()]).
#' @param trans Method to transform the odds ratio by: `NA` (default) for none,
#'     or "log10".
#' @param measures Names of the measures to show as columns, as full names or
#'     abbreviations (see [dx_abbreviations]). "Odds Ratio" is
#'     required. Add "Breslow-Day" to show the p-value of the Breslow-Day test
#'     of homogeneous odds ratios in the odds ratio column of each variable's
#'     header row.
#' @param filename File name to create on disk using `ggplot2::ggsave`.
#'     If left NA, no file will be created.
#' @param header_bg Background color of the header
#' @param header_col Color of text in the header
#' @param header_fontsize Font size of header text
#' @param body_bg Background color of table rows.  If values are less than total
#'     number of rows, values are repeated.
#' @param body_fontsize Font size of body text
#' @param footer_bg Background color of the footer row.
#' @param footer_col Color of the footer row.
#' @param body_or_col Color of odds ratios in the table body
#' @param footer_or_col Color of odds ratios in the table footer
#' @param fraction_multiline Logical. Should fractions be split onto 2 lines?
#' @param or_lwd Line width for OR
#' @param or_size Size of OR point
#' @param abbreviate Logical. Should the column headers use abbreviations of
#'     the measure names where there is one, such as "OR"? See
#'     [dx_abbreviations]. Default is FALSE, which only abbreviates the
#'     predictive values (PPV and NPV).
#' @return A ggplot object, or a gtable if `return = "grid"`.
#' @seealso [breslow_day_test()], [dx_odds_ratio()]
#' @export
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE) && requireNamespace("gridExtra", quietly = TRUE) && requireNamespace("gtable", quietly = TRUE)
#'
#' dx_obj <- dx(
#'   data = dx_heart_failure,
#'   true_varname = "truth",
#'   pred_varname = "predicted",
#'   threshold_range = c(.1, .2, .3),
#'   setthreshold = .3,
#'   grouping_variables = c("AgeGroup", "Sex", "AgeSex")
#' )
#' dx_plot_forest(dx_obj)
#' dx_plot_forest(dx_obj, trans = "log10")
dx_plot_forest <- function(dx_obj, fraction = FALSE, breaks = NA, limits = NA,
                           tick_label_size = 6.5, trans = c(NA, "log10"),
                           measures = c("AUC ROC", "Sensitivity", "Specificity", "Odds Ratio"),
                           return = c("ggplot", "grid"),
                           filename = NA,
                           header_bg = "white", header_col = "black",
                           body_bg = c("#e6e4e2", "#ffffff"),
                           footer_bg = "#b8b6b4", footer_col = "black",
                           header_fontsize = 10, body_fontsize = 9,
                           fraction_multiline = FALSE,
                           or_lwd = .8, or_size = .35,
                           body_or_col = "black", footer_or_col = footer_col,
                           abbreviate = FALSE) {
  if (!inherits(dx_obj, "dx")) {
    stop("`dx_plot_forest` needs a `dx` object, created with `dx()`", call. = FALSE)
  }
  check_package(c("gridExtra", "grid", "gtable"))

  # NA (no transformation) is the default but isn't a string, so match.arg()
  # only accepts it as part of the default vector
  trans <- if (length(trans) == 1 && is.na(trans)) NA_character_ else match.arg(trans)
  return_type <- match.arg(return)
  if (return_type == "ggplot") check_package("ggplot2")
  if (!is.na(trans) && !identical(limits, NA) && any(limits <= 0)) {
    stop("limits should be greater than 0 when trans = \"log10\"", call. = FALSE)
  }

  check_flag(abbreviate, "abbreviate")

  # Measures can be given by full name or abbreviation
  measures <- expand_measure(measures)
  stopifnot("Odds Ratio" %in% measures)

  if (identical(dx_obj$options$grouping_variables, NA)) {
    stop("dx_plot_forest() needs a dx object created with grouping_variables")
  }

  data <- dx_prep_forest(
    dx_obj,
    fraction = fraction,
    fraction_multiline = fraction_multiline,
    measures = measures
  )

  # Variable headers are bold, subgroups are indented, and Overall (last) is neither
  bold_rows <- which(data$header)
  indent_rows <- setdiff(seq_len(nrow(data)), c(bold_rows, nrow(data)))

  # Odds ratios are NA when every prediction is on one side of the threshold
  if (!any(is.finite(data$conf_low) & is.finite(data$conf_high))) {
    stop(paste(
      "No odds ratio could be calculated, so there is nothing to plot.",
      "Odds ratios need both positive and negative predictions and both outcome classes."
    ), call. = FALSE)
  }

  # Plot range and breaks, on the odds ratio scale
  range <- plot_range(
    limits = limits, breaks = breaks, trans = trans,
    min_or = min(data$conf_low, na.rm = TRUE),
    max_or = max(data$conf_high, na.rm = TRUE)
  )
  breaks <- plot_breaks(range = range, breaks = breaks, trans = trans)
  labels <- breaks

  # Transform odds ratios to the axis scale, then rescale between 0 and 1
  transform <- if (!is.na(trans) && trans == "log10") log10 else identity
  to_axis <- function(x) rescale(transform(x), from = transform(range))
  breaks_scaled <- to_axis(breaks)
  lower <- to_axis(data$conf_low)
  estimate <- to_axis(data$estimate)
  upper <- to_axis(data$conf_high)
  overall_or <- to_axis(data$estimate[data$group == "Overall"])

  # Table columns, with a blank column for the odds ratio plot placed just
  # before the odds ratio estimates
  data$` ` <- "                                          "
  data$N <- comma(data$n)
  measure_cols <- setdiff(measures, "Breslow-Day")
  measure_cols <- append(measure_cols, " ", after = match("Odds Ratio", measure_cols) - 1)
  tbl_data <- data[c("group", "N", measure_cols)]
  rownames(tbl_data) <- NULL

  tbl_data[nrow(tbl_data) + 1, ] <- NA

  tbl_data[is.na(tbl_data)] <- ""

  # Indent subgroups
  indent <- seq_len(nrow(tbl_data)) %in% indent_rows
  tbl_data$group[indent] <- paste("   ", tbl_data$group[indent])

  names(tbl_data)[names(tbl_data) == "group"] <- "Group"
  # The predictive values have always been abbreviated in the header
  predictive <- names(tbl_data) %in% c("Positive Predictive Value", "Negative Predictive Value")
  names(tbl_data)[predictive | abbreviate] <- abbreviate_measure(names(tbl_data)[predictive | abbreviate])

  table_theme <- gridExtra::ttheme_minimal(
    core = list(
      margin = grid::unit(c(1, 1), "mm"),
      bg_params = list(fill = rep(body_bg), col = NA),
      fg_params = list(fontface = 1, fontsize = body_fontsize)
    ),
    colhead = list(
      fg_params = list(col = header_col, fontface = 1, fontsize = header_fontsize),
      bg_params = list(fill = header_bg, col = NA)
    )
  )

  or_col <- which(names(tbl_data) == " ")
  nrows <- nrow(tbl_data)
  ncols <- ncol(tbl_data)

  # Column widths in proportion to the longest cell, using the second line of
  # multiline cells
  column_widths <- vapply(tbl_data, function(x) {
    max(nchar(gsub("(.*)\n(.*)", "\\2", x)))
  }, numeric(1))
  column_widths <- column_widths / sum(column_widths)

  # Convert df to grob
  g <- gridExtra::tableGrob(tbl_data,
    theme = table_theme, rows = NULL,
    widths = grid::unit(c(rep(5, ncols)), c("cm"))
  )

  # Add border under header
  g <- dx_hline(g,
    y = 0, x0 = 0, x1 = 1, t = 1, l = 1, r = ncols,
    name = "header_border"
  )

  # Add border under table
  g <- dx_hline(g,
    y = 0, x0 = 0, x1 = 1, t = nrows, l = 1, r = ncols,
    name = "footer_border_top"
  )
  g <- dx_hline(g,
    y = 0, x0 = 0, x1 = 1, t = nrows - 1, l = 1, r = ncols,
    name = "footer_border_bottom"
  )

  # Add borders to OR column
  g <- dx_vline(g,
    x = 0, y0 = 0, y1 = 1, t = 2, b = nrows, l = or_col,
    name = "left_or_border"
  )
  g <- dx_vline(g,
    x = 1, y0 = 0, y1 = 1, t = 2, b = nrows, l = or_col,
    name = "right_or_border"
  )

  # Add dashed line for overall OR
  g <- dx_vline(g,
    x = overall_or, y0 = 0, y1 = 1, t = 2, b = nrows, l = or_col,
    name = "overall_or", gp = grid::gpar(lwd = .8, lty = 2), clip = "on"
  )

  # Add OR's
  for (i in seq_along(estimate)) {
    col <- ifelse(i == length(estimate), footer_or_col, body_or_col)
    g <- dx_forest_add_or(
      g, i + 1, lower[i], estimate[i], upper[i],
      or_col = or_col, col = col, lwd = or_lwd, size = or_size
    )
  }

  # Add ticks and lables
  for (i in seq_along(breaks)) {
    g <- dx_forest_add_tick(g, breaks_scaled[i], labels[i],
      or_col = or_col,
      nrows = nrows, tick_label_size = tick_label_size
    )
  }

  # Bold bottom row
  g <- dx_edit_cell(g, nrow(g) - 1, seq_len(ncol(g)), "core-fg",
    gp = grid::gpar(fontface = "bold")
  )

  # Bold levels
  g <- dx_edit_cell(g, bold_rows + 1, 1, "core-fg",
    gp = grid::gpar(fontface = "bold")
  )

  # Left align first column
  g <- dx_edit_cell(g, seq_len(nrow(g)), 1, "core-fg",
    x = grid::unit(.05, "npc"), hjust = 0
  )
  g <- dx_edit_cell(g, seq_len(nrow(g)), 1, "colhead-fg",
    x = grid::unit(.05, "npc"), hjust = 0
  )

  # Darken total row
  g <- dx_edit_cell(
    g, nrow(g) - 1, seq_len(ncol(g)), "core-bg",
    gp = grid::gpar(fill = footer_bg)
  )

  # Color total row
  g <- dx_edit_cell(
    g, nrow(g) - 1, seq_len(ncol(g)), "core-fg",
    gp = grid::gpar(col = footer_col)
  )

  # Last row should be white (ticks and lables)
  g <- dx_edit_cell(g, nrow(g), seq_len(ncol(g)), "core-bg",
    gp = grid::gpar(fill = "#ffffff")
  )

  if (all(c("Odds Ratio", "Breslow-Day") %in% measures)) {
    # The header may be abbreviated
    col <- which(expand_measure(names(tbl_data)) == "Odds Ratio")

    g <- dx_edit_cell(
      g, bold_rows + 1, col, "core-fg",
      gp = grid::gpar(fontface = "italic")
    )
  }


  # Adjust width of plot - some fine tunining here in the future woud be nice
  g$widths <- grid::unit(column_widths, "npc")

  row_height <- ifelse(fraction & fraction_multiline, 1.2, 1)

  g$heights <- rep(
    grid::unit(0.05 * row_height, "npc"),
    length(g$heights)
  )

  if (!is.na(filename)) {
    if (requireNamespace("ggplot2", quietly = TRUE)) {
      g2 <- g
      g2$widths <- grid::unit(rep(1 / (ncol(g2) + 1), ncol(g2)), "npc")
      ggplot2::ggsave(g2,
        width = 8.5, height = 11, dpi = 600,
        filename = filename
      )
    } else {
      warning("ggplot2 needs to be installed to save a plot.
              No file was generated.")
    }
  }

  if (return_type == "ggplot") {
    g <- dx_forest_to_gg(g)
  }

  return(g)
}


# Add a line segment to cells of a gtable. Coordinates are within the cells.
dx_segment <- function(table, x0, y0, x1, y1, t, b = t, l, r = l, name,
                       gp = grid::gpar(lwd = .8), clip = "off") {
  gtable::gtable_add_grob(table,
    grobs = grid::grobTree(
      grid::segmentsGrob(
        x0 = grid::unit(x0, "npc"),
        y0 = grid::unit(y0, "npc"),
        x1 = grid::unit(x1, "npc"),
        y1 = grid::unit(y1, "npc"),
        gp = gp
      )
    ),
    t = t, b = b, l = l, r = r,
    name = name,
    z = Inf,
    clip = clip
  )
}

# t is named so it isn't partially matched to table
dx_hline <- function(table, y, x0, x1, t, ...) {
  dx_segment(table, x0 = x0, y0 = y, x1 = x1, y1 = y, t = t, ...)
}

dx_vline <- function(table, x, y0, y1, t, ...) {
  dx_segment(table, x0 = x, y0 = y0, x1 = x, y1 = y1, t = t, ...)
}

#' Edit cells of a forest plot table
#'
#' A convenient wrapper used to edit cells of the gtable returned by
#' [dx_plot_forest()] with `return = "grid"`.
#'
#' @param table A gtable returned by `dx_plot_forest(return = "grid")`
#' @param row Numeric vector of rows to edit
#' @param col Numeric vector of columns to edit
#' @param name Name of table layer to edit
#' @param ... Parameters passed to grid::editGrob such as grid::gpar or hjust.
#' @return The table, with the matching cells edited.
#' @examplesIf requireNamespace("gridExtra", quietly = TRUE) && requireNamespace("gtable", quietly = TRUE)
#' dx_obj <- dx(
#'   data = dx_heart_failure,
#'   true_varname = "truth",
#'   pred_varname = "predicted",
#'   setthreshold = .3,
#'   grouping_variables = "Sex"
#' )
#' forest <- dx_plot_forest(dx_obj, return = "grid")
#' # Make the text in the "Male" row red and bold
#' forest <- dx_edit_cell(
#'   forest,
#'   row = 4, col = 1:5,
#'   gp = grid::gpar(col = "red", fontface = "bold")
#' )
#' grid::grid.newpage()
#' grid::grid.draw(forest)
#' @export
dx_edit_cell <- function(table, row, col, name = "core-fg", ...) {
  l <- table$layout
  ids <- which(l$t %in% row & l$l %in% col & l$name == name)
  for (id in ids) {
    newgrob <- grid::editGrob(table$grobs[id][[1]], ...)
    table$grobs[id][[1]] <- newgrob
  }
  table
}


dx_forest_add_or <- function(grob, row, low, est, high,
                             or_col = 4, col = "black", lwd = .8, pch = 16, size = .35) {
  # Name grobs by row, which is unique within the plot
  i <- row

  tmp <- dx_hline(
    grob,
    gp = grid::gpar(lwd = lwd, col = col),
    y = .5, x0 = low, x1 = high, t = row, l = or_col,
    name = paste0("or", i), clip = "on"
  )
  tmp <- dx_vline(
    tmp,
    gp = grid::gpar(lwd = lwd, col = col),
    x = low, y0 = .35, y1 = .65, t = row, l = or_col,
    name = paste0("left_or_cap_", i), clip = "on"
  )
  tmp <- dx_vline(
    tmp,
    gp = grid::gpar(lwd = lwd, col = col),
    x = high, y0 = .35, y1 = .65, t = row, l = or_col,
    name = paste0("right_or_cap_", i), clip = "on"
  )

  gtable::gtable_add_grob(tmp,
    grobs = grid::grobTree(
      grid::pointsGrob(
        x = est,
        y = .5,
        pch = 16,
        gp = grid::gpar(col = col),
        size = grid::unit(size, "char")
      )
    ),
    t = row, l = or_col, name = "point1", z = Inf
  )
}


dx_forest_add_tick <- function(grob, tick_scaled, tick, nrows,
                               or_col = 4, tick_label_size) {
  tmp <- dx_vline(grob,
    x = tick_scaled, y0 = .8, y1 = 1, t = nrows + 1,
    l = or_col, name = paste0("tick_", tick)
  )

  gtable::gtable_add_grob(tmp,
    grobs = grid::grobTree(
      grid::textGrob(
        label = tick,
        x = tick_scaled,
        y = .5,
        gp = grid::gpar(fontsize = tick_label_size)
      )
    ),
    t = nrows + 1, l = or_col, name = paste0("tick_label_", tick),
    z = Inf,
    clip = "off"
  )
}

dx_prep_variable <- function(dx_obj, data,
                             measures = c("AUC-ROC", "Sensitivity", "Specificity", "Odds Ratio"),
                             fraction = FALSE, fraction_multiline) {
  var <- data$variable[[1]]
  orig_var <- data$original_variable[[1]]
  tmp <- data[data$measure %in% measures, ]

  # Breslow-Day test will be added separately
  bd_test <- tmp[tmp$measure == "Breslow-Day", ]

  # Subset for rows where measure is not "Breslow-Day"
  tmp <- tmp[tmp$measure != "Breslow-Day", ]

  if (fraction) {
    if (fraction_multiline) {
      tmp$summary <- ifelse(
        tmp$fraction == "",
        tmp$summary,
        paste0(tmp$fraction, "\n", tmp$summary)
      )
    } else {
      tmp$summary <- ifelse(
        tmp$fraction == "",
        tmp$summary,
        paste0(tmp$summary, " (", tmp$fraction, ")")
      )
    }
  }

  # Selecting and renaming specific columns
  res_sel <- tmp[c("label", "measure", "summary")]
  names(res_sel)[names(res_sel) == "label"] <- "group"


  # Filter for rows where measure is "Odds Ratio"
  filtered_data <- tmp[tmp$measure == "Odds Ratio", ]

  # Select and rename columns: 'label' to 'group', include 'n', and all columns starting with 'raw'
  cols_to_select <- c("label", "n", "estimate", "conf_low", "conf_high")
  rawdata <- filtered_data[cols_to_select]
  names(rawdata)[names(rawdata) == "label"] <- "group"

  # Filter out rows where 'rawestime' is NA
  rawdata <- rawdata[!is.na(rawdata$estimate), ]

  res <- stats::reshape(
    res_sel,
    idvar = "group",
    timevar = "measure",
    direction = "wide"
  )

  names(res) <- gsub("summary.", "", names(res))

  res <- merge(res, rawdata, by = "group", all.x = TRUE)

  # Flag variable header rows so they can be styled separately
  res$header <- FALSE

  if (var != "Overall") {
    res$group <- factor(res$group, levels = levels(dx_obj$data[[orig_var]]))
    res <- res[order(res$group), ]
    res$group <- as.character(res$group)
    empty_df <- data.frame(group = var, header = TRUE, stringsAsFactors = FALSE)
    res <- rbind_all(empty_df, res)

    if (nrow(bd_test) == 1) {
      # Use the header row, since a subgroup can have the same name as its variable
      res$`Odds Ratio`[res$header] <- bd_test$summary
    }
  }

  res[] <- lapply(res, function(x) if (is.factor(x)) as.character(x) else x)

  res
}

rbind_all <- function(df1, df2) {
  df1[setdiff(names(df2), names(df1))] <- NA
  df2[setdiff(names(df1), names(df2))] <- NA
  rbind(df1, df2)
}

label_df <- function(data) {
  x <- lapply(data, attr, which = "label", exact = TRUE)
  x <- lapply(x, function(x) ifelse(is.null(x), NA, x))
  data.frame(
    variable = names(x),
    variable_label = as.character(unlist(x, use.names = FALSE)),
    stringsAsFactors = FALSE
  )
}

dx_prep_forest <- function(dx_obj, fraction = fraction, fraction_multiline, measures) {
  tmp <- dx_obj$measures[dx_obj$measures$threshold == dx_obj$options$setthreshold, ]


  labs <- label_df(data = dx_obj$data)

  tmp <- merge(tmp, labs, by = "variable", all.x = TRUE)

  # Copying the original 'variable' column to a new 'original_variable' column
  tmp$original_variable <- tmp$variable

  # Updating 'variable' column with 'variable_label' where it's not NA, otherwise keep 'variable'
  tmp$variable <- ifelse(is.na(tmp$variable_label), tmp$variable, tmp$variable_label)

  tmp_split <- split(tmp, tmp$variable)

  # Vector to store the current order of our split list
  # Alphabetical by label/variable
  var_order <- vector(mode = "character", length = length(tmp_split))

  for (i in seq_along(tmp_split)) {
    var_order[[i]] <- tmp_split[[i]]$original_variable[1]

    tmp_split[[i]] <- dx_prep_variable(
      dx_obj = dx_obj,
      data = tmp_split[[i]],
      fraction = fraction,
      fraction_multiline = fraction_multiline,
      measures = measures
    )
  }

  # Order based on dx input, plus Overall
  final_order <- c(dx_obj$options$grouping_variables, "Overall")

  # Numeric current order
  current_order <- vector(mode = "numeric", length = length(final_order))

  for (i in seq_along(final_order)) {
    current_order[[i]] <- which(var_order[[i]] == final_order)
  }

  # Re-order back to input
  tmp_split <- tmp_split[order(current_order)]

  do.call("rbind", tmp_split)
}


### Find limits of plot
# Limits: use these
# Breaks: use min(breaks) - max(breaks)
# No trans: use pretty()
# Trans: find min/max pos that contains
plot_range <- function(limits = NA, breaks = NA, trans = NA,
                       min_or = NA, max_or = NA) {
  if (!identical(limits, NA)) {
    res <- limits
  } else if (!identical(breaks, NA)) {
    res <- c(min(breaks), max(breaks))
  } else {
    if (is.na(trans)) {
      pretty <- pretty(c(min_or, max_or), n = 6)
      res <- c(min(pretty), max(pretty))
    } else {
      high <- ceiling(log10(max_or))
      low <- floor(log10(min_or))
      res <- 10^c(low, high)
    }
  }
  res
}


### Find breaks
# Breaks: use these
# No trans: use pretty()
# Trans: powers of 10 within limits
plot_breaks <- function(range, breaks = NA, trans = NA) {
  if (!identical(breaks, NA)) {
    res <- breaks
  } else if (is.na(trans)) {
    res <- pretty(c(range[1], range[2]), n = 6)
  } else {
    # Powers of 10 within the range
    res <- 10^(ceiling(log10(range[1])):floor(log10(range[2])))
  }

  # Keep breaks within the plot range (and positive on a log scale)
  tol <- 1e-8 * diff(range)
  res <- res[res >= range[1] - tol & res <= range[2] + tol]
  if (!is.na(trans)) {
    res <- res[res > 0]
  }
  res
}


dx_forest_to_gg <- function(plot, scale = 1, hjust = 0, vjust = 0, ...) {
  ymin <- xmin <- 1 - scale
  xmax <- ymax <- scale

  ggplot2::ggplot(data.frame(x = 0:1, y = 0:1), ggplot2::aes(x = .data$x, y = .data$y)) +
    ggplot2::geom_blank() +
    ggplot2::scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
    ggplot2::annotation_custom(
      plot,
      xmin = xmin + hjust,
      xmax = xmax + hjust,
      ymin = ymin + vjust,
      ymax = ymax + vjust
    ) +
    ggplot2::theme_void()
}
