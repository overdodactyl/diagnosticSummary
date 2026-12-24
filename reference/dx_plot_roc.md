# Plot ROC Curve

Generates and plots the Receiver Operating Characteristic (ROC) curve
for the binary classification model represented by the given dx object.
The ROC curve is a graphical representation of the trade-off between the
true positive rate (sensitivity) and the false positive rate (1 -
specificity) at various threshold settings.

## Usage

``` r
dx_plot_roc(
  dx_obj,
  curve_color = "#0057B8",
  fill_color = "#cfcdcb",
  text_color = "black",
  add_text = TRUE,
  add_ref_lines = TRUE,
  add_fractions = TRUE,
  axis_color = "#333333",
  add_ref_circle = TRUE,
  ref_lines_color = "#8a8887",
  circle_ref_color = "#E4002B",
  summary_stats = c(1, 2, 3, 4, 5, 6, 7, 8),
  filename = NA,
  abbreviate = FALSE
)
```

## Arguments

- dx_obj:

  A `dx` object, created with
  [`dx()`](https://overdodactyl.github.io/diagnosticSummary/reference/dx.md).

- curve_color:

  Color of the ROC curve. Default is "#0057B8".

- fill_color:

  Color filled under the ROC curve. Use "transparent" for no fill.
  Default is "#cfcdcb".

- text_color:

  Color of the text included on the ROC curve. Default is "black".

- add_text:

  Logical; if TRUE, includes statistical annotations on the ROC curve.
  Default is TRUE.

- add_ref_lines:

  Logical; if TRUE, includes reference lines on the ROC curve. Default
  is TRUE.

- add_fractions:

  Logical; if TRUE, includes fraction details in text annotations.
  Default is TRUE.

- axis_color:

  Color of the x and y axis. Default is "#333333".

- add_ref_circle:

  Logical; if TRUE, includes a reference circle around the point of
  specified threshold. Default is TRUE.

- ref_lines_color:

  Color for reference lines. Default is "#8a8887".

- circle_ref_color:

  Color of the reference circle. Default is "#E4002B".

- summary_stats:

  Which statistics to include on the ROC curve, in the order given.
  Either a vector of integers, the row numbers of the overall measures
  in `as.data.frame(dx_obj)`, or a character vector of measure names,
  such as `c("AUC ROC", "Sensitivity", "PPV")`. Names can be full names
  or abbreviations (see
  [dx_abbreviations](https://overdodactyl.github.io/diagnosticSummary/reference/dx_abbreviations.md)).
  Default is c(1, 2, 3, 4, 5, 6, 7, 8).

- filename:

  File name to create on disk using
  [`ggplot2::ggsave`](https://ggplot2.tidyverse.org/reference/ggsave.html).
  If left NA, no file will be created.

- abbreviate:

  Logical; if TRUE, the text annotations use abbreviations of the
  measure names where there is one, such as "PPV" (see
  [dx_abbreviations](https://overdodactyl.github.io/diagnosticSummary/reference/dx_abbreviations.md)).
  This helps the text fit under the curve. Default is FALSE.

## Value

A ggplot object representing the ROC curve, allowing for further
customization if desired.

## Details

The ROC curve is a widely used tool for diagnosing the performance of
binary classification models. It plots the true positive rate
(sensitivity) against the false positive rate (1 - specificity) for
various thresholds. A model with perfect discrimination (no overlap in
the two distributions) has an ROC curve that passes through the upper
left corner (100% sensitivity, 100% specificity). Therefore the closer
the ROC curve is to the upper left corner, the higher the overall
accuracy of the test. With `poslabel = 0`, sensitivity and specificity
are for outcome 0 as the event, so the curve is drawn for that event and
the reference circle marks the threshold on it.

`dx_plot_roc()` allows for extensive customization of the ROC curve,
including color schemes, reference lines, text annotations, and more, to
accommodate a variety of visualization needs and preferences.

The area under the ROC curve (AUC) provides a single scalar value
summarizing the performance of the test. The AUC can be interpreted as
the probability that a classifier will rank a randomly chosen positive
instance higher than a randomly chosen negative instance.

The function also provides options to include a reference circle at a
specific threshold point, reference lines indicating a 45-degree line
(chance line) and lines for the chosen threshold's specificity and
sensitivity, and fill color under the curve.

## Examples

``` r
dx_obj <- dx(
  data = dx_heart_failure,
  true_varname = "truth",
  pred_varname = "predicted",
  threshold_range = c(.1, .2, .3),
  setthreshold = .3,
  grouping_variables = c("AgeGroup", "Sex", "AgeSex")
)
dx_plot_roc(dx_obj)
```
