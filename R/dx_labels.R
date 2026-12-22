#' Abbreviations for measures
#'
#' Measures are named in full in the `measure` column of results, such as
#' "Positive Predictive Value". Functions with an `abbreviate` argument can
#' show the abbreviations below instead, which is useful where space is
#' limited, such as the text on [dx_plot_roc()].
#'
#' | Measure | Abbreviation |
#' |---|---|
#' | Positive Predictive Value | PPV |
#' | Negative Predictive Value | NPV |
#' | Positive Predictive Value (Target Prevalence) | PPV (Target Prevalence) |
#' | Negative Predictive Value (Target Prevalence) | NPV (Target Prevalence) |
#' | Odds Ratio | OR |
#' | F1 Score | F1 |
#' | F2 Score | F2 |
#' | False Negative Rate | FNR |
#' | False Positive Rate | FPR |
#' | False Discovery Rate | FDR |
#' | Matthews Correlation Coefficient | MCC |
#' | No Information Rate | NIR |
#' | Cohen's Kappa | Kappa |
#'
#' Other F-beta scores from [dx_fbeta()] are abbreviated in the same way as F1
#' and F2. Measures that are not listed keep their full names.
#'
#' Abbreviations only change what is displayed. Results always store the full
#' names, and arguments that select measures by name accept either form.
#'
#' @details
#' Abbreviations can be shown by [summary.dx()], [as.data.frame.dx()],
#' [summary.dx_itd()], [as.data.frame.dx_itd()], [dx_plot_roc()], and
#' [dx_plot_forest()].
#'
#' @examples
#' dx_obj <- dx(
#'   data = dx_heart_failure,
#'   true_varname = "truth",
#'   pred_varname = "predicted",
#'   setthreshold = .3
#' )
#' summary(dx_obj, variable = "Overall", abbreviate = TRUE)
#'
#' # Measures can be selected by either name
#' summary(dx_obj, variable = "Overall", measure = c("PPV", "Negative Predictive Value"))
#' @name dx_abbreviations
NULL

# Abbreviations of measure names: the single source for every function that
# shows or accepts them
measure_abbreviations <- c(
  "Positive Predictive Value" = "PPV",
  "Negative Predictive Value" = "NPV",
  "Positive Predictive Value (Target Prevalence)" = "PPV (Target Prevalence)",
  "Negative Predictive Value (Target Prevalence)" = "NPV (Target Prevalence)",
  "Odds Ratio" = "OR",
  "F1 Score" = "F1",
  "F2 Score" = "F2",
  "False Negative Rate" = "FNR",
  "False Positive Rate" = "FPR",
  "False Discovery Rate" = "FDR",
  "Matthews Correlation Coefficient" = "MCC",
  "No Information Rate" = "NIR",
  "Cohen's Kappa" = "Kappa"
)

# F-beta scores are named by their beta, such as "F0.5 Score" and "F0.5"
fbeta_full <- "^F([0-9.]+) Score$"
fbeta_short <- "^F([0-9.]+)$"

# Full measure names to abbreviations. Other values are unchanged.
abbreviate_measure <- function(x) {
  x <- as.character(x)
  known <- x %in% names(measure_abbreviations)
  x[known] <- unname(measure_abbreviations[x[known]])
  sub(fbeta_full, "F\\1", x)
}

# Abbreviations to full measure names. Other values are unchanged.
expand_measure <- function(x) {
  x <- as.character(x)
  known <- x %in% measure_abbreviations
  x[known] <- names(measure_abbreviations)[match(x[known], measure_abbreviations)]
  sub(fbeta_short, "F\\1 Score", x)
}
