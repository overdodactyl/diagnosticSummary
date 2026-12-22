hf <- dx_heart_failure
abbr_dx <- dx(
  data = hf, true_varname = "truth", pred_varname = "predicted",
  setthreshold = .3, prevalence = .1, grouping_variables = "Sex"
)
abbr_itd_data <- hf
abbr_itd_data$predicted[seq(5, 261, by = 20)] <- NA
abbr_itd <- dx_itd(abbr_itd_data, pred_varname = "predicted", true_varname = "truth")

test_that("Every abbreviated measure is one the package produces", {
  produced <- unique(c(
    as.data.frame(abbr_dx)$measure,
    as.data.frame(abbr_itd)$measure,
    dx_nir(abbr_dx$cm)$measure
  ))
  expect_true(all(names(measure_abbreviations) %in% produced))
})

test_that("Abbreviations are unambiguous and reversible", {
  full <- names(measure_abbreviations)
  short <- unname(measure_abbreviations)
  expect_equal(anyDuplicated(short), 0L)
  expect_equal(anyDuplicated(full), 0L)

  # No abbreviation is the full name of a measure
  produced <- unique(c(as.data.frame(abbr_dx)$measure, as.data.frame(abbr_itd)$measure, "No Information Rate"))
  expect_false(any(short %in% produced))

  expect_equal(expand_measure(abbreviate_measure(produced)), produced)
  expect_equal(abbreviate_measure(full), short)
  expect_equal(expand_measure(short), full)
})

test_that("Names without an abbreviation are unchanged", {
  same <- c("Sensitivity", "Specificity", "AUC ROC", "LRT+", "LRT-", "Breslow-Day", "", NA)
  expect_equal(abbreviate_measure(same), same)
  expect_equal(expand_measure(same), same)
  expect_equal(abbreviate_measure(character(0)), character(0))
})

test_that("Other F-beta scores are abbreviated like F1 and F2", {
  name <- dx_fbeta(abbr_dx$cm, beta = 0.5)$measure
  expect_equal(name, "F0.5 Score")
  expect_equal(abbreviate_measure(name), "F0.5")
  expect_equal(expand_measure("F0.5"), name)
})

test_that("as.data.frame() abbreviates only the measure column", {
  full <- as.data.frame(abbr_dx)
  short <- as.data.frame(abbr_dx, abbreviate = TRUE)

  expect_identical(as.data.frame(abbr_dx, abbreviate = FALSE), full)
  expect_identical(abbr_dx$measures, full)
  expect_equal(short$measure, abbreviate_measure(full$measure))
  expect_equal(short[names(short) != "measure"], full[names(full) != "measure"])

  changed <- full$measure != short$measure
  expect_true(any(changed))
  expect_true(all(full$measure[changed] %in% names(measure_abbreviations)))
  expect_true("PPV (Target Prevalence)" %in% short$measure)

  itd_full <- as.data.frame(abbr_itd)
  itd_short <- as.data.frame(abbr_itd, abbreviate = TRUE)
  expect_equal(itd_short$measure, abbreviate_measure(itd_full$measure))
  expect_true(all(c("PPV", "NPV") %in% itd_short$measure))
})

test_that("Measures can be selected by full name or abbreviation", {
  by_full <- as.data.frame(abbr_dx, measure = c("Positive Predictive Value", "Odds Ratio"))
  by_short <- as.data.frame(abbr_dx, measure = c("PPV", "OR"))
  by_mix <- as.data.frame(abbr_dx, measure = c("PPV", "Odds Ratio"))
  expect_gt(nrow(by_full), 0)
  expect_identical(by_short, by_full)
  expect_identical(by_mix, by_full)

  # Names are matched exactly
  expect_equal(nrow(as.data.frame(abbr_dx, measure = "ppv")), 0)

  expect_identical(
    as.data.frame(abbr_itd, measure = "NPV"),
    as.data.frame(abbr_itd, measure = "Negative Predictive Value")
  )
})

test_that("summary() shows abbreviations when asked", {
  skip_if_not_installed("knitr")
  full <- paste(summary(abbr_dx, variable = "Overall"), collapse = "\n")
  short <- paste(summary(abbr_dx, variable = "Overall", abbreviate = TRUE), collapse = "\n")
  expect_match(full, "Positive Predictive Value", fixed = TRUE)
  expect_false(grepl("Positive Predictive Value", short, fixed = TRUE))
  expect_match(short, "|PPV ", fixed = TRUE)
  expect_match(short, "|MCC ", fixed = TRUE)
  expect_match(short, "|Sensitivity ", fixed = TRUE)

  expect_identical(
    summary(abbr_dx, measure = c("PPV", "NPV")),
    summary(abbr_dx, measure = c("Positive Predictive Value", "Negative Predictive Value"))
  )

  itd <- paste(summary(abbr_itd, measure = "PPV", abbreviate = TRUE), collapse = "\n")
  expect_match(itd, "|PPV ", fixed = TRUE)
})

test_that("abbreviate should be TRUE or FALSE", {
  for (bad in list(NA, "yes", c(TRUE, FALSE), 1, NULL)) {
    expect_error(as.data.frame(abbr_dx, abbreviate = bad), "abbreviate should be TRUE or FALSE")
    expect_error(summary(abbr_dx, abbreviate = bad), "abbreviate should be TRUE or FALSE")
    expect_error(as.data.frame(abbr_itd, abbreviate = bad), "abbreviate should be TRUE or FALSE")
  }
})

test_that("ROC plot text can be abbreviated", {
  skip_if_not_installed("ggplot2")
  roc_text <- function(...) {
    b <- ggplot2::ggplot_build(dx_plot_roc(abbr_dx, ...))
    b$data[[length(b$data)]]$label
  }

  full <- roc_text()
  short <- roc_text(abbreviate = TRUE)
  expect_equal(length(short), length(full))
  expect_true(any(grepl("^Positive Predictive Value:", full)))
  expect_true(any(grepl("^PPV:", short)))
  expect_true(any(grepl("^NPV:", short)))
  expect_false(any(grepl("Predictive Value", short)))
  # Only the name changes
  expect_equal(sub("^[^:]*:", "", short), sub("^[^:]*:", "", full))
  expect_true(all(nchar(short) <= nchar(full)))

  expect_error(dx_plot_roc(abbr_dx, abbreviate = NA), "abbreviate should be TRUE or FALSE")
})

test_that("ROC plot statistics can be chosen by name", {
  skip_if_not_installed("ggplot2")
  roc_text <- function(...) {
    b <- ggplot2::ggplot_build(dx_plot_roc(abbr_dx, ...))
    b$data[[length(b$data)]]$label
  }
  overall <- as.data.frame(abbr_dx, variable = "Overall", thresh = .3)
  rows <- match(c("Odds Ratio", "AUC ROC", "Positive Predictive Value"), overall$measure)

  by_number <- roc_text(summary_stats = rows)
  expect_equal(roc_text(summary_stats = c("Odds Ratio", "AUC ROC", "Positive Predictive Value")), by_number)
  expect_equal(roc_text(summary_stats = c("OR", "AUC ROC", "PPV")), by_number)
  expect_match(by_number[1], "^Odds Ratio:")

  short <- roc_text(summary_stats = c("OR", "AUC ROC", "PPV"), abbreviate = TRUE)
  expect_equal(sub(":.*", "", short), c("OR", "AUC ROC", "PPV"))

  # Repeats are dropped, as with numbers
  expect_equal(roc_text(summary_stats = c("PPV", "Positive Predictive Value")), by_number[3])

  expect_error(
    dx_plot_roc(abbr_dx, summary_stats = c("PPV", "Nope", "ppv")),
    "summary_stats has names that are not measures: Nope, ppv"
  )
  expect_error(dx_plot_roc(abbr_dx, summary_stats = NA_character_), "not measures")
})

test_that("Forest plot accepts and shows abbreviations", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("gridExtra")
  skip_if_not_installed("gtable")
  headers <- function(...) {
    g <- dx_plot_forest(abbr_dx, return = "grid", ...)
    unlist(lapply(g$grobs, function(x) if (inherits(x, "text")) x$label))
  }

  default <- headers()
  expect_true("Odds Ratio" %in% default)
  expect_false("OR" %in% default)

  # The predictive values were abbreviated before the argument existed
  ppv <- headers(measures = c("AUC ROC", "Positive Predictive Value", "Odds Ratio"))
  expect_true(all(c("PPV", "Odds Ratio") %in% ppv))

  by_short <- headers(measures = c("AUC ROC", "PPV", "OR"))
  expect_equal(by_short, ppv)

  short <- headers(measures = c("AUC ROC", "PPV", "FNR", "OR", "Breslow-Day"), abbreviate = TRUE)
  expect_true(all(c("AUC ROC", "PPV", "FNR", "OR") %in% short))
  expect_false(any(c("Odds Ratio", "False Negative Rate") %in% short))

  # Everything except the headers is the same
  full <- headers(measures = c("AUC ROC", "PPV", "FNR", "OR", "Breslow-Day"))
  expect_equal(setdiff(full, short), c("False Negative Rate", "Odds Ratio"))
  expect_equal(length(full), length(short))

  expect_error(dx_plot_forest(abbr_dx, abbreviate = "yes"), "abbreviate should be TRUE or FALSE")
  expect_error(dx_plot_forest(abbr_dx, measures = c("AUC ROC", "PPV")))
})
