#' Plot Gain Chart
#'
#' Constructs a Gain chart from a `dx` object. Gain charts are an evaluative tool for binary
#' classification models, displaying the effectiveness of the model in identifying positive instances.
#'
#' @param dx_obj A `dx` object, created with [dx()].
#' @return A `ggplot` object representing the Gain chart, allowing for further customization if desired.
#' @export
#' @details
#' The Gain chart plots the cumulative percentage of true positive cases (gain) against the
#' percentage of cases if evaluated by the model, ranked by the predicted probability of being positive.
#' The x-axis represents the percentile of the population when ordered by the model's predicted
#' probability of being positive. The y-axis represents the cumulative percentage of true positive
#' cases found up to each percentile. The slope of the curve indicates the model's ability to prioritize
#' positive cases over negatives. A steep curve towards the top-left indicates a model that effectively
#' ranks positive cases higher than negatives, capturing a large proportion of positives early in the ranking.
#' Conversely, a curve close to the diagonal suggests performance close to random chance, where the model does
#' not effectively differentiate between positive and negative cases.
#'
#' With tied predictions, the curve only has points that a threshold can reach
#' (the end of each group of ties), joined by straight lines. It starts at 0%.
#'
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' dx_obj <- dx(
#'   data = dx_heart_failure,
#'   true_varname = "truth",
#'   pred_varname = "predicted",
#'   setthreshold = .3
#' )
#' dx_plot_gain(dx_obj)
dx_plot_gain <- function(dx_obj) {
  check_plot_input(dx_obj)
  data <- reachable_rank(dx_obj, origin = TRUE)

  dx_line_plot(
    data, "percentile", "gain",
    xlab = "\nPercentile of Population",
    ylab = "Gain (Fraction of Total Positives Captured)\n\n"
  ) +
    ggplot2::coord_fixed()
}

#' Plot Lift Curve
#'
#' Generates a Lift chart from a `dx` object. Lift charts are used to evaluate the performance
#' of binary classification models by comparing the results of using the model versus a random
#' selection. The Lift chart plots the ratio of the results obtained with the model to those
#' obtained by a random model, across different percentiles of the population.
#'
#' @param dx_obj A `dx` object, created with [dx()].
#' @return A `ggplot` object representing the Lift chart, which can be further customized as needed.
#' @export
#' @details
#' The Lift chart visualizes how much more likely we are to capture positive instances when using
#' the model's predictions compared to a random guess. The x-axis represents the percentile of the
#' population when ordered by the predicted probabilities, and the y-axis represents the lift, which
#' is calculated as the ratio of the cumulative gain at each percentile to the gain expected by chance.
#' A value greater than 1 indicates that the model is performing better than random, with higher
#' values representing better performance. A horizontal dashed line at y=1 represents the baseline
#' lift of a random model. The lift curve should ideally stay above this line to indicate that the
#' model has predictive power.
#'
#' With tied predictions, the curve only has points that a threshold can reach
#' (the end of each group of ties), joined by straight lines.
#'
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' dx_obj <- dx(
#'   data = dx_heart_failure,
#'   true_varname = "truth",
#'   pred_varname = "predicted",
#'   setthreshold = .3
#' )
#' dx_plot_lift(dx_obj)
dx_plot_lift <- function(dx_obj) {
  check_plot_input(dx_obj)
  # Lift is undefined at 0% of the population, so there is no origin
  dx_line_plot(
    reachable_rank(dx_obj), "percentile", "lift",
    xlab = "\nPercentile of Population", ylab = "Lift\n\n", color = "red"
  ) +
    # Lift of 1 for a random model
    ggplot2::geom_hline(yintercept = 1, linetype = "dashed", color = "gray")
}


#' Plot Kolmogorov-Smirnov Curve
#'
#' Generates a Kolmogorov-Smirnov (KS) plot from a `dx` object. The KS plot is a graphical
#' tool used to assess the discriminatory power of a binary classification model by visualizing
#' the difference between the cumulative distribution functions of the true positive rate (TPR)
#' and false positive rate (FPR) across different thresholds.
#'
#' @param dx_obj A `dx` object, created with [dx()].
#' @return A `ggplot` object representing the KS plot, which can be further customized as needed.
#' @export
#' @details
#' The KS plot displays two lines representing the cumulative TPR and FPR, with the x-axis showing
#' the prediction scores in descending order and the y-axis showing the cumulative proportion of
#' positive and negative instances. The point where the difference between the TPR and FPR is maximal
#' indicates the threshold with the highest potential for separating positive from negative instances.
#' This point is marked with a dashed vertical line on the plot, and the KS statistic, representing
#' the maximum distance between the two lines, is annotated on the plot. A higher KS statistic indicates
#' a model with better discriminatory ability. The ideal model would have a KS plot with the TPR line
#' close to the top-left corner and the FPR line close to the bottom-right corner, maximizing the distance
#' between the two lines.
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' dx_obj <- dx(
#'   data = dx_heart_failure,
#'   true_varname = "truth",
#'   pred_varname = "predicted",
#'   setthreshold = .3
#' )
#' dx_plot_ks(dx_obj)
dx_plot_ks <- function(dx_obj) {
  check_plot_input(dx_obj)
  data <- reachable_rank(dx_obj)

  long_data <- rbind(
    data.frame(Rate = data$cumulativeTPR, Type = "TPR", predprob = data$predprob),
    data.frame(Rate = data$cumulativeFPR, Type = "FPR", predprob = data$predprob)
  )

  # Calculate KS Statistic
  ks_statistic <- max(abs(data$cumulativeTPR - data$cumulativeFPR))

  ks_point <- which.max(abs(data$cumulativeTPR - data$cumulativeFPR))

  ggplot2::ggplot(long_data, ggplot2::aes(x = .data$predprob, y = .data$Rate, color = .data$Type)) +
    ggplot2::geom_line(linewidth = 1) +
    ggplot2::coord_fixed() +
    ggplot2::xlab("Prediction Score") +
    ggplot2::ylab("Cumulative Proportion") +
    ggplot2::geom_vline(xintercept = data$predprob[ks_point], linetype = "dashed") +
    ggplot2::annotate(
      "text",
      x = data$predprob[ks_point] + 0.02,
      y = 1,
      label = paste("KS =", round(ks_statistic, 2)),
      hjust = 0
    ) +
    ggplot2::scale_color_manual(values = c("TPR" = "blue", "FPR" = "red")) +
    ggplot2::theme_minimal()
}

#' Plot Precision-Recall Curve
#'
#' Plots a Precision-Recall (PR) curve from a `dx` object. The PR curve is a useful tool for
#' evaluating the performance of a binary classification model, especially in situations where
#' classes are imbalanced. It shows the trade-off between precision and recall for different
#' thresholds.
#'
#' @param dx_obj A `dx` object, created with [dx()].
#' @return A `ggplot` object representing the PR curve, which can be further customized as needed.
#' @export
#' @details
#' The PR curve is a plot that demonstrates the relationship between precision (the proportion
#' of true positive predictions among all positive predictions) and recall (the proportion of
#' true positive predictions among all actual positives), for each possible cut-off threshold.
#' A model with perfect performance would show a line that reaches the top-right corner of the
#' plot, indicating both high precision and recall.
#'
#' Between neighboring thresholds, the curve uses the interpolation of Davis and
#' Goadrich (2006) rather than a straight line: false positives are assumed to
#' increase in proportion to true positives, so precision follows a curve. This
#' matters mostly when predictions are tied. The curve runs from no predictions
#' positive to all predictions positive, and the area under it is the AUC-PR
#' from [dx_auc_pr()].
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' dx_obj <- dx(
#'   data = dx_heart_failure,
#'   true_varname = "truth",
#'   pred_varname = "predicted",
#'   setthreshold = .3
#' )
#' dx_plot_pr(dx_obj)
dx_plot_pr <- function(dx_obj) {
  check_plot_input(dx_obj)
  th <- dx_obj$thresholds
  curve <- pr_curve_counts(
    th$tp, th$fp,
    events = th$tp[1] + th$fn[1], n = nrow(dx_obj$data)
  )
  points <- pr_curve_points(curve$tp, curve$fp)

  dx_line_plot(points, "recall", "precision", xlab = "Recall", ylab = "Precision") +
    ggplot2::coord_fixed(ylim = c(0, 1))
}

#' Plot Predictive Values Against Prevalence
#'
#' Generates a plot of Positive Predictive Value (PPV) and Negative Predictive Value (NPV)
#' across a range of disease prevalences. This plot helps in understanding how the PPV and NPV
#' of a diagnostic test vary with the prevalence of the condition.
#'
#' @param dx_obj A `dx` object, created with [dx()].
#' @return A `ggplot` object representing the Predictive Value Plot.
#' @export
#' @details
#' The Predictive Value Plot visualizes how the Positive Predictive Value (PPV) and Negative
#' Predictive Value (NPV) of a test change with varying disease prevalence. Typically, as
#' prevalence increases, PPV increases while NPV decreases. This is because when a disease
#' is more common (higher prevalence), a positive test result is more likely to be a true
#' positive, thus increasing the PPV. Conversely, when the disease is less common (lower
#' prevalence), a negative test result is more likely to be a true negative, increasing the NPV.
#'
#' The impact of prevalence on PPV and NPV is a fundamental concept in medical testing, where
#' understanding the population's disease prevalence is crucial in interpreting test results.
#' For rare conditions, even tests with high sensitivity and specificity can have a low PPV,
#' meaning that most positive results are false positives. Similarly, for very common conditions,
#' the NPV can decrease, indicating that negative results become less reliable. This plot helps
#' in visualizing these relationships and is a valuable tool in the evaluation of diagnostic tests,
#' allowing healthcare professionals and researchers to anticipate how well a test will perform
#' in different scenarios.
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' dx_obj <- dx(
#'   data = dx_heart_failure,
#'   true_varname = "truth",
#'   pred_varname = "predicted",
#'   setthreshold = .3
#' )
#' dx_plot_predictive_value(dx_obj)
dx_plot_predictive_value <- function(dx_obj) {
  check_plot_input(dx_obj)
  prevalence <- dx_obj$prevalence

  plot_data <- stats::reshape(prevalence,
    varying = list(c("ppv", "npv")),
    v.names = "Value",
    timevar = "Measure",
    times = c("ppv", "npv"),
    direction = "long",
    idvar = "prevalence"
  )

  plot_data$Measure <- toupper(plot_data$Measure)


  ggplot2::ggplot(plot_data) +
    ggplot2::geom_line(
      ggplot2::aes(x = .data$prevalence, y = .data$Value, color = .data$Measure),
      linewidth = 1
    ) +
    ggplot2::scale_color_manual(values = c("#0057B8", "#E4002B")) +
    ggplot2::coord_fixed() +
    ggplot2::theme_minimal() +
    ggplot2::labs(
      x = "\nPrevalence",
      y = "Value\n\n"
    )
}

#' Plot Calibration Curve
#'
#' Generates a calibration plot to assess the calibration of predicted probabilities against observed outcomes.
#' The function plots the mean predicted probability against the observed proportion of positive outcomes
#' for different bins of predicted probabilities.
#'
#' @param dx_obj A `dx` object, created with [dx()].
#' @param bins A whole number of at least 1: the number of bins to divide the predicted probabilities into. Default is 10 (deciles).
#'
#' @return A `ggplot` object representing the calibration curve, which can be further customized as needed.
#'
#' @export
#'
#' @details
#' The calibration curve is an important diagnostic tool to understand how well a model's predicted probabilities
#' match the observed frequencies of the outcomes. A well-calibrated model will have a calibration curve that closely
#' follows the diagonal line y = x, indicating that the predicted probabilities are reflective of the true likelihood
#' of the event. The curve is constructed by dividing the predicted probabilities into `bins` number of bins and then
#' plotting the average predicted probability against the observed proportion of positive outcomes in each bin.
#' The number of bins can be adjusted to change the granularity of the calibration curve.
#'
#' A calibration curve that deviates significantly from the diagonal line indicates that the model may be under or overestimating
#' the probabilities. In such cases, calibration methods like isotonic regression or Platt scaling might be applied to adjust
#' the model's predicted probabilities.
#'
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' dx_obj <- dx(
#'   data = dx_heart_failure,
#'   true_varname = "truth",
#'   pred_varname = "predicted",
#'   setthreshold = .3
#' )
#' dx_plot_calibration(dx_obj)
dx_plot_calibration <- function(dx_obj, bins = 10) {
  check_plot_input(dx_obj)
  if (!is.numeric(bins) || length(bins) != 1 || is.na(bins) || bins < 1 || bins != round(bins)) {
    stop("bins should be a single whole number of at least 1", call. = FALSE)
  }
  predicted_probs <- dx_obj$data[[dx_obj$options$pred_varname]]
  true_labels <- dx_obj$data[[dx_obj$options$true_varname]]

  # Create bins for predicted probabilities
  prob_bins <- cut(predicted_probs, breaks = seq(0, 1, length.out = bins + 1), include.lowest = TRUE)

  # Aggregate data by bins to get mean predicted probability and observed proportion
  calibration_data <- stats::aggregate(cbind(predicted_probs, true_labels) ~ prob_bins, FUN = mean)
  names(calibration_data) <- c("prob_bins", "mean_predicted_prob", "observed_proportion")

  dx_line_plot(
    calibration_data, "mean_predicted_prob", "observed_proportion",
    xlab = "Mean Predicted Probability", ylab = "Observed Proportion"
  ) +
    # Diagonal line for perfect calibration
    ggplot2::geom_abline(intercept = 0, slope = 1, linetype = 2, color = "red")
}

#' Plot Decision Curve
#'
#' Generates a decision curve to visualize the net benefit of a binary
#' classification model across a specified range of threshold probabilities.
#' The decision curve shows the net benefit of using the model at different
#' threshold probabilities compared to the strategy of treating all or none.
#'
#' @param dx_obj A `dx` object, created with [dx()].
#' @param plot_range A numeric vector of length 2 specifying the lower and upper bounds, between 0 and 1, for the range of threshold probabilities to be plotted. Defaults to c(0.05, .95).
#'
#' @return A `ggplot` object representing the decision curve, which can be further customized as needed.
#'
#' @export
#'
#' @details
#' Decision Curve Analysis (DCA) is a method for evaluating and comparing the
#' clinical usefulness of prediction models by considering the clinical
#' consequences of decision making. The decision curve plots the net benefit of
#' using the model across a range of threshold probabilities for making a decision.
#' The net benefit is calculated as the proportion of true positives minus the
#' weighted proportion of false positives, where the weight is the ratio of the cost of
#' false positives relative to the benefit of true positives. This ratio is derived from
#' the threshold probability (Vickers & Elkin, 2006):
#' \deqn{Net Benefit = \frac{TP}{N} - Weight \times \frac{FP}{N}}
#' where Weight = Threshold / (1 - Threshold) and N is the total number of observations.
#' The threshold is the probability of the event, so with `poslabel = 0` it is
#' 1 minus the threshold on the predictions. Net benefit is calculated on an
#' even grid of thresholds across `plot_range` and at each distinct prediction,
#' so the curve is also drawn for models with few distinct predictions, such
#' as 0/1 classes.
#'
#' The decision curve will typically be compared against two
#' default strategies: treating all patients or treating none.
#' The net benefit is higher when the model's predictions provide a
#' clear advantage over these default strategies. A well-performing model
#' will have a decision curve that stays above the treat-none and treat-all
#' lines for a range of clinically relevant threshold probabilities.
#'
#' The 'plot_range' parameter allows limiting the analysis to a relevant range of thresholds,
#' avoiding the extremes where the net benefit calculation can become unstable or not clinically relevant.
#'
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' dx_obj <- dx(
#'   data = dx_heart_failure,
#'   true_varname = "truth",
#'   pred_varname = "predicted",
#'   setthreshold = .3
#' )
#' dx_plot_decision_curve(dx_obj)
dx_plot_decision_curve <- function(dx_obj, plot_range = c(0.05, .95)) {
  check_plot_input(dx_obj)
  if (!is.numeric(plot_range) || length(plot_range) != 2 || anyNA(plot_range) ||
    plot_range[1] < 0 || plot_range[2] > 1 || plot_range[1] >= plot_range[2]) {
    stop("plot_range should be two increasing numbers between 0 and 1", call. = FALSE)
  }
  poslabel <- dx_obj$options$poslabel
  truth <- pluck_truths(dx_obj)
  predprob <- pluck_probabilities(dx_obj)

  # Net benefit is plotted against the threshold probability of the event.
  # Predictions are probabilities of outcome 1, so with poslabel = 0 the
  # threshold on the predictions is 1 minus the event's threshold.
  to_event <- function(threshold) if (poslabel == 1) threshold else 1 - threshold

  # Net benefit changes with the threshold even between predictions, since the
  # weight on false positives changes, so use an even grid over the plot range.
  # Each prediction is added because the curve jumps there. This also covers
  # models with few distinct predictions, such as 0/1 classes.
  # The grid is built on the event scale and converted once, so its ends are
  # exactly the ends of the plot range.
  grid <- seq(plot_range[1], plot_range[2], length.out = 101)
  event_threshold <- c(grid, to_event(dx_obj$thresholds$threshold))
  thresholds <- c(to_event(grid), dx_obj$thresholds$threshold)
  duplicate <- duplicated(thresholds)
  thresholds <- thresholds[!duplicate]
  event_threshold <- event_threshold[!duplicate]
  # The weight is infinite at an event threshold of 1
  keep <- event_threshold >= plot_range[1] & event_threshold <= plot_range[2] &
    event_threshold < 1
  thresholds <- thresholds[keep]
  event_threshold <- event_threshold[keep]

  counts <- threshold_counts(predprob, truth, poslabel, thresholds = thresholds)
  n <- length(truth)
  weight <- event_threshold / (1 - event_threshold)
  data_for_plot <- data.frame(
    threshold = event_threshold,
    net_benefit = counts$tp / n - weight * counts$fp / n
  )
  data_for_plot <- data_for_plot[order(data_for_plot$threshold), ]

  prevalence <- dx_prevalence(dx_obj$cm, detail = "simple")

  # Net benefit when everyone is treated, and when no one is (always 0)
  data_for_plot$treat_all <- prevalence - (1 - prevalence) * data_for_plot$threshold / (1 - data_for_plot$threshold)
  data_for_plot$treat_none <- 0

  dx_line_plot(
    data_for_plot, "threshold", "net_benefit",
    xlab = "Threshold Probability", ylab = "Net Benefit"
  ) +
    ggplot2::geom_line(ggplot2::aes(y = .data$treat_all), color = "red", linetype = "dashed") +
    ggplot2::geom_line(ggplot2::aes(y = .data$treat_none), color = "green", linetype = "dashed")
}

#' Plot Youden's J Index Curve
#'
#' Generates a plot of Youden's J Index (Informedness) across a range of threshold
#' probabilities for a binary classification model. The curve shows how the trade-off
#' between sensitivity and specificity varies with the threshold.
#'
#' @param dx_obj A `dx` object, created with [dx()].
#'
#' @return A `ggplot` object representing the Youden's J Index curve, which can be
#' further customized as needed.
#'
#' @export
#'
#' @details
#' Youden's J Index is a summary measure of the diagnostic effectiveness of a biomarker
#' or test, defined as the maximum vertical distance between the ROC curve and the
#' diagonal line. It is calculated as \eqn{J = Sensitivity + Specificity - 1}, where a
#' higher Youden's J Index indicates a better test performance with a better trade-off
#' between sensitivity and specificity. The index varies between -1 and 1, where 0
#' indicates no better performance than random guessing and 1 indicates perfect performance.
#'
#' The curve plots the Youden's J Index against different threshold probabilities,
#' enabling the visualization of how model performance (in terms of the balance between
#' sensitivity and specificity) changes across thresholds. The peak of the curve
#' indicates the threshold with the optimal balance between sensitivity and specificity
#' according to the Youden's J Index.
#'
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' dx_obj <- dx(
#'   data = dx_heart_failure,
#'   true_varname = "truth",
#'   pred_varname = "predicted",
#'   setthreshold = .3
#' )
#' dx_plot_youden_j(dx_obj)
dx_plot_youden_j <- function(dx_obj) {
  check_plot_input(dx_obj)

  # Prepare data for plotting
  data_for_plot <- data.frame(
    threshold = dx_obj$thresholds$threshold,
    youden_j = dx_obj$thresholds$informedness
  )

  data_for_plot <- stats::na.omit(data_for_plot)


  dx_line_plot(
    data_for_plot, "threshold", "youden_j",
    xlab = "Threshold Probability", ylab = "Youden's J Index"
  )
}

#' Plot Cumulative Accuracy Profile (CAP) Curve
#'
#' Generates a Cumulative Accuracy Profile (CAP) Curve to evaluate and visualize the
#' performance of a binary classification model by comparing its cumulative accuracy
#' against that of perfect and random models.
#'
#' @param dx_obj A `dx` object, created with [dx()].
#'
#' @return A `ggplot` object representing the CAP Curve with actual, perfect, and random
#' model lines, allowing for further customization if desired.
#'
#' @export
#'
#' @details
#' The CAP Curve provides a visual representation of the effectiveness of a binary classification
#' model in ranking positive instances compared to two baseline strategies: a perfect model that
#' captures all positives immediately and a random model that captures positives uniformly at random.
#' The curve illustrates the cumulative percentage of captured positives (Y-axis) as a function of
#' the cumulative percentage of instances (X-axis).
#'
#' The function plots three lines:
#' - Actual Model: Represents the cumulative accuracy of the given model.
#' - Perfect Model: Represents the hypothetical scenario where all positive instances are ranked
#'   before any negative instances.
#' - Random Model: Represents the baseline scenario of randomly guessing the class.
#'
#' The CAP Curve is useful for understanding not just the accuracy but also the behavior of the
#' model across the entire range of classifications. It's particularly insightful for imbalanced
#' datasets where positive instances are rare or more critical.
#'
#' With tied predictions, the curve only has points that a threshold can reach
#' (the end of each group of ties), joined by straight lines. It starts at 0%.
#'
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' dx_obj <- dx(
#'   data = dx_heart_failure,
#'   true_varname = "truth",
#'   pred_varname = "predicted",
#'   setthreshold = .3
#' )
#' dx_plot_cap(dx_obj)
dx_plot_cap <- function(dx_obj) {
  check_plot_input(dx_obj)
  data <- reachable_rank(dx_obj, origin = TRUE)

  # Share of the population that are events. A perfect model captures every
  # event once that share is selected; a random model captures them evenly.
  prevalence <- dx_prevalence(dx_obj$cm, detail = "simple")

  long_data <- rbind(
    data.frame(x = data$percentile, y = data$gain, Model = "Actual Model", lt = "solid"),
    data.frame(x = c(0, prevalence, 1), y = c(0, 1, 1), Model = "Perfect Model", lt = "dotted"),
    data.frame(x = c(0, 1), y = c(0, 1), Model = "Random Model", lt = "dotted")
  )

  # Plotting the CAP curve
  ggplot2::ggplot(long_data, ggplot2::aes(x = .data$x, y = .data$y)) +
    ggplot2::geom_line(ggplot2::aes(color = .data$Model, linetype = .data$lt), linewidth = 1) +
    ggplot2::scale_color_manual(values = c("#0057B8", "darkgreen", "darkred")) +
    ggplot2::scale_linetype_identity() +
    ggplot2::coord_fixed() +
    ggplot2::labs(
      x = "Cumulative Percentage of Instances",
      y = "Cumulative Percentage of Captured Positives"
    ) +
    ggplot2::theme_minimal()
}

#' Plot Cost Curve
#'
#' @description
#' Generates and plots a cost curve for a binary classification model over a range of
#' thresholds, illustrating the total cost associated with different classification
#' thresholds based on specified costs for false positives, false negatives, true positives,
#' and true negatives.
#'
#' @param dx_obj A `dx` object, created with [dx()].
#' @param cfp Cost of a false positive.
#' @param cfn Cost of a false negative.
#' @param ctp Benefit (negative cost) of a true positive. Default is 0.
#' @param ctn Benefit (negative cost) of a true negative. Default is 0.
#'
#' @return A ggplot object representing the cost curve, displaying total cost on the
#' y-axis and classification threshold on the x-axis.
#'
#' @details
#' The cost curve represents the total cost associated with a binary classification model
#' as the classification threshold is varied. It is calculated as:
#' \deqn{Total Cost = CFP * FP + CFN * FN - CTP * TP - CTN * TN}
#' where FP, FN, TP, and TN are the counts of false positives, false negatives, true positives,
#' and true negatives at each threshold, respectively.
#'
#' The curve helps in identifying the optimal threshold that minimizes total cost or maximizes
#' overall benefit, considering the specific cost/benefit structure of different outcomes in
#' a particular application.
#'
#' Typically, the total cost will vary depending on the threshold, reflecting the trade-off
#' between reducing one type of error and increasing another. By adjusting the threshold,
#' users can determine the point at which the model provides the best balance according to
#' the specified cost matrix.
#'
#' @export
#'
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' dx_obj <- dx(
#'   data = dx_heart_failure,
#'   true_varname = "truth",
#'   pred_varname = "predicted",
#'   setthreshold = .3
#' )
#' dx_plot_cost(dx_obj, cfp = 1000, cfn = 8000)
dx_plot_cost <- function(dx_obj, cfp, cfn, ctp = 0, ctn = 0) {
  check_plot_input(dx_obj)
  thresholds <- dx_obj$thresholds

  # Calculate total cost at each threshold
  thresholds$total_cost <- cfp * thresholds$fp + cfn * thresholds$fn - ctp * thresholds$tp - ctn * thresholds$tn

  dx_line_plot(thresholds, "threshold", "total_cost", xlab = "Threshold", ylab = "Total Cost")
}

#' Plot Confusion Matrix with Metrics
#'
#' Creates a graphical representation of a confusion matrix from a `dx` object.
#' The plot displays the counts of true positives, false negatives, true negatives,
#' and false positives. Additionally, it annotates the plot with relevant performance
#' metrics such as Sensitivity, Specificity, PPV, and NPV, along with their
#' confidence intervals where applicable.
#'
#' @param dx_obj A `dx` object, created with [dx()].
#' @param levels A character vector of length 2 specifying the labels for negative
#' and positive classes, respectively. Defaults to c("-", "+").
#' @param palette A character vector of length 2 specifying the colors for the
#' low and high ends of the fill gradient used in the plot. Defaults to
#' c("#e5eef7", "#0057B8").
#' @return A `ggplot` object that represents the confusion matrix with additional
#' performance metrics.
#' @export
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' dx_obj <- dx(
#'   data = dx_heart_failure,
#'   true_varname = "truth",
#'   pred_varname = "predicted",
#'   setthreshold = .3
#' )
#' dx_plot_cm(dx_obj)
dx_plot_cm <- function(dx_obj, palette = c("#e5eef7", "#0057B8"), levels = c("-", "+")) {
  check_plot_input(dx_obj)
  if (length(levels) != 2) {
    stop("levels should have two labels, for the negative and positive classes", call. = FALSE)
  }

  metrics <- overall_measures(dx_obj)
  perfdf <- dx_obj$cm

  mat <- data.frame(
    truth = factor(c(0, 1, 0, 1)),
    predicted = factor(c(0, 0, 1, 1)),
    label = c("True Negative (TN)", "False Negative (FN)", "False Positive (FP)", "True Positive (TP)"),
    count = c(perfdf$tn, perfdf$fn, perfdf$fp, perfdf$tp)
  )

  cell_label <- function(label, measure) {
    paste0(label, "\n", metrics$summary[metrics$measure == measure])
  }
  sens_label <- cell_label("Sensitivity", "Sensitivity")
  spec_label <- cell_label("Specificity", "Specificity")
  npv_label <- cell_label(abbreviate_measure("Negative Predictive Value"), "Negative Predictive Value")
  ppv_label <- cell_label(abbreviate_measure("Positive Predictive Value"), "Positive Predictive Value")


  ggplot2::ggplot(mat, mapping = ggplot2::aes(x = .data$truth, y = .data$predicted)) +
    ggplot2::geom_tile(ggplot2::aes(fill = .data$count), colour = "white") +
    ggplot2::geom_text(ggplot2::aes(label = .data$count), vjust = 0, size = 6) +
    ggplot2::geom_text(ggplot2::aes(label = .data$label), vjust = 2, size = 6) +
    ggplot2::theme_bw() +
    ggplot2::scale_fill_gradient(low = palette[1], high = palette[2]) +
    ggplot2::scale_y_discrete(expand = c(0.2, 0), breaks = c(0, 1), labels = levels) +
    ggplot2::scale_x_discrete(expand = c(0.2, 0), breaks = c(0, 1), labels = levels) +
    ggplot2::theme(
      legend.position = "none",
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      panel.border = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(size = 20),
      axis.ticks = ggplot2::element_blank(),
      axis.title = ggplot2::element_text(size = 20)
    ) +
    ggplot2::annotate("text", x = 2, y = 2.55, vjust = 0, size = 5, label = sens_label, fontface = "italic") +
    ggplot2::annotate("text", x = 1, y = 2.55, vjust = 0, size = 5, label = spec_label, fontface = "italic") +
    ggplot2::annotate("text", x = 2.55, y = 2, hjust = 0, vjust = 1, size = 5, label = ppv_label, fontface = "italic") +
    ggplot2::annotate("text", x = 2.55, y = 1, hjust = 0, vjust = 1, size = 5, label = npv_label, fontface = "italic") +
    ggplot2::coord_cartesian(clip = "off", ylim = c(.8, 2.5), xlim = c(.8, 3)) +
    ggplot2::labs(x = "\nTruth", y = "Predicted\n")
}

#' Plot ROC Curve
#'
#' @description
#' Generates and plots the Receiver Operating Characteristic (ROC) curve for the binary classification model
#' represented by the given dx object. The ROC curve is a graphical representation of the trade-off between
#' the true positive rate (sensitivity) and the false positive rate (1 - specificity) at various threshold settings.
#'
#' @param dx_obj A `dx` object, created with [dx()].
#' @param curve_color Color of the ROC curve. Default is "#0057B8".
#' @param fill_color Color filled under the ROC curve. Use "transparent" for no fill. Default is "#cfcdcb".
#' @param text_color Color of the text included on the ROC curve. Default is "black".
#' @param add_text Logical; if TRUE, includes statistical annotations on the ROC curve. Default is TRUE.
#' @param add_ref_lines Logical; if TRUE, includes reference lines on the ROC curve. Default is TRUE.
#' @param add_fractions Logical; if TRUE, includes fraction details in text annotations. Default is TRUE.
#' @param axis_color Color of the x and y axis. Default is "#333333".
#' @param add_ref_circle Logical; if TRUE, includes a reference circle around the point of specified threshold. Default is TRUE.
#' @param ref_lines_color Color for reference lines. Default is "#8a8887".
#' @param circle_ref_color Color of the reference circle. Default is "#E4002B".
#' @param summary_stats Which statistics to include on the ROC curve, in the order given. Either a vector of
#'   integers, the row numbers of the overall measures in `as.data.frame(dx_obj)`, or a character vector of
#'   measure names, such as `c("AUC ROC", "Sensitivity", "PPV")`. Names can be full names or abbreviations
#'   (see [dx_abbreviations]). Default is c(1, 2, 3, 4, 5, 6, 7, 8).
#' @param filename File name to create on disk using `ggplot2::ggsave`. If left NA, no file will be created.
#' @param abbreviate Logical; if TRUE, the text annotations use abbreviations of the measure names where there
#'   is one, such as "PPV" (see [dx_abbreviations]). This helps the text fit under the curve. Default is FALSE.
#'
#' @return A ggplot object representing the ROC curve, allowing for further customization if desired.
#'
#' @details
#' The ROC curve is a widely used tool for diagnosing the performance of binary classification models. It plots the true positive
#' rate (sensitivity) against the false positive rate (1 - specificity) for various thresholds. A model with perfect discrimination
#' (no overlap in the two distributions) has an ROC curve that passes through the upper left corner (100% sensitivity, 100% specificity).
#' Therefore the closer the ROC curve is to the upper left corner, the higher the overall accuracy of the test.
#' With `poslabel = 0`, sensitivity and specificity are for outcome 0 as the event, so the curve
#' is drawn for that event and the reference circle marks the threshold on it.
#'
#' `dx_plot_roc()` allows for extensive customization of the ROC curve, including color schemes, reference lines, text annotations,
#' and more, to accommodate a variety of visualization needs and preferences.
#'
#' The area under the ROC curve (AUC) provides a single scalar value summarizing the performance of the test. The AUC can be interpreted as
#' the probability that a classifier will rank a randomly chosen positive instance higher than a randomly chosen negative instance.
#'
#' The function also provides options to include a reference circle at a specific threshold point, reference lines indicating a 45-degree
#' line (chance line) and lines for the chosen threshold's specificity and sensitivity, and fill color under the curve.
#'
#' @export
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' dx_obj <- dx(
#'   data = dx_heart_failure,
#'   true_varname = "truth",
#'   pred_varname = "predicted",
#'   threshold_range = c(.1, .2, .3),
#'   setthreshold = .3,
#'   grouping_variables = c("AgeGroup", "Sex", "AgeSex")
#' )
#' dx_plot_roc(dx_obj)
dx_plot_roc <- function(dx_obj, curve_color = "#0057B8", fill_color = "#cfcdcb",
                        text_color = "black", add_text = TRUE, add_ref_lines = TRUE,
                        add_fractions = TRUE, axis_color = "#333333",
                        add_ref_circle = TRUE, ref_lines_color = "#8a8887",
                        circle_ref_color = "#E4002B",
                        summary_stats = c(1, 2, 3, 4, 5, 6, 7, 8), filename = NA,
                        abbreviate = FALSE) {
  check_plot_input(dx_obj)
  check_flag(abbreviate, "abbreviate")
  measures <- overall_measures(dx_obj)
  sensdf <- measures$estimate[measures$measure == "Sensitivity"]
  specdf <- measures$estimate[measures$measure == "Specificity"]

  auc_df <- roc_curve_df(dx_obj)

  # Shade the area under the curve, which equals the AUC
  area_df <- rbind(auc_df, data.frame(specificity = 0, sensitivity = 0))

  p <- ggplot2::ggplot(auc_df) +
    ggplot2::geom_polygon(
      data = area_df,
      ggplot2::aes(.data$specificity, .data$sensitivity),
      fill = fill_color,
      colour = NA,
      alpha = 0.5
    ) +
    ggplot2::geom_path(
      ggplot2::aes(.data$specificity, .data$sensitivity),
      color = curve_color,
      linewidth = 1
    ) +
    roc_axes(axis_color)


  if (add_ref_lines) {
    p <- p +
      ggplot2::annotate(
        "segment",
        x = 1, y = 0, xend = 0, yend = 1,
        linewidth = .2,
        linetype = "dotted",
        color = ref_lines_color
      ) +
      # horizontal line
      ggplot2::annotate(
        "segment",
        x = 0, xend = 1.05, y = sensdf, yend = sensdf,
        linewidth = .2,
        linetype = "dashed",
        color = ref_lines_color
      ) +
      # vertical line
      ggplot2::annotate(
        "segment",
        x = specdf, xend = specdf, y = 0, yend = 1.05,
        linewidth = .2,
        linetype = "dashed",
        color = ref_lines_color
      )
  }

  if (add_ref_circle) {
    p <- p +
      ggplot2::annotate(
        "point",
        x = specdf, y = sensdf,
        fill = NA,
        size = 6,
        shape = 1,
        stroke = 1,
        color = circle_ref_color
      )
  }

  if (add_text) {
    if (is.character(summary_stats)) {
      # Measure names, in full or abbreviated
      rows <- match(expand_measure(summary_stats), measures$measure)
      if (anyNA(rows)) {
        stop(paste0(
          "summary_stats has names that are not measures: ",
          paste(unique(summary_stats[is.na(rows)]), collapse = ", "),
          ". Use names from the measure column of as.data.frame(dx_obj), or their abbreviations."
        ), call. = FALSE)
      }
      summary_stats <- rows
    } else if (!is.numeric(summary_stats) || anyNA(summary_stats) ||
      any(summary_stats < 1 | summary_stats > nrow(measures) | summary_stats != round(summary_stats))) {
      stop(paste0(
        "summary_stats should be measure names or whole numbers between 1 and ", nrow(measures),
        ", the rows of the overall measures in as.data.frame(dx_obj)"
      ), call. = FALSE)
    }
    summary_stats <- unique(summary_stats)
    location_vector <- text_positions(length(summary_stats))

    diagsummary_resultsdf <- measures[, setdiff(names(measures), c("variable", "label"))]

    # Show the statistics in the order requested
    diagsummary_resultsdf <- diagsummary_resultsdf[summary_stats, ]

    diagsummary_resultsdf$numden <- ifelse(
      !add_fractions | nchar(diagsummary_resultsdf$fraction) == 0,
      "",
      paste0(" (", diagsummary_resultsdf$fraction, ")")
    )

    diagsummary_resultsdf$y <- location_vector

    measure_names <- diagsummary_resultsdf$measure
    if (abbreviate) {
      measure_names <- abbreviate_measure(measure_names)
    }
    diagsummary_resultsdf$label <- paste0(measure_names, ":  ", diagsummary_resultsdf$summary, diagsummary_resultsdf$numden)


    p <- p +
      ggplot2::geom_text(
        data = diagsummary_resultsdf,
        mapping = ggplot2::aes(x = .05, y = .data$y, label = .data$label, hjust = 1),
        color = text_color
      )
  }

  if (!is.na(filename)) {
    ggplot2::ggsave(
      plot = p,
      filename = filename,
      height = 8,
      width = 8,
      units = "in",
      dpi = 600
    )
  }

  p
}

#' Theme used for dx_roc
#' @noRd
dx_roc_ggtheme <- function() {
  font <- "Helvetica"
  ggplot2::theme(
    plot.title = ggplot2::element_text(
      family = font,
      size = 22,
      face = "bold",
      color = "#222222"
    ),
    plot.subtitle = ggplot2::element_text(
      family = font,
      size = 16,
      margin = ggplot2::margin(9, 0, 9, 0)
    ),
    plot.caption = ggplot2::element_blank(),
    axis.text = ggplot2::element_text(
      family = font,
      size = 14,
      color = "#222222"
    ),
    axis.text.x = ggplot2::element_text(margin = ggplot2::margin(5, b = 10)),
    axis.ticks = ggplot2::element_blank(),
    axis.line = ggplot2::element_blank(),
    panel.grid.minor = ggplot2::element_blank(),
    panel.grid.major = ggplot2::element_blank(),
    panel.background = ggplot2::element_blank(),
    strip.background = ggplot2::element_rect(fill = "white"),
    strip.text = ggplot2::element_text(size = 22, hjust = 0),
    axis.title = ggplot2::element_text(size = 14)
  )
}

#' Plot Predicted Probabilities
#'
#' @description
#' Generates a plot showing the distribution of predicted probabilities.
#' Offers options to show as a histogram or density plot.
#'
#' @param dx_obj A `dx` object, created with [dx()].
#' @param plot_type Character string specifying the type of plot: "histogram" or "density".
#' @param bins Optional; number of bins for the histogram (relevant if plot_type = "histogram"). If `NULL` (default), ggplot2 chooses.
#' @param fill_color Color to fill the bars or density plot.
#' @return A ggplot object representing the distribution of predicted probabilities.
#' @export
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' dx_obj <- dx(
#'   data = dx_heart_failure,
#'   true_varname = "truth",
#'   pred_varname = "predicted",
#'   setthreshold = .3
#' )
#' dx_plot_probabilities(dx_obj, plot_type = "histogram", bins = 30)
#' dx_plot_probabilities(dx_obj, plot_type = "density")
#'
dx_plot_probabilities <- function(dx_obj, plot_type = "histogram", bins = NULL, fill_color = "#0057B8") {
  check_plot_input(dx_obj)
  density <- NULL # Dummy definition to avoid R CMD check warnings
  plot_type <- match.arg(plot_type, c("histogram", "density"))

  # Prepare data for plotting
  data <- data.frame(Predictions = dx_obj$data[[dx_obj$options$pred_varname]])

  # Create the plot based on the specified type
  p <- ggplot2::ggplot(data, ggplot2::aes(x = .data$Predictions, y = ggplot2::after_stat(density)))

  if (plot_type == "histogram") {
    p <- p + ggplot2::geom_histogram(bins = bins, fill = fill_color)
  } else if (plot_type == "density") {
    p <- p + ggplot2::geom_density(fill = fill_color, alpha = 0.7)
  }

  p <- p + ggplot2::labs(
    x = "Predicted Probability",
    y = "Density"
  ) +
    ggplot2::theme_minimal()

  return(p)
}


#' Plot Diagnostic Measures across Thresholds
#'
#' Generates a line plot to visualize various diagnostic measures across different
#' threshold values for a binary classification model. This visualization can help in
#' selecting an optimal threshold based on the trade-offs between different measures.
#'
#' @param dx_obj A `dx` object, created with [dx()].
#'
#' @return A `ggplot` object representing the diagnostic measures across thresholds
#'         with the ability to further customize if desired.
#'
#' @export
#'
#' @details
#' The function plots multiple lines representing different diagnostic measures such
#' as NPV, PPV, sensitivity, specificity, and F1 score across a range of threshold
#' values. Each line corresponds to a specific metric, illustrating how the measure
#' changes as the classification threshold is varied. A vertical dashed line indicates
#' the set threshold in the `dx` object for reference.
#'
#' This plot is particularly useful for understanding the behavior of a classifier
#' under different operating conditions and for identifying a threshold that balances
#' the trade-offs between various measures according to the specific needs of the
#' application.
#'
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' dx_obj <- dx(
#'   data = dx_heart_failure,
#'   true_varname = "truth",
#'   pred_varname = "predicted",
#'   setthreshold = .3
#' )
#' dx_plot_thresholds(dx_obj)
dx_plot_thresholds <- function(dx_obj) {
  check_plot_input(dx_obj)
  thresholds <- dx_obj$thresholds

  measures <- c(
    "npv", "ppv", "sensitivity", "specificity", "f1"
  )

  data_list <- lapply(measures, function(m) {
    data.frame(
      threshold = thresholds$threshold,
      metric = m,
      measure = thresholds[[m]]
    )
  })

  res <- do.call(rbind, data_list)
  res <- stats::na.omit(res)


  ggplot2::ggplot(res) +
    ggplot2::geom_vline(
      xintercept = dx_obj$options$setthreshold,
      linetype = "dashed",
      color = "gray"
    ) +
    ggplot2::geom_line(
      ggplot2::aes(x = .data$threshold, y = .data$measure, color = .data$metric),
      linewidth = 1
    ) +
    ggplot2::theme_minimal() +
    ggplot2::labs(x = "Threshold", y = "Measure", color = "Metric")
}

#' Plot ROC Curves for Multiple Models
#'
#' Generates Receiver Operating Characteristic (ROC) curves for multiple models
#' and overlays them for comparison. Optionally, it adds text annotations with each
#' model's Area Under the ROC Curve (AUC) and DeLong's test results for the
#' differences between them.
#'
#' @param dx_comp A `dx_compare` object, created with [dx_compare()].
#' @param add_text Logical, whether to add the AUCs and DeLong's test results as text
#'                annotations on the plot. Defaults to TRUE.
#' @param axis_color Color of the axes lines, specified as a color name or hex code.
#'                   Defaults to "#333333".
#' @param text_color Color of the text annotations, specified as a color name or hex code.
#'                   Defaults to "black".
#'
#' @return A ggplot object representing the ROC curves for the models included in the
#'         `dx_comp` object. Each model's ROC curve is color-coded, and the plot
#'         includes annotations for the AUCs and DeLong's test if `add_text` is TRUE.
#'
#' @details This function is a visualization tool that plots ROC curves for multiple
#'          models to facilitate comparison. It uses DeLong's test to statistically
#'          compare AUC values and, if desired, annotates the plot with the results.
#'
#'          The annotations show the AUC of each model with its 95% confidence
#'          interval, followed by one line for each pair of models with the
#'          difference in AUC (first model minus second), its 95% confidence
#'          interval when [dx_delong()] returns one, and the p-value from DeLong's test.
#'
#' @examplesIf requireNamespace("ggplot2", quietly = TRUE)
#' dx_glm <- dx(data = dx_heart_failure, true_varname = "truth", pred_varname = "predicted")
#' dx_rf <- dx(data = dx_heart_failure, true_varname = "truth", pred_varname = "predicted_rf")
#' dx_list <- list(dx_glm, dx_rf)
#' dx_comp <- dx_compare(dx_list, paired = TRUE)
#' dx_plot_rocs(dx_comp)
#' @seealso [dx_compare()] to generate the required input object.
#'          [dx_delong()] for details on DeLong's test used in comparisons.
#' @export
dx_plot_rocs <- function(dx_comp, add_text = TRUE, axis_color = "#333333", text_color = "black") {
  check_plot_input(dx_comp, "dx_compare")
  delong <- dx_comp$tests
  delong <- delong[delong$test == "DeLong's test for ROC curves", ]

  models <- names(dx_comp$dx_list)
  df <- do.call(rbind, lapply(models, function(m) {
    curve <- roc_curve_df(dx_comp$dx_list[[m]])
    curve$model <- m
    curve
  }))

  p <- ggplot2::ggplot(df) +
    ggplot2::geom_path(
      ggplot2::aes(.data$specificity, .data$sensitivity, color = .data$model),
      linewidth = 1
    ) +
    roc_axes(axis_color) +
    ggplot2::labs(color = "Model") +
    ggplot2::theme(legend.position = "bottom")


  if (add_text) {
    labels <- rocs_text(dx_comp$dx_list, delong)
    text_df <- data.frame(y = text_positions(length(labels)), label = labels)

    p <- p +
      ggplot2::geom_text(
        data = text_df,
        mapping = ggplot2::aes(x = .05, y = .data$y, label = .data$label, hjust = 1),
        color = text_color
      )
  }

  return(p)
}

# Lines of text for dx_plot_rocs(): the AUC of each model, then the difference
# in AUC and DeLong p-value for each pair
rocs_text <- function(dx_list, delong) {
  aucs <- vapply(dx_list, function(dx_obj) {
    measures <- overall_measures(dx_obj)
    measures$summary[measures$measure == "AUC ROC"]
  }, character(1))

  c(
    paste0(names(dx_list), " AUC: ", aucs),
    paste0(delong$models, ": ", delong$summary, ", ", sapply(delong$p_value, format_pvalue))
  )
}

# ROC curve points from pROC, so the curve matches the AUC (including
# direction and tied predictions)
roc_curve_df <- function(dx_obj) {
  sens <- dx_obj$roc$sensitivities
  spec <- dx_obj$roc$specificities

  # pROC treats outcome 1 as the case. With poslabel = 0, sensitivity for the
  # event is specificity for outcome 1 and vice versa, so swap them (and
  # reverse the order to keep the same path direction). The AUC is unchanged.
  if (dx_obj$options$poslabel == 0) {
    return(data.frame(specificity = rev(sens), sensitivity = rev(spec)))
  }
  data.frame(specificity = spec, sensitivity = sens)
}

# One curve with axis labels and the minimal theme, shared by several plots
dx_line_plot <- function(data, x, y, xlab, ylab, color = "#0057B8") {
  ggplot2::ggplot(data, ggplot2::aes(x = .data[[x]], y = .data[[y]])) +
    ggplot2::geom_line(color = color, linewidth = 1) +
    ggplot2::xlab(xlab) +
    ggplot2::ylab(ylab) +
    ggplot2::theme_minimal()
}

# Axes, theme, and labels shared by the ROC plots
roc_axes <- function(axis_color) {
  list(
    ggplot2::scale_x_reverse(),
    ggplot2::geom_hline(yintercept = 0, linewidth = 1, colour = axis_color),
    ggplot2::geom_vline(xintercept = 1.05, linewidth = 1, colour = axis_color),
    ggplot2::coord_fixed(),
    dx_roc_ggtheme(),
    ggplot2::labs(x = "\nSpecificity", y = "Sensitivity\n\n")
  )
}

# Heights for lines of text stacked up from the bottom of a ROC plot
text_positions <- function(n) {
  seq(0.05 + (n - 1) * 0.05, 0.05, -0.05)
}

# Overall measures at setthreshold
overall_measures <- function(dx_obj) {
  as.data.frame(dx_obj, variable = "Overall", thresh = dx_obj$options$setthreshold)
}

# Rows of dx$rank that a threshold can reach (the last row of each group of
# tied predictions), optionally starting from 0% of the population
reachable_rank <- function(dx_obj, origin = FALSE) {
  data <- dx_obj$rank[dx_obj$rank$reachable, ]
  if (origin) {
    data <- rbind(
      data.frame(percentile = 0, gain = 0),
      as.data.frame(data)[c("percentile", "gain")]
    )
  }
  data
}


# Check the object passed to a plot function, and that ggplot2 is installed
check_plot_input <- function(x, class = "dx") {
  calling_func <- function_label(tryCatch(sys.call(-1)[[1]], error = function(e) NULL))
  if (!inherits(x, class)) {
    stop(paste0(
      if (is.na(calling_func)) "This function" else backtick(calling_func),
      " needs a `", class, "` object, created with `", class, "()`"
    ), call. = FALSE)
  }
  check_package("ggplot2", calling_func = calling_func)
  # Suggested package versions aren't enforced when a package is installed
  if (utils::packageVersion("ggplot2") < "3.4.0") {
    stop(paste0(
      if (is.na(calling_func)) "This function" else backtick(calling_func),
      " needs ggplot2 3.4.0 or later (version ", utils::packageVersion("ggplot2"),
      " is installed)."
    ), call. = FALSE)
  }
}
