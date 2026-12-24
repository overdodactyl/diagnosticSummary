# Abbreviations for measures

Measures are named in full in the `measure` column of results, such as
"Positive Predictive Value". Functions with an `abbreviate` argument can
show the abbreviations below instead, which is useful where space is
limited, such as the text on
[`dx_plot_roc()`](https://overdodactyl.github.io/diagnosticSummary/reference/dx_plot_roc.md).

## Details

|                                               |                         |
|-----------------------------------------------|-------------------------|
| Measure                                       | Abbreviation            |
| Positive Predictive Value                     | PPV                     |
| Negative Predictive Value                     | NPV                     |
| Positive Predictive Value (Target Prevalence) | PPV (Target Prevalence) |
| Negative Predictive Value (Target Prevalence) | NPV (Target Prevalence) |
| Odds Ratio                                    | OR                      |
| F1 Score                                      | F1                      |
| F2 Score                                      | F2                      |
| False Negative Rate                           | FNR                     |
| False Positive Rate                           | FPR                     |
| False Discovery Rate                          | FDR                     |
| Matthews Correlation Coefficient              | MCC                     |
| No Information Rate                           | NIR                     |
| Cohen's Kappa                                 | Kappa                   |

Other F-beta scores from
[`dx_fbeta()`](https://overdodactyl.github.io/diagnosticSummary/reference/dx_fbeta.md)
are abbreviated in the same way as F1 and F2. Measures that are not
listed keep their full names.

Abbreviations only change what is displayed. Results always store the
full names, and arguments that select measures by name accept either
form.

Abbreviations can be shown by
[`summary.dx()`](https://overdodactyl.github.io/diagnosticSummary/reference/summary.dx.md),
[`as.data.frame.dx()`](https://overdodactyl.github.io/diagnosticSummary/reference/as.data.frame.dx.md),
[`summary.dx_itd()`](https://overdodactyl.github.io/diagnosticSummary/reference/summary.dx_itd.md),
[`as.data.frame.dx_itd()`](https://overdodactyl.github.io/diagnosticSummary/reference/as.data.frame.dx_itd.md),
[`dx_plot_roc()`](https://overdodactyl.github.io/diagnosticSummary/reference/dx_plot_roc.md),
and
[`dx_plot_forest()`](https://overdodactyl.github.io/diagnosticSummary/reference/dx_plot_forest.md).

## Examples

``` r
dx_obj <- dx(
  data = dx_heart_failure,
  true_varname = "truth",
  pred_varname = "predicted",
  setthreshold = .3
)
summary(dx_obj, variable = "Overall", abbreviate = TRUE)
#> 
#> 
#> Table: Threshold= 0.3
#> 
#> |variable |label   |measure                                   |summary              |
#> |:--------|:-------|:-----------------------------------------|:--------------------|
#> |Overall  |Overall |AUC ROC                                   |0.904 (0.864, 0.943) |
#> |Overall  |Overall |Accuracy                                  |79.3% (73.9%, 84.1%) |
#> |Overall  |Overall |Sensitivity                               |84.7% (76.0%, 91.2%) |
#> |Overall  |Overall |Specificity                               |76.1% (68.8%, 82.4%) |
#> |Overall  |Overall |PPV                                       |68.0% (59.0%, 76.2%) |
#> |Overall  |Overall |NPV                                       |89.2% (82.8%, 93.8%) |
#> |Overall  |Overall |LRT+                                      |3.54 (2.66, 4.71)    |
#> |Overall  |Overall |LRT-                                      |0.20 (0.13, 0.32)    |
#> |Overall  |Overall |OR                                        |17.59 (9.12, 33.94)  |
#> |Overall  |Overall |F1                                        |0.75                 |
#> |Overall  |Overall |F2                                        |0.81                 |
#> |Overall  |Overall |Prevalence                                |37.5% (31.7%, 43.7%) |
#> |Overall  |Overall |FNR                                       |15.3% (8.8%, 24.0%)  |
#> |Overall  |Overall |FPR                                       |23.9% (17.6%, 31.2%) |
#> |Overall  |Overall |FDR                                       |32.0% (23.8%, 41.0%) |
#> |Overall  |Overall |AUC PR                                    |0.873                |
#> |Overall  |Overall |Kappa                                     |0.58 (0.48, 0.68)    |
#> |Overall  |Overall |MCC                                       |0.59                 |
#> |Overall  |Overall |Balanced Accuracy                         |0.80                 |
#> |Overall  |Overall |Informedness                              |0.61                 |
#> |Overall  |Overall |Markedness                                |0.57                 |
#> |Overall  |Overall |G-mean                                    |0.80                 |
#> |Overall  |Overall |Fowlkes-Mallows Index                     |0.76                 |
#> |Overall  |Overall |Brier Score                               |0.114                |
#> |Overall  |Overall |Pearson's Chi-squared (Yates' correction) |p<0.01               |
#> |Overall  |Overall |Fisher's Exact                            |p<0.01               |
#> |Overall  |Overall |G-Test                                    |p<0.01               |

# Measures can be selected by either name
summary(dx_obj, variable = "Overall", measure = c("PPV", "Negative Predictive Value"))
#> 
#> 
#> Table: Threshold= 0.3
#> 
#> |variable |label   |measure                   |summary              |
#> |:--------|:-------|:-------------------------|:--------------------|
#> |Overall  |Overall |Positive Predictive Value |68.0% (59.0%, 76.2%) |
#> |Overall  |Overall |Negative Predictive Value |89.2% (82.8%, 93.8%) |
```
