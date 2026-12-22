# Plot ROC Curves for Multiple Models

Generates Receiver Operating Characteristic (ROC) curves for multiple
models and overlays them for comparison. Optionally, it adds text
annotations with each model's Area Under the ROC Curve (AUC) and
DeLong's test results for the differences between them.

## Usage

``` r
dx_plot_rocs(
  dx_comp,
  add_text = TRUE,
  axis_color = "#333333",
  text_color = "black"
)
```

## Arguments

- dx_comp:

  A `dx_compare` object, created with
  [`dx_compare()`](https://overdodactyl.github.io/diagnosticSummary/reference/dx_compare.md).

- add_text:

  Logical, whether to add the AUCs and DeLong's test results as text
  annotations on the plot. Defaults to TRUE.

- axis_color:

  Color of the axes lines, specified as a color name or hex code.
  Defaults to "#333333".

- text_color:

  Color of the text annotations, specified as a color name or hex code.
  Defaults to "black".

## Value

A ggplot object representing the ROC curves for the models included in
the `dx_comp` object. Each model's ROC curve is color-coded, and the
plot includes annotations for the AUCs and DeLong's test if `add_text`
is TRUE.

## Details

This function is a visualization tool that plots ROC curves for multiple
models to facilitate comparison. It uses DeLong's test to statistically
compare AUC values and, if desired, annotates the plot with the results.

         The annotations show the AUC of each model with its 95% confidence
         interval, followed by one line for each pair of models with the
         difference in AUC (first model minus second), its 95% confidence
         interval when [dx_delong()] returns one, and the p-value from DeLong's test.

## See also

[`dx_compare()`](https://overdodactyl.github.io/diagnosticSummary/reference/dx_compare.md)
to generate the required input object.
[`dx_delong()`](https://overdodactyl.github.io/diagnosticSummary/reference/dx_delong.md)
for details on DeLong's test used in comparisons.

## Examples

``` r
dx_glm <- dx(data = dx_heart_failure, true_varname = "truth", pred_varname = "predicted")
dx_rf <- dx(data = dx_heart_failure, true_varname = "truth", pred_varname = "predicted_rf")
dx_list <- list(dx_glm, dx_rf)
dx_comp <- dx_compare(dx_list, paired = TRUE)
dx_plot_rocs(dx_comp)
```
