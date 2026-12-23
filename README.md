

<!-- README.md is generated from README.qmd. Please edit that file -->

# plotshap

<!-- badges: start -->

<!-- badges: end -->

Visualization functions for **SHAP** (**SH**apley **A**dditive
ex**P**lanations) values, including:

- Bar plot of feature & interaction importance:
  `plot_shap_vi()`/`plot_shap_vint()`
- Heat map of interaction importance: `plot_shap_heatmap()`
- SHAP summary plot: `plot_shap_summary()`
- SHAP waterfall plot: `plot_shap_waterfall()`
- SHAP dependence plot: `plot_shap_dependence()`

## Installation

You can install the development version of `{plotshap}` from GitHub
with:

``` r
pak::pak("darentsai/plotshap")
```

## Examples

- [Explaining an XGBoost Prognostic Model for Pancreatic
  Cancer](https://darentsai.github.io/SurvPancreas/doc/analysis1)
