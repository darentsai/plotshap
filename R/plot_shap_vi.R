#' Bar plots of SHAP feature importance and interaction importance
#'
#' @param shap description
#' @param shap_int description
#' @param top_n description
#' @param fill description
#' @param width description
#' @param varlab description
#' @param sep description
#'
#' @export
#'
plot_shap_vi <- function(shap, top_n = 10, fill = "skyblue", width = 0.7, varlab = waiver()) {
  ggplot(tibble::enframe(vi_shap(shap)[seq_len(top_n)], "var", "score")) +
    geom_col(aes(x = score, y = stats::reorder(var, score)), fill = fill, width = width) +
    scale_y_discrete(labels = varlab) +
    labs(x = "Mean(|SHAP value|)", y = NULL)
}

#' @export
#' @rdname plot_shap_vi
#'
plot_shap_vint <- function(shap_int, top_n = 10, fill = "skyblue", width = 0.7, varlab = NULL, sep = "-") {
  vint_long <- vint2long(vint_shap(shap_int)) %>%
    slice_max(score, n = top_n)

  lab <- rlang::set_names(as.character(unique(unlist(vint_long[c("Var1", "Var2")]))))
  varlab <- c(varlab, lab)
  varlab <- varlab[!duplicated(names(varlab))]

  vint_long <- vint_long %>%
    mutate(across(Var1:Var2, ~ varlab[as.character(.x)])) %>%
    unite(var_pair, 1:2, sep = sep)

  ggplot(vint_long) +
    geom_col(aes(x = score, y = stats::reorder(var_pair, score)),
             fill = fill, width = width) +
    labs(x = "Mean(|SHAP interaction value|)", y = NULL) +
    theme(panel.border = element_blank(),
          axis.line = element_line(color = 'black'))
}
