#' Heat map of SHAP interaction importance
#'
#' @param shap_int description
#' @param intercept description
#' @param varlab description
#' @param colors description
#' @param border description
#' @param legend.frame description
#' @param lim_squish description
#'
#' @export
#'
plot_shap_heatmap <- function(shap_int, intercept = "(Intercept)", varlab = waiver(),
                              colors = grDevices::hcl.colors(20, "Inferno", rev = TRUE),
                              border = "black", legend.frame = "black", lim_squish = 0.8) {

  vint <- vint_shap(shap_int)
  vint <- vint[rownames(vint) != intercept, colnames(vint) != intercept]
  diag(vint) <- NA
  upper <- max(vint, na.rm = TRUE) * lim_squish

  ggplot(vint2long(vint, full = TRUE), aes(x = Var1, y = Var2)) +
    geom_tile(aes(fill = score), color = border) +
    scale_x_discrete(position = "top", expand = c(0, 0), labels = varlab) +
    scale_y_discrete(limits = rev, expand = c(0, 0), labels = varlab) +
    scale_fill_gradientn(colours = colors,
                         limits = c(NA, upper), oob = scales::oob_squish,
                         guide = guide_colorbar(frame.colour = legend.frame, ticks.colour = legend.frame),
                         name = "Mean(|SHAP interaction value|)") +
    theme(aspect.ratio = 1,
          legend.position = "bottom",
          legend.title = element_text(hjust = 0.5),
          legend.title.position = "bottom",
          legend.key.width  = unit(2.5, "lines"),
          legend.key.height  = unit(0.5, "lines"),
          axis.title = element_blank(),
          axis.ticks = element_blank(),
          axis.text.x.top = element_text(angle = 90, hjust = 0, vjust = 0.5),
          panel.border = element_rect(colour = border))
}
