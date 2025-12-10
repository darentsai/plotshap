#' SHAP summary plot
#'
#' @param data description
#' @param shap description
#' @param top_n description
#' @param na.rm description
#' @param varlab description
#' @param colors description
#' @param size description
#' @param alpha description
#' @param maxwidth description
#' @param adjust description
#' @param hjitter description
#' @param vjitter description
#' @param colorbar description
#' @param plot.vi description
#' @param vi.fill description
#' @param vi.width description
#' @param lim_squish description
#' @param order_by_val description
#'
#' @export
#'
plot_shap_summary <- function(data, shap, top_n = 10, na.rm = TRUE, varlab = waiver(),
                              colors = shap.colors(20), size = 1, alpha = 0.5,
                              maxwidth = 1, adjust = 0.5, hjitter = 0, vjitter = 0.01,
                              colorbar = TRUE, plot.vi = TRUE, vi.fill = "skyblue", vi.width = 0.7,
                              lim_squish = c(0.01, 0.99), order_by_val = NULL) {

  data.prep <- shap_prep(data, shap, top_n, lim_squish)
  if(na.rm) data.prep <- subset(data.prep, !is.na(value))
  x.radius <- if(plot.vi) max(data.prep$shap) # align to right
  else max(abs(data.prep$shap)) # symmetric
  catvar <- names(which(!sapply(data, is.numeric)))

  data.prep <-  data.prep %>%
    mutate(grp = ifelse(variable %in% setdiff(catvar, order_by_val),
                        paste(variable, value), variable)) %>%
    arrange(variable, abs(shap))

  data.prep[data.prep$variable %in% order_by_val, ] <- data.prep %>%
    filter(variable %in% order_by_val) %>%
    arrange(variable, abs(value-0.5))

  colorbar.pos <- if(plot.vi) "left" else "right"

  p1 <- ggplot(data.prep, aes(x = shap, y = variable)) +
    geom_vline(xintercept = 0, colour = "gray25") +
    ggforce::geom_sina(aes(color = value, group = grp),
                       na.rm = TRUE, size = size, alpha = alpha,
                       scale = "count", maxwidth = maxwidth, adjust = adjust,
                       position = position_jitter(hjitter, vjitter)) +
    facet_grid(variable ~ ., scales = "free_y") +
    scale_y_discrete(limits = rev, labels = varlab) +
    scale_colour_gradientn(colors = colors,
                           breaks = c(0, 1), labels = c("Low", "High"),
                           name = "Feature value") +
    theme(panel.spacing = unit(0, "lines"),
          panel.border = element_blank(),
          strip.background = element_blank(),
          strip.text = element_blank(),
          legend.position = if(colorbar) colorbar.pos else "none",
          legend.text.position = colorbar.pos,
          legend.title.position = colorbar.pos,
          legend.title = element_text(angle = if(plot.vi) 90 else -90,
                                      hjust = 0.5, vjust = -5),
          legend.key.width  = unit(0.5, "lines"),
          legend.key.height = unit(2.5, "lines"),
          legend.background = element_rect(fill = "transparent"),
          axis.line.x = element_line(color = 'black')) +
    expand_limits(x = c(-x.radius, x.radius)) +
    labs(x = "SHAP value (impact on model output)", y = NULL,
         title = "Local explanation summary")

  if(plot.vi) {

    p1 <- p1 +
      theme(axis.text.y = element_blank(),
            axis.ticks.y = element_blank())

    p2 <- plot_shap_vi(shap[, levels(data.prep$variable)], top_n, vi.fill, vi.width, varlab) +
      labs(title = "Global feature importance") +
      theme(panel.border = element_blank(),
            axis.line = element_line())

    patchwork::wrap_plots(p1, p2,
                          ncol = 2, widths = c(2, 1))
  } else {
    p1 +
      theme(axis.line.y = element_line())
  }
}
