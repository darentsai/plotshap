#' SHAP waterfall plot
#'
#' @param data description
#' @param shap description
#' @param which description
#' @param top_n description
#' @param intercept description
#' @param varlab description
#' @param colors description
#'
#' @export
#'
plot_shap_waterfall <- function(data, shap, which = 1, top_n = 10, intercept = "(Intercept)",
                                varlab = NULL, colors = NULL) {
  dat <- data[which, ]
  dat2 <- dat %>%
    mutate(across(where(is.numeric), ~ as.character(round(.x, 1)))) %>%
    tidyr::pivot_longer(everything(), names_to = "var")

  shap <- tibble::enframe(shap[which, ], name = "var", value = "shap")
  base_shap <- shap$shap[shap$var == intercept]
  if(!length(base_shap)) base_shap <- 0

  shap2 <- shap %>%
    filter(var != intercept) %>%
    arrange(desc(abs(shap))) %>%
    mutate(n = row_number(),
           var = replace(var, n > top_n, paste(length(var[n > top_n]), "other features"))) %>%
    summarise(shap = sum(shap), .by = var) %>%
    tibble::add_row(var = "intercept", shap = base_shap)

  if(!is.null(varlab)) {
    varlab <- tibble::enframe(varlab, name = "var", value = "label")
    shap3 <- shap2 %>%
      left_join(varlab, by = "var") %>%
      mutate(label = coalesce(label, var))
  } else {
    shap3 <- shap2 %>%
      mutate(label = var)
  }

  pdat1 <- shap3 %>%
    left_join(dat2, by = "var") %>%
    mutate(label2 = sprintf("<span style='color:gray;'>%s =</span> %s", value, label),
           label2 = ifelse(grepl("other features$", var), label, label2))

  pdat2 <- pdat1 %>%
    arrange(desc(row_number())) %>%
    mutate(label2 = factor(label2, levels = label2),
           ind = as.integer(label2),
           cumshap = cumsum(shap),
           start = lag(cumshap),
           end = cumshap,
           sign = sign(shap),
           sign2 = factor(sign, levels = c("1", "-1")),
           arrow = pmin(diff(range(cumshap)) * 0.025, abs(shap) * 0.5),
           x1 = start, x2 = end - sign * arrow, x3 = end, x4 = x2, x5 = x1,
           y1 = ind - 0.25, y2 = y1, y3 = ind, y4 = ind + 0.25, y5 = y4) %>%
    filter(ind > 1)

  pdat3 <- pdat2 %>%
    tidyr::pivot_longer(c(x1:x5, y1:y5),
                        names_to = c(".value", "order"),
                        names_pattern = "(.)(.)")

  total_shap <- sum(shap3$shap)
  input <- grid::textGrob(sprintf("E[f(X)] = %.2f", base_shap),
                          gp = grid::gpar(col = "gray50", fontface = 3))
  output <- grid::textGrob(sprintf("f(x) = %.2f", total_shap),
                           gp = grid::gpar(col = "gray50", fontface = 3))
  out_y <- nrow(shap3) + 1

  ggplot(pdat3) +
    geom_vline(xintercept = c(base_shap, total_shap),
               colour = "gray50", linetype = 2, linewidth = 0.3) +
    geom_polygon(aes(x = x, y = y, group = var, fill = sign2)) +
    geom_text(aes(x = end, y = ind, colour = sign2, label = sprintf("%+.2f", shap)),
              data = pdat2, hjust = ifelse(pdat2$sign == 1, -0.2, 1.2)) +
    scale_x_continuous(expand = expansion(mult = 0.15)) +
    scale_y_continuous(breaks = pdat2$ind, labels = pdat2$label2) +
    scale_colour_discrete(guide = "none", palette = colors) +
    scale_fill_discrete(guide = "none", palette = colors) +
    annotation_custom(input, xmin = base_shap, xmax = base_shap, ymin = 0.3, ymax = 0.3) +
    annotation_custom(output, xmin = total_shap, xmax = total_shap, ymin = out_y, ymax = out_y) +
    coord_cartesian(clip = "off") +
    labs(x = "\n", y = NULL, title = "") +
    theme(axis.text.y = ggtext::element_markdown(size = 12),
          panel.border = element_blank(),
          axis.line.x.bottom = element_line(),
          axis.line.y.left = element_line())
}
