#' SHAP dependence plot
#'
#' @param formula description
#' @param data description
#' @param shap description
#' @param shap_int description
#' @param subset description
#' @param color_by_val description
#' @param which description
#' @param na.rm description
#' @param varlab description
#' @param maxwidth description
#' @param adjust description
#' @param spacing description
#' @param size description
#' @param alpha description
#' @param hjitter description
#' @param vjitter description
#' @param show.trend description
#' @param trend.fun description
#' @param trend.point.col description
#' @param trend.point.size description
#' @param trend.point.stroke description
#' @param trend.line.col description
#' @param trend.line.width description
#' @param trend.line.alpha description
#' @param trend.smooth.args description
#' @param colors description
#' @param base.color description
#' @param legend.frame description
#' @param lim_squish description
#'
#' @export
#'
plot_shap_dependence <- function(formula, data, shap, shap_int, subset, color_by_val = TRUE,
                                 which = c(1), na.rm = TRUE, varlab = NULL,
                                 maxwidth = NULL, adjust = 1, spacing = NULL,
                                 size = 1, alpha = 0.5, hjitter = 0, vjitter = 0,
                                 show.trend = c("both", "line", "point", "none"), trend.fun = mean,
                                 trend.point.col = "white", trend.point.size = NULL, trend.point.stroke = NULL,
                                 trend.line.col = "black", trend.line.width = 1, trend.line.alpha = 0.5, trend.smooth.args = list(),
                                 colors = shap.colors(10), base.color = "gray", legend.frame = "black", lim_squish = c(0.01, 0.99)) {

  mf <- stats::model.frame(formula, data, na.action = NULL)
  if(attr(stats::terms(mf), "response") == 0)
    stop("`formula` does not contain response!")

  ind <- seq_len(min(ncol(mf), 2))
  dat <- mf[ind]
  xvar <- names(dat)[1]
  if(max(ind) > 1) {
    intvar <- names(dat)[2]
  } else if(color_by_val) {
    intvar <- xvar
    ind <- 1:2
    dat <- cbind(dat, dat)
  } else {
    intvar <- NULL
  }

  dat <- cbind(stats::setNames(dat, paste0('x', ind)),
               shap = shap[, xvar],
               shapall = if(is.null(intvar) || identical(xvar, intvar))
                 shap[, xvar]
               else
                 shap[, xvar] + shap[, intvar])

  if(missing(shap_int)) {
    if(any(which %in% 3:5))
      stop("Please provide SHAP interaction array if `which` in c(3, 4, 5)")
  } else {
    dat$shapmain <- shap_int[, xvar, xvar]
    dat$shapint <- shap_int[, xvar, intvar] + shap_int[, intvar, xvar]
    dat$shapdiff = shap[, xvar] - shap_int[, xvar, intvar]
  }

  # placeholder
  x2 <- if(is.null(intvar)) NULL else NA

  x1_is_num <- is.numeric(dat$x1)
  x2_is_num <- is.numeric(dat$x2)

  if (!missing(subset)) {
    e <- substitute(subset)
    r <- eval(e, dat, parent.frame())
    dat <- dat[r & !is.na(r), ]
  }

  if(na.rm) {
    dat <- dat[stats::complete.cases(dat[intersect(c("x1", "x2"), names(dat))]), ]
  }

  varlab <- c(varlab, stats::setNames(names(data), names(data)))
  x1.lab <- varlab[xvar]
  x2.lab <- varlab[intvar]

  if(x2_is_num) {
    x2.lim <- stats::quantile(dat$x2, lim_squish, na.rm = TRUE)
  } else {
    colors <- grDevices::colorRampPalette(colors)(length(unique(dat$x2[!is.na(dat$x2)])))
  }

  show.trend <- match.arg(show.trend)
  if(is.null(spacing)) {
    if(show.trend == "point") spacing <- 0.5
    else spacing <- 0
  }

  p1 <- ggplot(dat, mapping = aes(x = x1, y = shap, colour = x2)) +
    geom_hline(yintercept = 0, colour = "gray25", linetype = 2) + ({
      param <- list(na.rm = TRUE, size = size, alpha = alpha, key_glyph = draw_key_rect)
      if(is.null(x2))
        param <- c(param, colour = base.color)
      if(x1_is_num) {
        param <- c(param, position = position_jitter(hjitter, vjitter))
        do.call(geom_point, param)
      } else {
        param <- c(param, position = position_dodge(width = spacing),
                   scale = "count", maxwidth = maxwidth, adjust = adjust)
        do.call(ggforce::geom_sina, param)
      }
    }) + (
      if(show.trend != "none" && (!x2_is_num || identical(xvar, intvar))) {
        if(x1_is_num) {
          if(show.trend != "point") {
            param <- list(mapping = aes(group = x2),
                          stat = "smooth", method = "loess", formula = y ~ x,
                          method.args = trend.smooth.args,
                          linewidth = trend.line.width, show.legend = FALSE)
            if(is.null(x2) || identical(xvar, intvar)) {
              param$mapping <- aes(colour = NULL, fill = NULL, group = NULL)
              layer1 <- NULL
            } else {
              layer1 <- do.call(geom_line, param)
            }
            param2 <- c(param, colour = trend.line.col, alpha = trend.line.alpha, name = "shade")
            layer2 <- do.call(geom_line, param2)
            list(layer1, layer2)
          }
        } else {
          param <- list(fun = trend.fun, show.legend = FALSE)
          param_l <- c(param, geom = "line", linewidth = trend.line.width)
          param_p <- c(param, geom = "point", shape = 21, colour = "black", name = "summary",
                       fill = trend.point.col, size = trend.point.size, stroke = trend.point.stroke,
                       position = position_dodge(width = spacing))

          if(is.null(x2) || identical(xvar, intvar)) {
            param_l$mapping <- param_p$mapping <- aes(group = 1L)
            layer1 <- NULL
          } else {
            param_l$mapping <- param_p$mapping <- aes(group = x2)
            layer1 <- do.call(stat_summary, param_l)
          }

          param_l2 <- c(param_l, colour = trend.line.col, alpha = trend.line.alpha, name = "shade")
          layer2 <- do.call(stat_summary, param_l2)
          layer3 <- do.call(stat_summary, param_p)

          if(show.trend == "both") {
            list(layer1, layer2, layer3)
          } else if(show.trend == "line") {
            list(layer1, layer2)
          } else if(show.trend == "point") {
            layer3
          }
        }
      }
    ) + labs(x = x1.lab, y = sprintf("SHAP value for %s", x1.lab)) + (
      if(x2_is_num) {
        scale_colour_gradientn(name = x2.lab, colors = colors,
                               limits = x2.lim, oob = scales::oob_squish,
                               guide = guide_colorbar(frame.colour = legend.frame, ticks.colour = legend.frame))
      } else scale_colour_manual(name = x2.lab, values = colors)
    ) + (
      if(x2_is_num) scale_fill_gradientn(name = x2.lab, colors = colors,
                                         limits = x2.lim, oob = scales::oob_squish,
                                         guide = guide_colorbar(frame.colour = legend.frame, ticks.colour = legend.frame))
      else scale_fill_manual(name = x2.lab, values = colors)
    ) + theme(
      legend.title.position = "right",
      legend.title = element_text(angle = -90, hjust = 0.5),
      legend.text = element_text(angle = -90, hjust = 0.5),
      legend.key.width  = unit(0.25, "lines"),
      legend.key.height = unit(2.5, "lines"),
      legend.key = element_rect(color = legend.frame),
      legend.position = if(identical(xvar, intvar)) "none" else "right",
      panel.border = element_blank(),
      axis.line = element_line(color = "black"),
      panel.grid.major = element_line(colour = "gray80")
    ) +
    guides(colour = if(x2_is_num) guide_colorbar(alpha = 1)
           else guide_legend(reverse = TRUE, override.aes = list(alpha = 1)),
           fill = if(x2_is_num) guide_colorbar(alpha = 1)
           else guide_legend(reverse = TRUE, override.aes = list(alpha = 1)))

  if(2 %in% which) {
    p2 <- p1 + aes(y = shapall) +
      labs(y = "SHAP value")
  }
  if(3 %in% which) {
    p3 <- unserialize(serialize(p1, NULL)) # deep-copy
    p3 <- p3 + aes(y = shapmain) +
      labs(y = sprintf("SHAP main effect value for %s", x1.lab))

    p3@layers$geom_line <- NULL
    p3@layers$summary$mapping <- NULL
    if(!is.null(p3@layers$shade))
      p3@layers$shade$mapping <- aes(group = 1)
    if(!identical(xvar, intvar))
      p3@layers$geom_point$aes_params$colour <- base.color
  }
  if(4 %in% which) {
    p4 <- unserialize(serialize(p1, NULL)) # deep-copy
    p4 <- p4 + aes(y = shapdiff) +
      labs(y = sprintf("SHAP value for %s\n without %s interaction", x1.lab, x2.lab))

    p4@layers$geom_line <- NULL
    p4@layers$summary$mapping <- NULL
    if(!is.null(p4@layers$shade))
      p4@layers$shade$mapping <- aes(group = 1)
    if(!identical(xvar, intvar))
      p4@layers$geom_point$aes_params$colour <- base.color
  }
  if(5 %in% which) {
    p5 <- p1 + aes(y = shapint) +
      labs(y = "SHAP interaction value")
  }

  patchwork::wrap_plots(
    Map(f = `+`,
        mget(paste0('p', which)),
        c(rep(list(theme(legend.position = "none")), length(which)-1), list(NULL)))
  )
}
