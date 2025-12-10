#' SHAP color palette
#'
#' @param n number of colors in the palette.
#' @param rev whether the ordering of the colors should be reversed.
#'
#' @export
#'
shap.colors <- function(n, rev = FALSE) {
  col <- grDevices::colorRampPalette(c("#1E88E5", "#7D26CD", "#FF0D57"))(n)
  if(rev) col <- rev(col)
  return(col)
}
