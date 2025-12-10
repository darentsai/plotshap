vi_shap <- function(shap) {
  vi <- colMeans(abs(shap), na.rm = TRUE)
  vi <- sort(vi, decreasing = TRUE)
  return(vi)
}

vint_shap <- function(shap_int_arr, sort = TRUE) {

  # vint <- apply(shap_int_arr, 2:3, \(x) mean(abs(x), na.rm = TRUE))
  vint <- colMeans(abs(shap_int_arr), na.rm = TRUE)

  if(sort) {
    ind <- order(rowSums(vint, na.rm = TRUE) - diag(vint), decreasing = TRUE)
    vint <- vint[ind, ind]
  }

  return(vint)
}

vint2long <- function(vint, sort = TRUE, full = FALSE, diag = FALSE) {
  if(!full) {
    vint <- vint + t(vint)
    vint[upper.tri(vint, diag = !diag)] <- NA
  }
  vint.df <- as.table(vint) %>%
    as.data.frame(responseName = 'score', stringsAsFactors = TRUE) %>%
    subset(!is.na(score))
  if(sort) {
    vint.df <- vint.df[order(vint.df$score, decreasing = TRUE), ]
  }
  row.names(vint.df) <- NULL
  return(vint.df)
}

shap_prep <- function(data, shap, top_n = 10, lim_squish) {

  var <- intersect(names(vi_shap(shap)), names(data))[seq_len(top_n)]
  contvar <- names(which(sapply(data[var], is.numeric)))

  data[contvar] <- lapply(data[contvar], \(x) {
    lim <- stats::quantile(x, lim_squish, na.rm = TRUE)
    pmin(pmax(x, lim[1]), lim[2])
  })

  data_long <- utils::stack(as.data.frame(
    lapply(data[var], \(x) {
      if(is.character(x)) x <- as.factor(x)
      scales::rescale(as.numeric(x))
    })
  ))
  res <- cbind(stats::setNames(data_long[2:1], c("variable", "value")),
               shap = utils::stack(as.data.frame(shap[, var]))[[1]])
  res$variable <- factor(res$variable, levels = var)
  return(res)
}
