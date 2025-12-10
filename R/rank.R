#' Rankings for SHAP feature importance and interaction importance
#'
#' @param shap description
#' @param shap_int description
#' @param intercept description
#'
#' @export
#'
vi_rank <- function(shap, intercept = "(Intercept)") {

  if(!is.list(shap))
    shap <- list(shap)

  purrr::imap(shap, \(x, ind) {
    vi <- vi_shap(x)
    tibble::enframe(vi, name = "Var", value = "score") %>%
      filter(Var != intercept) %>%
      mutate(rank = rank(-score)) %>%
      rename_with(~ paste0(.x, ind), -Var)
  }) %>%
    purrr::reduce(left_join, by = "Var") %>%
    arrange(rank1) %>%
    relocate(Var, starts_with("rank"), starts_with("score"))
}

#' @export
#' @rdname vi_rank
#'
vint_rank <- function(shap_int, intercept = "(Intercept)") {

  if(!is.list(shap_int))
    shap_int <- list(shap_int)

  purrr::imap(shap_int, \(x, ind) {
    vint <- vint_shap(x, sort = FALSE)
    vint <- vint[rownames(vint) != intercept, colnames(vint) != intercept]
    vint2long(vint, diag = FALSE) %>%
      mutate(rank = rank(-score)) %>%
      rename_with(~ paste0(.x, ind), -(Var1:Var2))
  }) %>%
    purrr::reduce(left_join, by = c("Var1", "Var2")) %>%
    arrange(rank1) %>%
    relocate(Var1, Var2, starts_with("rank"), starts_with("score"))
}
