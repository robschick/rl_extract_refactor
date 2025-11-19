#' Calculate quantiles for a vector
#'
#' Helper function to calculate specified quantiles and return as a tibble.
#' This function is used throughout the targets workflow to compute quantiles
#' for various metrics (distances, RLs, cSEL values, etc.)
#'
#' @param x Numeric vector of values
#' @param probs Numeric vector of quantile probabilities (default: c(.025, .5, .975))
#'
#' @return A tibble with columns Quantile and Value
#' @export
#'
#' @examples
#' calculate_quantiles(c(1, 2, 3, 4, 5))
#' calculate_quantiles(c(1, 2, 3, 4, 5), probs = c(0.25, 0.5, 0.75))
calculate_quantiles <- function(x, probs = c(.025, .5, .975)) {
  purrr::map_dfr(
    .x = probs,
    .f = ~ tibble::tibble(
      Quantile = .x,
      Value = quantile(x, probs = .x, na.rm = TRUE)
    )
  )
}
