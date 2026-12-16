#' Placeholder mortality indicator
#'
#' No-op indicator function referenced by the default mortality indicator
#' schemas. It returns the dataset unchanged so that the indicators (and the
#' variables each requires) are listed during data standardization without
#' computing anything yet.
#'
#' @param .dataset A data frame.
#' @param ... Ignored.
#'
#' @return `.dataset`, unchanged.
#' @export
mei_placeholder_indicator <- function(.dataset, ...) {
  .dataset
}
