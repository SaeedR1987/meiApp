#' Mortality report
#'
#' MEI-specific report for mortality assessments. Extends [phr::Report],
#' which holds a protocol, datasets and data analytics objects.
#'
#' @export
MortalityReport <- R6::R6Class(
  "MortalityReport",
  inherit = phr::Report,
  public = list(
    #' @description Create a new mortality report.
    #' @param ... Arguments passed to `phr::Report$new()`.
    initialize = function(...) {
      super$initialize(...)
      phrutils::phr_message(
        "MortalityReport initialized.",
        origin = "MortalityReport$initialize"
      )
      invisible(self)
    }
  )
)
