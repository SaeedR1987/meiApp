#' Mortality data
#'
#' MEI-specific dataset for mortality surveys. Extends [phr::Data].
#'
#' @export
MortalityData <- R6::R6Class(
  "MortalityData",
  inherit = phr::Data,
  public = list(
    #' @description Create a new mortality dataset.
    #' @param ... Arguments passed to `phr::Data$new()`.
    initialize = function(...) {
      super$initialize(...)
      invisible(self)
    }
  ),
  private = list(
    # Datasets that can be linked to a mortality household dataset.
    ..data_registry = function() {
      list(
        general = "Data",
        roster = "IndividualData",
        women = "WomanIndividualData",
        deaths = "DeathIndividualData"
      )
    }
  )
)
