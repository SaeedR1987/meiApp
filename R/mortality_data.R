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
    #' @param mortality_type Survey type of this dataset: `"rhs"` (retrospective
    #'   household survey) or `"cbs"` (community-based surveillance).
    initialize = function(..., mortality_type = c("rhs", "cbs")) {
      mortality_type <- match.arg(mortality_type)
      super$initialize(...)
      private$..mortality_type <- mortality_type
      invisible(self)
    }
  ),
  active = list(
    #' @field .mortality_type Survey type, `"rhs"` or `"cbs"` (read-only).
    .mortality_type = function() private$..mortality_type
  ),
  private = list(
    # @field ..mortality_type Either "rhs" or "cbs".
    ..mortality_type = NULL,

    ..default_variable_schema_filename = c("resources", "variable_schema_data_mortality.xlsx", package = "meiApp"),
    ..default_indicator_schema_filename = c("resources", "indicator_schema_data_mortality.xlsx", package = "meiApp"),

    # Datasets that can be linked to a mortality household dataset.
    ..data_registry = function() {
      list(
        general = "Data",
        roster = "IndividualData",
        women = "WomanIndividualData",
        deaths = "DeathIndividualData",
        migration = "IndividualData"
      )
    }
  )
)
