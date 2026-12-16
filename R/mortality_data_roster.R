#' Mortality roster data
#'
#' MEI-specific household roster dataset for mortality surveys. Extends
#' [phr::IndividualData] and loads the roster variable schema bundled with meiApp.
#'
#' @export
MortalityRosterData <- R6::R6Class(
  "MortalityRosterData",
  inherit = phr::IndividualData,
  private = list(
    ..default_variable_schema_filename = c("resources", "variable_schema_data_mortality_roster.xlsx", package = "meiApp"),
    ..default_indicator_schema_filename = c("resources", "indicator_schema_data_mortality_roster.xlsx", package = "meiApp")
  )
)
