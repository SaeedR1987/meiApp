#' Mortality deaths data
#'
#' MEI-specific deaths dataset for mortality surveys. Extends
#' [phr::DeathIndividualData] and loads the deaths variable schema bundled with meiApp.
#'
#' @export
MortalityDeathsData <- R6::R6Class(
  "MortalityDeathsData",
  inherit = phr::DeathIndividualData,
  private = list(
    ..default_variable_schema_filename = c("resources", "variable_schema_data_mortality_deaths.xlsx", package = "meiApp"),
    ..default_indicator_schema_filename = c("resources", "indicator_schema_data_mortality_deaths.xlsx", package = "meiApp")
  )
)
