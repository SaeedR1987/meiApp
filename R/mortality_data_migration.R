#' Mortality migration data
#'
#' MEI-specific migration (arrivals and departures) dataset for mortality surveys.
#' Extends [phr::IndividualData] and loads the migration variable schema bundled
#' with meiApp.
#'
#' @export
MortalityMigrationData <- R6::R6Class(
  "MortalityMigrationData",
  inherit = phr::IndividualData,
  private = list(
    ..default_variable_schema_filename = c("resources", "variable_schema_data_mortality_migration.xlsx", package = "meiApp"),
    ..default_indicator_schema_filename = c("resources", "indicator_schema_data_mortality_migration.xlsx", package = "meiApp")
  )
)
