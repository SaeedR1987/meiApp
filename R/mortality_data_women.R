#' Mortality women data
#'
#' MEI-specific women (pregnancies and births) dataset for mortality surveys.
#' Extends [phr::WomanIndividualData] and loads the women variable schema bundled
#' with meiApp.
#'
#' @export
MortalityWomenData <- R6::R6Class(
  "MortalityWomenData",
  inherit = phr::WomanIndividualData,
  private = list(
    ..default_variable_schema_filename = c("resources", "variable_schema_data_mortality_women.xlsx", package = "meiApp"),
    ..default_indicator_schema_filename = c("resources", "indicator_schema_data_mortality_women.xlsx", package = "meiApp")
  )
)
