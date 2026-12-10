#' Retrospective Household Survey (RHS) tool
#'
#' Mortality RHS tool, loaded from the bundled RHS XLSForm. Extends
#' [phr::Tool].
#'
#' @export
RHSTool <- R6::R6Class(
  "RHSTool",
  inherit = phr::Tool,
  public = list(
    #' @description Create the RHS tool.
    #' @param name Tool name.
    #' @param xlsform Path to the RHS XLSForm (defaults to the bundled form).
    initialize = function(name = "RHS Mortality Survey",
                          xlsform = xlsform_path("RHS_Mortality_XLSForm_v1.0.xlsx")) {
      form <- read_xlsform(xlsform)
      super$initialize(name = name, survey = form$survey,
                       choices = form$choices, settings = form$settings)
      invisible(self)
    }
  )
)
