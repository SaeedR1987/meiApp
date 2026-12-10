#' Community-Based Survey (CBS) tool
#'
#' Mortality CBS tool, loaded from the bundled CBS XLSForm. Extends
#' [phr::Tool].
#'
#' @export
CBSTool <- R6::R6Class(
  "CBSTool",
  inherit = phr::Tool,
  public = list(
    #' @description Create the CBS tool.
    #' @param name Tool name.
    #' @param xlsform Path to the CBS XLSForm (defaults to the bundled form).
    initialize = function(name = "CBS Mortality Survey",
                          xlsform = xlsform_path("CBS_Mortality_XLSForm_v1.0.xlsx")) {
      form <- read_xlsform(xlsform)
      super$initialize(name = name, survey = form$survey,
                       choices = form$choices, settings = form$settings)
      invisible(self)
    }
  )
)
