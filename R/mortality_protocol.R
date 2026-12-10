#' Mortality protocol
#'
#' MEI-specific protocol for mortality assessments. Extends
#' [phr::SurveyProtocol] and registers the two mortality data collection
#' tools: the Retrospective Household Survey ([RHSTool]) and the
#' Community-Based Survey ([CBSTool]).
#'
#' @export
MortalityProtocol <- R6::R6Class(
  "MortalityProtocol",
  inherit = phr::SurveyProtocol,
  public = list(
    #' @description Create a new mortality protocol.
    #' @param ... Arguments passed to `phr::SurveyProtocol$new()`.
    initialize = function(...) {
      super$initialize(...)
      invisible(self)
    },

    #' @description Add a mortality tool by name.
    #' @param tool_name One of `get_allowable_tools()`.
    #' @return Invisibly returns `self`.
    add_tools = function(tool_name) {
      phrutils::phr_try(
        {
          allowable <- private$..mortality_tools()
          phrutils::phr_assert(
            is.character(tool_name) && length(tool_name) == 1 && nzchar(tool_name),
            message = "tool_name must be a non-empty character string.",
            origin = "MortalityProtocol$add_tools"
          )
          phrutils::phr_assert(
            tool_name %in% names(allowable),
            message = paste0("'", tool_name, "' is not a recognised mortality tool. Allowable tools: ",
                             paste(names(allowable), collapse = ", "), "."),
            origin = "MortalityProtocol$add_tools"
          )
          tool <- allowable[[tool_name]]$new(name = tool_name)
          if (is.null(self$tools)) self$set(field = "tools", value = list())
          self$set(field = "tools", role = tool_name, value = tool)
          private$..touch()
          phrutils::phr_message(
            paste0("Mortality tool '", tool_name, "' added."),
            origin = "MortalityProtocol$add_tools"
          )
        },
        on_error = "abort",
        origin = "MortalityProtocol$add_tools"
      )
      invisible(self)
    },

    #' @description Names of all allowable mortality tools.
    #' @return Character vector of tool names.
    get_allowable_tools = function() {
      names(private$..mortality_tools())
    }
  ),
  active = list(
    #' @field .tool_rhs `TRUE` when the RHS tool has been added.
    .tool_rhs = function(value) {
      if (!missing(value)) return(invisible(FALSE))
      "tool_rhs_v1" %in% self$get_tool_names()
    },
    #' @field .tool_cbs `TRUE` when the CBS tool has been added.
    .tool_cbs = function(value) {
      if (!missing(value)) return(invisible(FALSE))
      "tool_cbs_v1" %in% self$get_tool_names()
    }
  ),
  private = list(
    # A function (not a list) so the generators resolve at call time,
    # independent of file collation order.
    ..mortality_tools = function() {
      list(tool_rhs_v1 = RHSTool, tool_cbs_v1 = CBSTool)
    }
  )
)
