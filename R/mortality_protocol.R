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
      private$..sample_rhs <- phr::Sample$new()
      private$..sample_cbs <- phr::Sample$new()
      private$..frame_rhs <- phr::SamplingFrame$new()
      private$..frame_cbs <- phr::SamplingFrame$new()
      invisible(self)
    },

    #' @description Sample table across both designs.
    #' @return Data frame of the RHS and CBS sample tables with a `design`
    #'   column, or `NULL` when both are empty.
    get_sample_table = function() {
      tabs <- Map(function(design, field) {
        tbl <- private[[field]]$get_sample_table()
        if (is.data.frame(tbl) && nrow(tbl) > 0L) cbind(design = design, tbl) else NULL
      }, c("RHS", "CBS"), c("..sample_rhs", "..sample_cbs"))
      tabs <- Filter(Negate(is.null), tabs)
      if (!length(tabs)) return(NULL)
      do.call(rbind, c(unname(tabs), list(make.row.names = FALSE)))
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
    # One Sample object per survey design; add strata to the one matching
    # the Design chosen in Planning and Sampling.
    ..sample_rhs = NULL,
    ..sample_cbs = NULL,
    ..frame_rhs = NULL,
    ..frame_cbs = NULL,

    ..additional_get_fields = function() {
      c(super$..additional_get_fields(), "..sample_rhs", "..sample_cbs",
        "..frame_rhs", "..frame_cbs")
    },
    ..additional_set_fields = function() {
      c(super$..additional_set_fields(), "..sample_rhs", "..sample_cbs",
        "..frame_rhs", "..frame_cbs")
    },
    ..additional_call_fields = function() {
      c(super$..additional_call_fields(), "..sample_rhs", "..sample_cbs",
        "..frame_rhs", "..frame_cbs")
    },

    # Feeds the inherited sampling flags with the combined RHS + CBS table
    ..sample_table_from_nested = function() {
      tryCatch(self$get_sample_table(), error = function(e) NULL)
    },

    # A function (not a list) so the generators resolve at call time,
    # independent of file collation order.
    ..mortality_tools = function() {
      list(tool_rhs_v1 = RHSTool, tool_cbs_v1 = CBSTool)
    }
  )
)
