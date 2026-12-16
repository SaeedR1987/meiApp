#' Report grouping column selector
#'
#' Two dropdowns for the Reporting tab: the survey type (RHS or CBS) and a
#' column of that type's household dataset. The selection is stored in the
#' [MortalityReport] with `set_group()` and reaches the Quarto templates as the
#' `group` param.
#'
#' @param id Module id.
#' @param report_r Reactive returning the [MortalityReport].
#' @param datasets_r Reactive returning the session's datasets; used to
#'   refresh the choices when datasets change.
#' @param lang_r Reactive/function returning the language code.
#' @name mod_report_group
#' @noRd
mod_report_group_ui <- function(id) {
  shiny::uiOutput(shiny::NS(id, "selectors"))
}

#' @rdname mod_report_group
#' @noRd
mod_report_group_server <- function(id, report_r, datasets_r, lang_r = function() "en") {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    tx <- function(x) phrutils::phr_txt(x, lang = lang_r(), default = x)

    # Survey types with a household dataset, and its column names
    available <- shiny::reactive({
      datasets_r()
      report <- report_r()
      if (is.null(report)) return(list())
      types <- list()
      for (type in c("rhs", "cbs")) {
        cols <- report[[paste0(".", type, "_household_data")]]
        if (is.data.frame(cols)) types[[type]] <- names(cols)
      }
      types
    })

    output$selectors <- shiny::renderUI({
      lang_r()
      types <- available()
      if (!length(types)) return(NULL)
      report <- shiny::isolate(report_r())
      current <- shiny::isolate(report$.group)
      current_type <- shiny::isolate(report$.group_type)
      type_choices <- stats::setNames(names(types), toupper(names(types)))
      selected_type <- if (!is.null(current_type) && current_type %in% names(types)) {
        current_type
      } else {
        names(types)[1]
      }
      shiny::div(
        class = "phr-report-box",
        report_actions_css(),
        shiny::div(class = "phr-report-box__title", tx("Report options")),
        shiny::div(
          style = "display:flex; gap:16px; flex-wrap:wrap;",
          shiny::div(
            style = "min-width:200px; max-width:260px; flex:1 1 200px;",
            shiny::selectInput(ns("type"), tx("Survey dataset"),
                               choices = type_choices, selected = selected_type,
                               width = "100%")
          ),
          shiny::div(
            style = "min-width:240px; max-width:340px; flex:1 1 240px;",
            shiny::selectInput(ns("column"), tx("Group results by (household column)"),
                               choices = c(stats::setNames("", tx("None")), types[[selected_type]]),
                               selected = current %||% "", width = "100%")
          )
        )
      )
    })

    # Refresh the column choices when the survey type or datasets change
    shiny::observeEvent(list(input$type, available()), {
      types <- available()
      type <- input$type
      shiny::req(type, type %in% names(types))
      report <- report_r()
      keep <- if (identical(report$.group_type, type)) report$.group else NULL
      shiny::updateSelectInput(
        session, "column",
        choices = c(stats::setNames("", tx("None")), types[[type]]),
        selected = keep %||% ""
      )
    }, ignoreInit = TRUE)

    # Store the choice in the report
    shiny::observeEvent(list(input$type, input$column), {
      report <- report_r()
      shiny::req(report, input$type)
      column <- input$column %||% ""
      current <- report$.group
      if (identical(column, current %||% "") &&
          (!nzchar(column) || identical(report$.group_type, input$type))) {
        return()
      }
      phrutils::phr_try(
        report$set_group(input$type, column),
        origin = "mod_report_group_server[set_group]"
      )
    }, ignoreInit = TRUE)
  })
}
