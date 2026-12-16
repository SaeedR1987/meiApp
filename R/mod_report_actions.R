#' Reporting actions
#'
#' Actions container of the Reporting tab: the report selector with its
#' Generate Document button. The Import / Export / Save buttons
#' (`mod_report_pop_actions_ui()`) and the editable table
#' (`mod_report_pop_table_ui()`) of the CBS population table are placed in the
#' CBS tab. Saving stores it in the [MortalityReport]
#' (`set_pop_table()`), from where it reaches the CBS template as the
#' `pop_table` param.
#'
#' @param id Module id.
#' @param lang_r Reactive/function returning the language code.
#' @name mod_report_actions
#' @noRd
mod_report_actions_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("toolbar")),
    shiny::uiOutput(ns("empty"))
  )
}

report_actions_css <- function() {
  shiny::tags$style(shiny::HTML(
    ".phr-act{min-height:34px; font-size:11px; padding:4px 10px; color:#333;
       border:1px solid rgba(0,0,0,.15); white-space:nowrap;}
     .phr-act--blue{background:#d6e8fa;}
     .phr-act:hover,.phr-act:focus{filter:brightness(.95); color:#222;}
     .phr-report-actions{display:flex; flex-wrap:nowrap; gap:8px; align-items:center; width:100%;}
     .phr-report-actions .form-group{margin-bottom:0;}
     .phr-report-actions .shiny-input-container{width:100%;}
     .phr-report-actions label.phr-report-label{margin:0; font-weight:600; white-space:nowrap;}
     .phr-report-box{border:1px solid #ddd; border-radius:4px; background:#fff;
       padding:8px 12px; margin-bottom:10px;}
     .phr-report-box .phr-report-box__title{font-weight:600; margin-bottom:6px;}
     .phr-report-import .form-group{margin-bottom:0;}
     .phr-report-import .shiny-input-container{width:auto;}
     .phr-report-import .input-group{display:block;}
     .phr-report-import .input-group > .form-control,
     .phr-report-import .progress{display:none;}
     .phr-report-import .btn-file{border-radius:4px;}"
  ))
}

#' @rdname mod_report_actions
#' @noRd
mod_report_pop_actions_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(
    class = "phr-report-box",
    report_actions_css(),
    shiny::div(class = "phr-report-box__title", phrutils::phr_txt("Population table")),
    shiny::div(
      class = "phr-report-actions",
      shiny::div(
        class = "phr-report-import",
        shiny::fileInput(ns("pop_import"), label = NULL,
                         buttonLabel = phrutils::phr_txt("Import Pop Table"),
                         placeholder = "", accept = c(".csv", ".xlsx", ".xls"))
      ),
      shiny::downloadButton(ns("pop_export"), phrutils::phr_txt("Export Pop Table"),
                            class = "phr-act phr-act--blue"),
      shiny::actionButton(ns("pop_save"), phrutils::phr_txt("Save Pop Table"),
                          class = "phr-act phr-act--blue")
    )
  )
}

#' @rdname mod_report_actions
#' @noRd
mod_report_pop_table_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    rhandsontable::rHandsontableOutput(ns("pop_table"))
  )
}

pop_table_columns <- c("zone", "period_start", "period_end", "pop")

blank_pop_table <- function(n = 5L) {
  data.frame(
    zone = rep(NA_character_, n),
    period_start = as.Date(rep(NA_character_, n)),
    period_end = as.Date(rep(NA_character_, n)),
    pop = rep(NA_real_, n),
    stringsAsFactors = FALSE
  )
}

# Read a population table from a .csv/.xlsx/.xls file with the required columns
read_pop_table <- function(path, name = path) {
  ext <- tolower(tools::file_ext(name))
  df <- switch(ext,
    csv = utils::read.csv(path, stringsAsFactors = FALSE),
    xlsx = , xls = as.data.frame(readxl::read_excel(path)),
    stop("Unsupported file type: use .csv or .xlsx.", call. = FALSE)
  )
  names(df) <- tolower(trimws(names(df)))
  if (!all(pop_table_columns %in% names(df))) {
    stop("The file must contain the columns: ",
         paste(pop_table_columns, collapse = ", "), ".", call. = FALSE)
  }
  df <- df[, pop_table_columns, drop = FALSE]
  df$zone <- as.character(df$zone)
  for (col in c("period_start", "period_end")) {
    x <- df[[col]]
    df[[col]] <- if (inherits(x, "Date")) x else as.Date(as.character(x))
  }
  df$pop <- suppressWarnings(as.numeric(df$pop))
  df
}

#' @rdname mod_report_actions
#' @noRd
mod_report_actions_server <- function(id, lang_r = function() "en") {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    tx <- function(x) phrutils::phr_txt(x, lang = lang_r(), default = gsub("\\{", "{{", x))

    phr_session <- phrshiny::phr_get_session(session)
    report_r <- phr_session$get_module_reactive("report")
    choices <- shiny::reactive(phrshiny::phr_report_choices(report_r()))

    # Table shown in the editor (changed by import) and the latest edited state
    initial <- shiny::isolate({
      stored <- report_r()$.pop_table
      if (is.data.frame(stored)) stored else blank_pop_table()
    })
    shown_rv <- shiny::reactiveVal(initial)
    edited <- shiny::reactiveVal(initial)

    output$toolbar <- shiny::renderUI({
      ch <- choices()
      if (!length(ch)) return(NULL)
      phrshiny::phr_actions_panel(
        report_actions_css(),
        shiny::div(
          class = "phr-report-actions",
          shiny::tags$label(
            class = "phr-report-label", `for` = ns("document"),
            tx("Generate report for")
          ),
          shiny::div(
            style = "flex:0 1 280px; min-width:140px;",
            shiny::selectInput(ns("document"), label = NULL, choices = ch,
                               selected = shiny::isolate(input$document), width = "100%")
          ),
          shiny::downloadButton(ns("generate"), tx("Generate Document"),
                                class = "phr-act phr-act--blue")
        )
      )
    })

    output$empty <- shiny::renderUI({
      if (length(choices())) return(NULL)
      phrshiny::phr_info_panel(
        tx("Register a Report object in the session to generate documents."),
        title = tx("No report available")
      )
    })

    output$generate <- shiny::downloadHandler(
      filename = function() {
        type <- input$document %||% "document"
        report <- report_r()
        fmt <- phrshiny::phr_report_registry(report)[[type]]$format
        ext <- if (is.character(fmt) && length(fmt) == 1L && nzchar(fmt)) fmt else "docx"
        paste0(gsub("[^A-Za-z0-9_-]+", "_", phr_session$get_project_name()), "_", type, "_",
               format(Sys.Date(), "%Y%m%d"), ".", ext)
      },
      content = function(file) {
        report <- report_r()
        type <- input$document
        shiny::req(report, type)
        ok <- tryCatch({
          phrshiny::phr_report_generate(report, type = type, output_file = file)
          TRUE
        }, error = function(e) {
          shiny::showNotification(
            paste(tx("Document generation failed:"), conditionMessage(e)),
            type = "error", duration = 10
          )
          FALSE
        })
        phr_session$touch_module("report")
        if (!ok) stop(tx("Document generation failed."), call. = FALSE)
      }
    )

    # ---- CBS population table ----
    output$pop_table <- rhandsontable::renderRHandsontable({
      rhandsontable::rhandsontable(shown_rv(), rowHeaders = NULL, stretchH = "all",
                                   contextMenu = TRUE) |>
        rhandsontable::hot_col("zone", type = "text") |>
        rhandsontable::hot_col("period_start", type = "date", dateFormat = "YYYY-MM-DD") |>
        rhandsontable::hot_col("period_end", type = "date", dateFormat = "YYYY-MM-DD") |>
        rhandsontable::hot_col("pop", type = "numeric", format = "0,0")
    })

    shiny::observeEvent(input$pop_table, {
      df <- tryCatch(rhandsontable::hot_to_r(input$pop_table), error = function(e) NULL)
      if (is.data.frame(df)) edited(df)
    })

    shiny::observeEvent(input$pop_import, {
      file <- input$pop_import
      df <- tryCatch(read_pop_table(file$datapath, file$name), error = function(e) {
        shiny::showNotification(
          paste(tx("Could not import the population table:"), conditionMessage(e)),
          type = "error", duration = 10
        )
        NULL
      })
      shiny::req(df)
      edited(df)
      shown_rv(df)
    })

    output$pop_export <- shiny::downloadHandler(
      filename = function() paste0("pop_table_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content = function(file) {
        df <- edited()
        df$period_start <- as.character(df$period_start)
        df$period_end <- as.character(df$period_end)
        writexl::write_xlsx(df, file)
      }
    )

    shiny::observeEvent(input$pop_save, {
      report <- report_r()
      shiny::req(report)
      saved <- tryCatch({
        report$set_pop_table(edited())
        TRUE
      }, error = function(e) {
        shiny::showNotification(
          paste(tx("Could not save the population table:"), conditionMessage(e)),
          type = "error", duration = 10
        )
        FALSE
      })
      shiny::req(saved)
      phr_session$touch_module("report")
      shiny::showNotification(tx("Population table saved."), type = "message", duration = 4)
    })
  })
}
