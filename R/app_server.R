#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_server <- function(input, output, session) {

  ctx <- app_context()

  # Active UI language; all translatable UI renders from this
  lang_r <- phrshiny::phr_lang_server(input, session)

  volumes <- c(Home = fs::path_home())

  output$app_menu <- renderUI(app_menu_ui(lang_r()))
  output$app_title <- renderText(phrutils::phr_txt(ctx$title, lang = lang_r()))

  # ---- Initialize session state ----
  phrshiny::phr_echo_notifications(prod = golem::app_prod())
  phrshiny::phr_check_api(ctx$api_requirements, ctx$api_init_checks, ctx$app_label)

  phrshiny::phr_configure_session(
    app_package = ctx$app_package,
    settings = ctx$settings(),
    livelihoods = ctx$livelihoods,
    alias_module = "protocol"
  )

  mei_session <- phrshiny::phr_startup_guard(app_label = ctx$app_label, expr =
    phrshiny::phr_init_session(session, project_name = ctx$project_name),
    stage = "init_session", session = session
  )

  phrshiny::phr_startup_guard(app_label = ctx$app_label, expr = {
    protocol <- ctx$new_protocol()
    phrshiny::phr_set_module(module_name = "protocol",
                             module_object = protocol,
                             session = session)
    mei_session$set_report(ctx$new_report(protocol))
  },
    stage = "new_protocol / set_module", session = session
  )

  phrshiny::phr_workflow_server(input, output, session, app_workflow(), mei_session, lang_r)

  mod_report_actions_server("reporting", lang_r = lang_r)

  # ---- Modules ----
  data_config <- app_data_config()
  phrshiny::mod_phr_data_import_server("data_import", data_config, lang_r)
  phrshiny::mod_phr_data_standardization_server("data_standardization", data_config, lang_r)
  phrshiny::mod_phr_data_quality_server("data_quality", data_config, lang_r)

  # Mirror imported datasets into the report's ..datasets (also covers dataset
  # removal and project loads). Recreates the report if none is registered.
  datasets_r <- phrshiny::phr_get_module_reactive("datasets", session)
  report_r <- phrshiny::phr_get_module_reactive("report", session)
  mod_report_group_server("report_group", report_r = report_r,
                          datasets_r = datasets_r, lang_r = lang_r)
  # Show the RHS / CBS report tabs only when a dataset of that type is loaded
  survey_types_r <- shiny::reactive({
    types <- vapply(datasets_r() %||% list(), function(obj) {
      if (inherits(obj, "MortalityData")) as.character(obj$.mortality_type)[1] else NA_character_
    }, character(1))
    unique(stats::na.omit(unname(types)))
  })
  shiny::observe({
    present <- survey_types_r()
    tabset <- "goals-info_groups"
    for (g in c("RHS", "CBS")) {
      if (tolower(g) %in% present) {
        shiny::showTab(tabset, g, session = session)
      } else {
        shiny::hideTab(tabset, g, session = session)
      }
    }
    first <- c("RHS", "CBS")[tolower(c("RHS", "CBS")) %in% present][1]
    if (!is.na(first) && !isTRUE(shiny::isolate(input[[tabset]]) %in% c("RHS", "CBS")[tolower(c("RHS", "CBS")) %in% present])) {
      shiny::updateTabsetPanel(session, tabset, selected = first)
    }
  })
  output$report_no_survey <- shiny::renderUI({
    lang_r()
    if (length(survey_types_r())) return(NULL)
    phrshiny::phr_info_panel(
      phrutils::phr_txt("Load an RHS or CBS mortality dataset to see its report options.",
                        lang = lang_r(), default = "Load an RHS or CBS mortality dataset to see its report options."),
      title = phrutils::phr_txt("No survey dataset", lang = lang_r(), default = "No survey dataset")
    )
  })

  shiny::observe({
    datasets <- datasets_r()
    report <- report_r()
    if (is.null(report)) {
      mei_session$set_report(ctx$new_report(mei_session$get_module("protocol")))
      return()
    }
    if (is.function(report$sync_datasets)) {
      phrutils::phr_try(
        report$sync_datasets(datasets),
        origin = "app_server[sync report datasets]"
      )
    }
  })

  # ---- Assessment info ----
  phrshiny::mod_phr_goals_server("goals", config = app_goals_config())

  # ---- Planning and sampling ----
  phrshiny::mod_phr_planning_sample_size_server(
    "planning_sample_size", lang_r = lang_r,
    config = app_sample_size_config(),
    complete_rv = function(session, which = c("size", "sampling")) {
      phrshiny::phr_planning_complete_rv(session, match.arg(which))
    }
  )

  # ---- Tool design ----
  protocol_r <- phrshiny::phr_get_module_reactive("protocol", session)
  phrshiny::mod_phr_tools_master_server(
    "tools_master", tools = app_tool_definitions(),
    editors_config = app_tools_editors_config(),
    export_prefix = "mei_tools",
    active_tab = shiny::reactive(input$tool_tabs)
  )
  phrshiny::mod_phr_tools_preview_server(
    "tools_preview", tools = app_tool_definitions(),
    active_tab = shiny::reactive(input$tool_tabs)
  )

  # Rebuild the tabset only when the set of added tools (or language) changes
  tool_specs <- app_tool_picker_specs()
  tool_flags_rv <- shiny::reactiveVal(NULL)
  shiny::observe({
    protocol <- protocol_r()
    flags <- vapply(tool_specs, function(sp) isTRUE(protocol[[sp$present_field]]), logical(1))
    if (!identical(shiny::isolate(tool_flags_rv()), flags)) tool_flags_rv(flags)
  })

  output$tool_tabs <- shiny::renderUI({
    lang_r()
    tool_flags_rv()
    protocol <- shiny::isolate(protocol_r())
    tabs <- list()
    for (sp in tool_specs) {
      if (isTRUE(protocol[[sp$present_field]])) {
        tabs <- c(tabs, list(shiny::tabPanel(
          phrutils::phr_txt(sp$tab_label), value = sp$role,
          phrshiny::phr_info_panel(
            phrutils::phr_txt("Tool added. Use the actions above to validate, contextualize and export it; the preview shows the form."),
            title = phrutils::phr_txt(sp$tab_label)
          )
        )))
      }
    }
    if (!length(tabs)) {
      return(phrshiny::phr_info_panel(
        phrutils::phr_txt("No tools added yet. Use the Tools selector above to add the RHS and/or CBS tool."),
        title = phrutils::phr_txt("Tool Design")
      ))
    }
    do.call(shiny::tabsetPanel, c(list(id = "tool_tabs"), tabs))
  })

  # ---- Project save/load and shell (About, logs) ----
  save_project <- phrshiny::phr_project_files_server(
    input, session,
    file_ext = ctx$file_ext, file_version = ctx$file_version, volumes = volumes
  )
  phrshiny::phr_shell_server(
    input, session,
    save_project = save_project,
    log_prefix = ctx$log_prefix,
    about_title = ctx$about_title,
    about = ctx$about,
    lang_r = lang_r
  )
}
