#' The application User-Interface
#'
#' @param request Internal parameter for `{shiny}`.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_ui <- function(request) {
  lang <- "en"

  fluidPage(
    golem_add_external_resources(),

    # Top header: brand and global controls
    tags$header(
      class = "phr-header",
      tags$img(src = "www/img/mei-logo.jpg", alt = "MEI", class = "phr-header__logo"),
      textOutput("app_title", container = tags$h1, inline = FALSE) |>
        htmltools::tagAppendAttributes(class = "phr-header__title"),
      div(
        class = "phr-header__right",
        uiOutput("phr_project_status", inline = TRUE),
        phrshiny::phr_language_selector("global_language", selected = lang)
      )
    ),

    # Horizontal menu bar directly under the header
    tags$nav(class = "navbar navbar-default phr-menubar",
             div(class = "container-fluid",
                 uiOutput("app_menu", container = tags$ul, class = "nav navbar-nav")
             )
    ),

    # Assessment-step sidebar drives the (visually hidden) workflow_nav tabset
    div(
      class = "phr-shell",
      phrshiny::phr_workflow_sidebar_ui(app_workflow(), label = "Assessment steps"),
      div(class = "phr-workspace",
        uiOutput("phr_guidance"),
        navbarPage(
          title = NULL,
          id = "workflow_nav",
          collapsible = TRUE,
          fluid = TRUE,

          tabPanel(textOutput("tab_title_goals", inline = TRUE), value = "goals",
                   phrshiny::mod_phr_goals_ui("goals", config = app_goals_config())),
          tabPanel(textOutput("tab_title_tool_design", inline = TRUE), value = "tool_design",
                   phrshiny::mod_phr_tools_master_ui("tools_master", tools = app_tool_definitions()),
                   shiny::div(
                     style = "display:flex; gap:15px; align-items:stretch; padding:0 15px;",
                     shiny::div(
                       style = "flex:0 0 40%; min-width:0; position:relative; min-height:300px;",
                       shiny::div(
                         style = "position:absolute; top:0; right:0; bottom:0; left:0; overflow-y:auto; overflow-x:hidden;",
                         uiOutput("tool_tabs")
                       )
                     ),
                     shiny::div(
                       style = "flex:1 1 0; min-width:0;",
                       phrshiny::mod_phr_tools_preview_ui("tools_preview")
                     )
                   )),
          tabPanel(textOutput("tab_title_planning", inline = TRUE), value = "planning",
                   phrshiny::mod_phr_planning_sample_size_ui("planning_sample_size", config = app_sample_size_config())),
          tabPanel(textOutput("tab_title_import", inline = TRUE), value = "import",
                   phrshiny::mod_phr_data_import_ui("data_import")),
          tabPanel(textOutput("tab_title_monitoring", inline = TRUE), value = "monitoring",
                   uiOutput("phr_ph_monitoring")),
          tabPanel(textOutput("tab_title_reporting", inline = TRUE), value = "reporting",
                   shiny::tagList(
                     mod_report_group_ui("report_group"),
                     phrshiny::mod_phr_reporting_ui("reporting")
                   ))
        )
      )
    ),

    # Hidden save button clicked by the Save Project menu items (see app_server.R)
    tags$div(
      style = "display: none;",
      shinyFiles::shinySaveButton(
        id = "save_project",
        label = "Save Project",
        title = "Save MEI Project",
        filename = "MEI_Project",
        filetype = stats::setNames(list(app_context()$file_ext), app_context()$file_ext)
      )
    ),

    tags$script(HTML(
      "Shiny.addCustomMessageHandler('phr_click_element', function(id) { var el = document.getElementById(id); if (el) { el.click(); } });"
    ))
  )
}

#' Add external Resources to the Application
#'
#' @import shiny
#' @importFrom golem add_resource_path activate_js favicon bundle_resources
#' @noRd
golem_add_external_resources <- function() {
  add_resource_path(
    "www",
    app_sys("app/www")
  )

  tags$head(
    phrshiny::phr_use_assets(theme = app_context()$theme$css, vars = app_context()$theme$vars),
    favicon(),
    bundle_resources(
      path = app_sys("app/www"),
      app_title = "meiApp"
    ),
    tags$title("MEI Application")
  )
}

#' Navbar menu items
#'
#' Rendered server-side (`output$app_menu`) so labels follow the selected
#' language without reloading the page.
#'
#' @param lang Language code.
#' @noRd
app_menu_ui <- function(lang = "en") {
  tags$li(class = "dropdown",
    tags$a(href = "#", class = "dropdown-toggle",
           phrutils::phr_txt("File", lang = lang), `data-toggle` = "dropdown"),
    tags$ul(class = "dropdown-menu",
      tags$li(
        tags$a(href = "#", id = "new_project_btn",
               onclick = "Shiny.setInputValue('new_project_btn', Date.now());",
               tags$span(class = "glyphicon glyphicon-file"),
               " ", phrutils::phr_txt("New Project", lang = lang))
      ),
      tags$li(
        tags$div(
          style = "padding: 5px 15px;",
          shiny::fileInput(
            "load_project_file",
            label = NULL,
            accept = paste0(".", app_context()$file_ext),
            buttonLabel = phrutils::phr_txt("Open Project", lang = lang),
            placeholder = phrutils::phr_txt("No file selected", lang = lang)
          )
        )
      ),
      tags$li(class = "divider"),
      tags$li(
        tags$a(href = "#", id = "save_project_btn",
               onclick = "Shiny.setInputValue('save_project_btn', Date.now());",
               tags$span(class = "glyphicon glyphicon-floppy-disk"),
               " ", phrutils::phr_txt("Save Project", lang = lang))
      ),
      tags$li(
        tags$a(href = "#", id = "save_project_as_btn",
               onclick = "document.getElementById('save_project').click();",
               tags$span(class = "glyphicon glyphicon-floppy-save"),
               " ", phrutils::phr_txt("Save Project As...", lang = lang))
      )
    )
  )
}
