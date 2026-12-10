# ==============================================================================
# app_context.R -- EVERYTHING that makes this app "MEI"
# ==============================================================================
#
# Starting point copied from phrshiny's `inst/templates/app_context_template.R`
# (reference implementations: iphraApp and rhaApp). Do NOT rename the functions
# (`app_context()`, `app_workflow()`, `app_tool_definitions()`, ...): they are
# the interface that `app_ui.R` / `app_server.R` call.
#
# SECTIONS
#   1 Identity and branding   2 Protocol            3 Tool inventory
#   4 Tool contextualization  5 Data modules        6 Goals and objectives
#   7 Workflow and status     8 Generic helpers
#
# Step ids in section 7 must equal the tab `value`s in app_ui.R.
# ==============================================================================


# ==============================================================================
# SECTION 1 -- Identity and branding
# ==============================================================================
app_context <- function() {
  list(
    file_ext = "mei",
    file_version = "1.0.0",
    theme = list(css = "www/css/app-theme.css", vars = list()),
    api_requirements = list(
      phr = c("SurveyProtocol"),
      phrutils = c("phr_txt", "phr_message", "phr_try")
    ),
    api_init_checks = list(),
    app_package = "meiApp",
    app_label = "meiApp",
    project_name = "MEI",
    title = "MEI Application",
    log_prefix = "mei_logs_",
    about_title = "About MEI",
    about = function() {
      shiny::tagList(
        shiny::h3("MEI Application"),
        shiny::p("Version: 0.0.0.9000"),
        shiny::p("Describe your application here.")
      )
    },
    settings = function() list(),
    livelihoods = NULL,
    new_protocol = function() app_new_protocol()
  )
}


# ==============================================================================
# SECTION 2 -- Protocol
# ==============================================================================
# TODO: replace with a MEI-specific subclass of phr::SurveyProtocol if needed.
app_new_protocol <- function() {
  MortalityProtocol$new(
    assessment_title = "MEI",
    country_name = "TBD",
    month_year = format(Sys.Date(), "%Y-%m-01")
  )
}


# ==============================================================================
# SECTION 3 -- Tool inventory
# ==============================================================================
# TODO: replace the placeholder with the real MEI data collection tools.
app_tool_definitions <- function() {
  list(
    list(name = "tool_rhs_v1", label = "RHS", code = "rhs"),
    list(name = "tool_cbs_v1", label = "CBS", code = "cbs")
  )
}

app_tool_picker_specs <- function() {
  s <- function(id, role, present, bank, tab) {
    list(id = id, role = role, present_field = present, bank_tool = bank, tab_label = tab)
  }
  list(
    s("tools_rhs", "tool_rhs_v1", ".tool_rhs", "rhs", "RHS Survey"),
    s("tools_cbs", "tool_cbs_v1", ".tool_cbs", "cbs", "CBS Survey")
  )
}


# ==============================================================================
# SECTION 4 -- Tool contextualization (optional editors)
# ==============================================================================
app_tools_editors_config <- function() {
  phrshiny::phr_tools_editors_config(
    core_lists = list(admin = c("zone", "village")),
    core_titles = c(admin = "Locations"),
    filter_lists = c("zone", "village"),
    sectoral_specs = list(),
    barrier_specs = list(),
    vaccination_specs = list(),
    is_household = function(tool) inherits(tool, "HouseholdTool")
  )
}


# ==============================================================================
# SECTION 5 -- Data modules (import, standardization, quality, cleaning)
# ==============================================================================
app_data_config <- function() {
  defs <- app_tool_definitions()
  groups <- lapply(defs, function(d) list(
    id = d$name, title = d$label,
    slots = list(list(key = d$code, label = paste(d$label, "data"),
                      class = "MortalityData", link = FALSE, pattern = ""))
  ))
  phrshiny::phr_data_config(
    groups = groups,
    tools = defs,
    uuid_patterns = c("uuid", "_uuid", "instanceID", "_id", "id")
  )
}


# ==============================================================================
# SECTION 6 -- Goals and objectives
# ==============================================================================
app_goals_config <- function() {
  fld <- phrshiny::phr_goals_field
  sec <- phrshiny::phr_goals_section
  general <- phrshiny::phr_goals_form_panel(
    "General Information",
    list(sec("Assessment Metadata", list(
      fld("assessment_title", "Assessment Title"),
      fld("country_name", "Country Name"),
      fld("month_year", "Month/Year")
    )))
  )
  phrshiny::phr_goals_config(
    info_panels = list(general),
    goal_statements = character(0),
    objective_presets = list(),
    complete_key = "goals_complete"
  )
}


# ==============================================================================
# SECTION 7 -- Workflow and status
# ==============================================================================
app_goals_complete_rv <- function(session) phrshiny::phr_session_rv(session, "goals_complete", FALSE)

app_goals_state <- function(proto) {
  meta <- tryCatch(proto$get(field = "..metadata"), error = function(e) NULL)
  required <- c("assessment_title", "country_name", "month_year")
  any_content <- !is.null(meta) && any(vapply(required, function(f) {
    x <- meta[[f]]
    !is.null(x) && length(x) > 0 && any(!is.na(x) & nzchar(trimws(as.character(x))))
  }, logical(1)))
  list(any = any_content)
}

app_tools_status <- function(ctx) {
  p <- ctx$module("protocol")
  if (is.null(p)) return("grey")
  roles <- intersect(p$get_tool_names(), vapply(app_tool_definitions(), function(d) d$name, character(1)))
  if (!length(roles)) return("red")
  done <- phrshiny::phr_session_rv(ctx$session, "tools_complete", character(0))()
  if (all(roles %in% done)) "green" else "yellow"
}

app_workflow <- function() {
  step <- phrshiny::phr_workflow_step
  phrshiny::phr_workflow(
    steps = list(
      step("tool_design", "Tool Design",
           "Add the RHS and/or CBS tools, then validate and export them.",
           "glyphicon-wrench", status = app_tools_status),
      step("planning", "Planning and Sampling",
           "Plan the assessment and design the sampling.",
           "glyphicon-th-list", placeholder = TRUE),
      step("import", "Data Import", "Import the collected data.",
           "glyphicon-import",
           status = function(ctx) if (length(ctx$module("datasets") %||% list())) "green" else "red"),
      step("monitoring", "Data Monitoring and Quality",
           "Monitor data collection progress and data quality.",
           "glyphicon-eye-open", placeholder = TRUE),
      step("reporting", "Reporting",
           "Generate the assessment report.",
           "glyphicon-file", placeholder = TRUE)
    ),
    sidebar = list(
      list(value = "tool_design"), list(value = "planning"), list(value = "import"),
      list(value = "monitoring"), list(value = "reporting")
    )
  )
}


# ==============================================================================
# SECTION 8 -- Generic helpers (nothing to change)
# ==============================================================================
`%||%` <- function(x, y) if (is.null(x)) y else x
