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
    new_protocol = function() app_new_protocol(),
    new_report = function(protocol = NULL) MortalityReport$new(protocol = protocol)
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
  slot <- function(key, label, class, link, pattern, args = NULL) {
    list(key = key, label = label, class = class, link = link, pattern = pattern, args = args)
  }
  hh <- function(code) slot(paste0(code, "_household"), "Household data", MortalityData, FALSE, "household|hh|main",
                            args = list(mortality_type = code))
  roster <- function(code) slot(paste0(code, "_individual"), "Individual roster data", MortalityRosterData, TRUE, "roster|individual|member|person")
  women <- function(code) slot(paste0(code, "_woman"), "Women individual data", MortalityWomenData, TRUE, "wom[ae]n|repro")
  deaths <- function(code) slot(paste0(code, "_death"), "Deaths individual data", MortalityDeathsData, TRUE, "death|mortal")
  migration <- function(code) slot(paste0(code, "_migration"), "Migration individual data", MortalityMigrationData, TRUE, "migration|mig|arrival|departure")

  groups <- list(
    list(id = "tool_rhs_v1", title = "RHS", tab = "RHS", shared_file = TRUE,
         slots = list(hh("rhs"), roster("rhs"), women("rhs"), deaths("rhs"), migration("rhs"))),
    list(id = "tool_cbs_v1", title = "CBS", tab = "CBS", shared_file = TRUE,
         slots = list(hh("cbs"), women("cbs"), deaths("cbs"), migration("cbs")))
  )

  phrshiny::phr_data_config(
    groups = groups,
    tools = defs,
    link_names = c(rhs_individual = "roster", rhs_woman = "women", rhs_death = "deaths",
                   rhs_migration = "migration",
                   cbs_woman = "women", cbs_death = "deaths", cbs_migration = "migration"),
    link_by_self = "uuid", link_by_other = "hh_uuid",
    parent_class = "MortalityData",
    uuid_patterns = c("uuid", "_uuid", "person_id", "individual_id", "instanceID", "_id", "hhid", "hh_id", "id"),
    link_patterns = c("hh_uuid", "_parent_index", "parent_uuid", "_submission__uuid", "hhid", "hh_id"),
    labels = list(
      parent_data = "Household data",
      link_id = "Household identifier",
      shared_file_note = "Sheet of the household file",
      load_parent_first = "Load the household data file first.",
      import_help = "Select the survey file, then assign a sheet to each dataset type. Rows without a sheet are ignored.",
      monitor_empty_title = "No household data available",
      monitor_empty_text = "Import a Household dataset in the Data Import step to see monitoring summaries.",
      monitor_points = "Household points",
      monitor_no_gps = "No household GPS variables (gps_lat, gps_lon) are mapped in the variable map."
    )
  )
}


# ==============================================================================
# SECTION 6 -- Goals and objectives
# ==============================================================================
app_goals_config <- function() {
  fld <- phrshiny::phr_goals_field
  sec <- phrshiny::phr_goals_section
  yes_no <- c("Not set" = "", "Yes" = "TRUE", "No" = "FALSE")
  general <- phrshiny::phr_goals_form_panel(
    "General Information",
    list(
      sec("Assessment Metadata", list(
        fld("assessment_title", "Assessment Title"),
        fld("country_name", "Country Name"),
        fld("month_year", "Month/Year")
      )),
      sec("Report", list(fld("author", "Report Author")))
    )
  )
  rhs <- phrshiny::phr_goals_form_panel(
    "RHS Settings",
    list(sec("Retrospective Household Survey", list(
      fld("recall_start", "Recall Period Start", type = "date"),
      fld("hh_size_max", "Plausible Maximum Household Size", type = "numeric"),
      fld("keep_missing_persons", "Keep Missing Persons in Denominator", type = "select", choices = yes_no),
      fld("use_mid_interval_alt", "Also Show Mid-interval Rate", type = "select", choices = yes_no)
    ))),
    group = "RHS"
  )
  cbs <- phrshiny::phr_goals_form_panel(
    "CBS Settings",
    list(sec("Community-Based Surveillance", list(
      fld("surv_type", "Surveillance Type", type = "select", choices = c("Not set" = "", "Exhaustive", "Sentinel")),
      fld("prop_u5", "Proportion Under 5 Years (0-1)", type = "numeric"),
      fld("prop_male", "Proportion Male (0-1)", type = "numeric")
    ))),
    group = "CBS"
  )
  phrshiny::phr_goals_config(
    info_panels = list(general, rhs, cbs),
    goal_statements = character(0),
    objective_presets = list(),
    secondary_sources = FALSE,
    framework_svg = FALSE,
    objectives = FALSE,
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

app_goals_status <- function(ctx) {
  p <- ctx$module("protocol")
  if (is.null(p)) return("grey")
  if (isTRUE(app_goals_complete_rv(ctx$session)())) return("green")
  if (isTRUE(app_goals_state(p)$any)) "yellow" else "red"
}

app_tools_status <- function(ctx) {
  p <- ctx$module("protocol")
  if (is.null(p)) return("grey")
  roles <- intersect(p$get_tool_names(), vapply(app_tool_definitions(), function(d) d$name, character(1)))
  if (!length(roles)) return("red")
  done <- phrshiny::phr_session_rv(ctx$session, "tools_complete", character(0))()
  if (all(roles %in% done)) "green" else "yellow"
}

app_planning_state <- function(proto) {
  has_rows <- function(field, member) {
    x <- tryCatch(proto$get(field = field, member = member), error = function(e) NULL)
    is.data.frame(x) && nrow(x) > 0L
  }
  list(
    size_rows = has_rows("..sample_rhs", "sample_table") || has_rows("..sample_cbs", "sample_table"),
    drawn = has_rows("..frame_rhs", "drawn_sample_full") || has_rows("..frame_cbs", "drawn_sample_full")
  )
}

app_planning_status <- function(ctx) {
  p <- ctx$module("protocol")
  if (is.null(p)) return("grey")
  st <- app_planning_state(p)
  size_done <- phrshiny::phr_planning_complete_rv(ctx$session, "size")()
  samp_done <- phrshiny::phr_planning_complete_rv(ctx$session, "sampling")()
  size <- if (!st$size_rows) "red" else if (isTRUE(size_done)) "green" else "yellow"
  samp <- if (!st$drawn) "red" else if (isTRUE(samp_done)) "green" else "yellow"
  if (size == "green" && samp == "green") "green"
  else if (size == "red" && samp == "red") "red" else "yellow"
}

# Calculators and sampling methods offered in Planning and Sampling.
app_sample_size_config <- function() {
  cals <- phrshiny::phr_default_sample_calculators()[c("rate", "plan")]
  cals$rate <- app_calc_rate()
  cals$plan <- app_calc_plan()
  phrshiny::phr_sample_size_config(
    calculators = cals,
    site_methods = c("SRS" = "proportional",
                     "Cluster (PPS)" = "cluster"),
    hh_methods = c("SRS" = "simple_random", "Systematic" = "systematic"),
    site_method_designs = c(
      phrshiny::phr_default_site_method_designs(),
      exhaustive = "simple_random", sentinel_pps = "cluster",
      sentinel_purposive = "simple_random"
    ),
    selected_calculators = names(cals),
    sample_fields = c(RHS = "..sample_rhs", CBS = "..sample_cbs"),
    frame_fields = c(RHS = "..frame_rhs", CBS = "..frame_cbs"),
    design_methods = list(
      RHS = list(
        site = c("SRS" = "proportional", "Cluster (PPS)" = "cluster"),
        hh = c("SRS" = "simple_random", "Systematic" = "systematic")
      ),
      CBS = list(
        site = c("Exhaustive" = "exhaustive",
                 "Sentinel (PPS)" = "sentinel_pps",
                 "Sentinel (Purposive)" = "sentinel_purposive"),
        hh = NULL
      )
    )
  )
}

app_quality_complete_rv <- function(session) phrshiny::phr_quality_complete_rv(session)
app_std_complete_rv <- function(session) phrshiny::phr_std_complete_rv(session)

# Data monitoring and quality, per analytics object: red = no monitoring
# tables, yellow = generated, green = marked complete (`complete` = keys).
app_quality_state <- function(datasets, analytics, complete = character(0)) {
  if (!length(datasets %||% list())) return(list(per = character(0), overall = "grey"))
  an <- analytics %||% list()
  per <- vapply(names(an), function(k) {
    m <- tryCatch(an[[k]]$tables$monitoring, error = function(e) NULL)
    if (!length(m)) "red" else if (k %in% complete) "green" else "yellow"
  }, character(1))
  overall <- if (!length(per) || all(per == "red")) "red"
  else if (all(per == "green")) "green" else "yellow"
  list(per = per, overall = overall)
}

app_workflow <- function() {
  step <- phrshiny::phr_workflow_step
  dot <- phrshiny::phr_status_dot
  tbl <- phrshiny::phr_status_table
  flag <- function(o, f) isTRUE(tryCatch(o$get(field = f), error = function(e) FALSE))
  datasets <- function(ctx) ctx$module("datasets") %||% list()
  analytics <- function(ctx) ctx$module("analytics") %||% list()

  std_status <- function(ctx) {
    ds <- datasets(ctx)
    if (!length(ds)) return("grey")
    an_names <- as.character(names(analytics(ctx)))
    std <- vapply(ds, function(o) "standardized" %in%
                    tryCatch(phrshiny::phr_available_stages(o), error = function(e) character(0)), logical(1))
    all_dots <- all(vapply(names(ds), function(nm) {
      flag(ds[[nm]], "..validated") && flag(ds[[nm]], "..standardized") &&
        any(startsWith(an_names, paste0(nm, " / ")))
    }, logical(1)))
    all_marked <- all(names(ds) %in% app_std_complete_rv(ctx$session)())
    if (all_dots || all_marked) "green" else if (!any(std)) "red" else "yellow"
  }
  std_detail <- function(ctx) {
    ds <- datasets(ctx)
    if (!length(ds)) return(NULL)
    tx <- ctx$tx
    an_names <- as.character(names(analytics(ctx)))
    dd <- function(ok, yes, no) dot(if (ok) "green" else "red", if (ok) tx(yes) else tx(no))
    row <- function(label, fn) list(label = label, cells = lapply(names(ds), function(nm) fn(nm, ds[[nm]])))
    tbl(names(ds), list(
      row(tx("Validation"), function(nm, o) dd(flag(o, "..validated"), "Validated", "Not validated")),
      row(tx("Standardization"), function(nm, o) dd(flag(o, "..standardized"), "Standardized", "Not standardized")),
      row(tx("Generate Analytics"), function(nm, o)
        dd(any(startsWith(an_names, paste0(nm, " / "))), "Analytics generated", "Not generated"))
    ))
  }

  quality_st <- function(ctx) {
    app_quality_state(datasets(ctx), analytics(ctx), app_quality_complete_rv(ctx$session)())
  }
  quality_detail <- function(ctx) {
    qs <- quality_st(ctx)
    tx <- ctx$tx
    ttl <- c(grey = tx("No data imported"), red = tx("Analytics and monitoring tables not generated"),
             yellow = tx("Monitoring tables generated, not marked complete"), green = tx("Marked complete"))
    keys <- names(qs$per)
    if (!length(keys)) {
      return(tbl(NULL, list(list(label = tx("Checks Reviewed"),
                                 cells = list(dot(qs$overall, ttl[[qs$overall]]))))))
    }
    tbl(keys, list(list(label = tx("Checks Reviewed"),
                        cells = lapply(keys, function(k) dot(qs$per[[k]], ttl[[qs$per[[k]]]])))),
        vertical = TRUE)
  }

  phrshiny::phr_workflow(
    steps = list(
      step("goals", "Assessment Info",
           "Describe the assessment and set the report parameters.",
           "glyphicon-list-alt", status = app_goals_status),
      step("tool_design", "Tool Design",
           "Add the RHS and/or CBS tools, then validate and export them.",
           "glyphicon-wrench", status = app_tools_status),
      step("planning", "Planning and Sampling",
           "Plan the assessment and design the sampling.",
           "glyphicon-th-list", status = app_planning_status),
      step("import", "Data Import", "Import the collected data.",
           "glyphicon-import",
           status = function(ctx) if (length(ctx$module("datasets") %||% list())) "green" else "red"),
      step("standardization", "Data Standardization",
           "Standardize the imported data to the expected structure and variables.",
           "glyphicon-sort-by-attributes", status = std_status, detail = std_detail),
      step("quality", "Data Monitoring and Quality",
           "Monitor data collection progress and review data quality checks.",
           "glyphicon-check", status = function(ctx) quality_st(ctx)$overall, detail = quality_detail),
      step("reporting", "Reporting",
           "Generate the assessment report.",
           "glyphicon-file")
    ),
    sidebar = list(
      list(value = "goals"), list(value = "tool_design"), list(value = "planning"), list(value = "import"),
      list(value = "standardization"), list(value = "quality"), list(value = "reporting")
    )
  )
}


# ==============================================================================
# SECTION 8 -- Generic helpers (nothing to change)
# ==============================================================================
`%||%` <- function(x, y) if (is.null(x)) y else x
