# Wide sample size calculators: inputs on the left, the Calculate button and a
# fixed results box on the right. They replace the default `rate` and `plan`
# calculators of phrshiny (same ids, arguments and calculations).

app_calc_css <- function() {
  tags$style(HTML("
    .app-calc-result{border:1px solid #cfd6dd; border-radius:6px; background:#f8fafc;
      padding:8px 12px; margin-top:12px;}
    .app-calc-result-title{font-size:12px; font-weight:600; text-transform:uppercase;
      letter-spacing:.04em; color:#5b6670; margin-bottom:6px;}
    .app-calc-result-row{display:flex; justify-content:space-between; align-items:baseline;
      gap:12px; padding:6px 0; border-top:1px solid #e3e8ed;}
    .app-calc-result-row:first-of-type{border-top:none;}
    .app-calc-result-label{font-size:13px; color:#333;}
    .app-calc-result-value{font-size:18px; font-weight:600; color:#1b4f8a;
      font-variant-numeric:tabular-nums; white-space:nowrap;}
    .app-calc-result-value .shiny-text-output{background:none; border:none; padding:0;
      margin:0; font:inherit; color:inherit;}
  "))
}

# Box of labelled results; `rows` is a named character vector of
# label = namespaced output id.
app_calc_result_box <- function(rows) {
  div(
    class = "app-calc-result",
    div(class = "app-calc-result-title", "Results"),
    lapply(seq_along(rows), function(i) {
      div(
        class = "app-calc-result-row",
        span(class = "app-calc-result-label", names(rows)[i]),
        span(class = "app-calc-result-value", textOutput(rows[[i]], inline = TRUE))
      )
    })
  )
}

# Two-column panel: inputs left, button and results right.
app_calc_wide_panel <- function(title, inputs, button_id, results) {
  phrshiny::phr_calc_panel(
    title,
    app_calc_css(),
    fluidRow(
      column(6, inputs),
      column(
        6,
        actionButton(button_id, "Calculate", icon = icon("calculator"),
                     class = "btn-primary", style = "width:100%;"),
        app_calc_result_box(results)
      )
    )
  )
}

app_fmt <- function(x) if (is.null(x) || length(x) == 0L || is.na(x)) "\u2014" else format(x, big.mark = ",")

app_need_design <- function(ctx) {
  design <- ctx$design()
  if (is.null(design)) {
    showNotification("Inappropriate sampling design chosen. Stopping operation.", type = "warning")
  }
  design
}

# The design effect only applies to cluster designs.
app_toggle_design_effect <- function(session, id, is_cluster) {
  shinyjs::toggleState(id, condition = is_cluster)
  shinyjs::runjs(sprintf("$('#%s').prop('readonly', %s);", session$ns(id),
                         tolower(as.character(!is_cluster))))
}

app_calc_rate <- function() {
  phrshiny::phr_sample_calculator(
    id = "rate", label = "Rate", width = 6L,
    unselected_args = list(
      rate_indicator = NA_character_, rate_expected_rate = NA_real_,
      rate_precision = NA_real_, rate_nonresponse = NA_real_,
      rate_design_effect = NA_real_, rate_recall_days = NA_real_,
      rate_avg_hh_size = NA_real_, rate_fpc = FALSE
    ),
    ui = function(id) {
      ns <- NS(id)
      app_calc_wide_panel(
        "Rate Sample Size",
        inputs = tagList(
          selectInput(ns("indicator"), "Select Indicator:",
                      choices = c("Crude Death Rate", "Other"), selected = "Crude Death Rate"),
          numericInput(ns("expected_rate"), "Expected Death Rate:", value = 0.5, min = 0, max = 100),
          numericInput(ns("precision"), "Desired Precision:", value = 0.1, min = 0.01, max = 50),
          numericInput(ns("nonresponse"), "Non-response Rate (%):", value = 10, min = 0, max = 100),
          numericInput(ns("design_effect"), "Design Effect:", value = 1, min = 1),
          numericInput(ns("recall_days"), "Number of Recall Days:", value = 30, min = 1),
          numericInput(ns("avg_hh_size"), "Average Household Size:", value = 5, min = 1),
          checkboxInput(ns("fpc"), "Apply FPC?", value = FALSE)
        ),
        button_id = ns("calculate"),
        results = c("Total Households" = ns("total_households"),
                    "Total People" = ns("total_people"),
                    "Total Person-Time" = ns("total_person_time"))
      )
    },
    server = function(id, ctx) {
      moduleServer(id, function(input, output, session) {
        size <- reactiveVal(NULL)
        observe(app_toggle_design_effect(session, "design_effect",
                                         identical(ctx$design(), "cluster")))
        observeEvent(input$calculate, {
          design <- app_need_design(ctx)
          if (is.null(design)) return()
          phrutils::phr_try({
            size(phr::calculate_sample_size_rate(
              expected_rate = input$expected_rate,
              desired_precision = input$precision,
              non_response_rate = input$nonresponse,
              design = design,
              design_effect = input$design_effect,
              number_clusters = NULL,
              recall_days = input$recall_days,
              average_household_size = input$avg_hh_size,
              fpc = input$fpc,
              total_population = ctx$total_population(),
              confidence_level = 0.95,
              multiplier = 10000
            ))
          }, on_error = "warn",
          origin = phrutils::phr_txt("Planning: Mortality Sample"),
          hint = phrutils::phr_txt("Check numeric inputs or missing data fields if this fails."))
        })
        output$total_households <- renderText(app_fmt(size()[1]))
        output$total_people <- renderText(app_fmt(size()[2]))
        output$total_person_time <- renderText(app_fmt(size()[3]))
        list(args = function() list(
          rate_indicator = input$indicator,
          rate_expected_rate = input$expected_rate,
          rate_precision = input$precision,
          rate_nonresponse = input$nonresponse,
          rate_design_effect = input$design_effect,
          rate_recall_days = input$recall_days,
          rate_avg_hh_size = input$avg_hh_size,
          rate_fpc = input$fpc
        ))
      })
    }
  )
}

app_calc_plan <- function() {
  phrshiny::phr_sample_calculator(
    id = "plan", label = "Plan", width = 6L,
    unselected_args = list(
      teams = NA_real_, avg_interview_time = NA_real_, clusters_per_day = NA_real_,
      enumerators_per_team = NA_real_, avg_rest_time = NA_real_, avg_travel_time = NA_real_,
      start_time = NA_character_, end_time = NA_character_
    ),
    ui = function(id) {
      ns <- NS(id)
      app_calc_wide_panel(
        "Data Collection Planning",
        inputs = tagList(
          numericInput(ns("sample_size_plan"), "Total Sample Size", value = 1, min = 1),
          numericInput(ns("n_teams"), "Number of Teams", value = 2, min = 1),
          numericInput(ns("n_enum"), "Enumerators per Team", value = 3, min = 1),
          numericInput(ns("clusters_per_day"), "Clusters per Day", value = 2, min = 1),
          numericInput(ns("interview_time"), "Interview Time (minutes)", value = 30, min = 1),
          numericInput(ns("travel_time"), "Travel Time (minutes)", value = 30, min = 0),
          numericInput(ns("rest_time"), "Rest Time (minutes)", value = 60, min = 0),
          textInput(ns("start_time"), "Start Time", value = "08:00"),
          textInput(ns("end_time"), "End Time", value = "17:00")
        ),
        button_id = ns("calculate"),
        results = c("Interviews / Enumerator / Day" = ns("interviews_per_enumday"),
                    "Estimated Days" = ns("days"),
                    "Recommended Cluster Size" = ns("psu_size"),
                    "Recommended Clusters" = ns("psus_needed"))
      )
    },
    server = function(id, ctx) {
      moduleServer(id, function(input, output, session) {
        interviews_per_enumday <- reactiveVal(NULL)
        days <- reactiveVal(NULL)
        psus_needed <- reactiveVal(NULL)
        psu_size <- reactiveVal(NULL)
        observeEvent(input$calculate, {
          design <- app_need_design(ctx)
          if (is.null(design)) return()
          phrutils::phr_try({
            plan <- phr::estimate_field_plan(
              sample_design = design,
              number_of_teams = input$n_teams,
              enumerators_per_team = input$n_enum,
              number_of_psu_per_team_per_day = input$clusters_per_day,
              start_time = input$start_time,
              end_time = input$end_time,
              average_interview_time = input$interview_time,
              average_travel_time = input$travel_time,
              average_rest_time = input$rest_time,
              total_sample_size = input$sample_size_plan
            )
            interviews_per_enumday(plan[["num_interview_per_enum_per_day"]])
            days(plan[["num_days"]])
            if (design == "cluster") {
              psus_needed(plan[["num_psu_needed"]])
              psu_size(plan[["psu_size"]])
            } else {
              psus_needed(NULL)
              psu_size(NULL)
            }
          }, on_error = "warn",
          origin = phrutils::phr_txt("Planning: Survey Days"),
          hint = phrutils::phr_txt("Check time fields or numeric entries if this fails."))
        })
        output$interviews_per_enumday <- renderText(app_fmt(interviews_per_enumday()))
        output$days <- renderText(app_fmt(days()))
        output$psus_needed <- renderText(app_fmt(psus_needed()))
        output$psu_size <- renderText(app_fmt(psu_size()))
        list(args = function() list(
          teams = input$n_teams,
          avg_interview_time = input$interview_time,
          clusters_per_day = input$clusters_per_day,
          enumerators_per_team = input$n_enum,
          avg_rest_time = input$rest_time,
          avg_travel_time = input$travel_time,
          start_time = input$start_time,
          end_time = input$end_time
        ))
      })
    }
  )
}
