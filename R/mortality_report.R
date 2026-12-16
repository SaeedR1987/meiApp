#' Mortality report
#'
#' MEI-specific report for mortality assessments. Extends [phr::Report],
#' which holds a protocol, datasets and data analytics objects.
#'
#' The `.`-prefixed active bindings are read-only getters for the Quarto params
#' declared in the RHS and CBS parameterized templates
#' (`inst/resources/*_params.qmd`). Where the information lives in the protocol
#' or in the report's datasets the binding reads it from there; the
#' user-defined settings come from the protocol's metadata (entered in the
#' Assessment Info step). When nothing is set the binding returns `NULL`, in
#' which case the template uses its own default.
#'
#' @export
MortalityReport <- R6::R6Class(
  "MortalityReport",
  inherit = phr::Report,
  public = list(
    #' @description Create a new mortality report.
    #' @param ... Arguments passed to `phr::Report$new()`.
    initialize = function(...) {
      super$initialize(...)
      phrutils::phr_message(
        "MortalityReport initialized.",
        origin = "MortalityReport$initialize"
      )
      invisible(self)
    },

    #' @description Mirror the mortality datasets of a named list of
    #'   [phr::Data] objects into `..datasets`. Only [MortalityData] objects
    #'   are kept, at most one per survey type (`"rhs"`, `"cbs"`; see
    #'   `..datasets_registry`), stored under the type name. Entries no longer
    #'   present are removed. Linked datasets (roster, women, deaths,
    #'   migration) are held by their parent `MortalityData`.
    #' @param datasets Named list of `phr::Data` objects (e.g. the session's
    #'   `"datasets"` module).
    #' @return Invisibly returns `self`.
    sync_datasets = function(datasets) {
      registry <- private$..datasets_registry()
      datasets <- datasets %||% list()
      wanted <- list()
      for (obj in datasets) {
        type <- if (inherits(obj, "MortalityData")) obj$.mortality_type else NULL
        if (!is.null(type) && type %in% names(registry) && is.null(wanted[[type]])) {
          wanted[[type]] <- obj
        }
      }
      current <- private$..datasets
      for (nm in setdiff(names(current), names(wanted))) {
        self$remove(field = "..datasets", name = nm)
      }
      for (nm in names(wanted)) {
        if (!identical(current[[nm]], wanted[[nm]])) {
          self$add(field = "..datasets", object = wanted[[nm]], name = nm, overwrite = TRUE)
        }
      }
      # Drop a group column that no longer exists in the household data
      grp <- private$..group
      if (!is.null(grp) && !grp$column %in% private$..household_columns(grp$type)) {
        private$..group <- NULL
      }
      invisible(self)
    },

    #' @description Set the household-level column used to group results in
    #'   the report templates (the `group` Quarto param).
    #' @param type Survey type the column belongs to, `"rhs"` or `"cbs"`.
    #' @param column Name of a column of that type's raw household data.
    #'   `NULL` or `""` clears the selection.
    #' @return Invisibly returns `self`.
    set_group = function(type = NULL, column = NULL) {
      if (is.null(column) || length(column) != 1L || is.na(column) || !nzchar(column)) {
        private$..group <- NULL
        return(invisible(self))
      }
      registry <- private$..datasets_registry()
      if (!is.character(type) || length(type) != 1L || !type %in% names(registry)) {
        phrutils::phr_error(
          message = "Group type must be a survey type.",
          origin = "MortalityReport$set_group",
          hint = paste0("Allowed types: ", paste(names(registry), collapse = ", "))
        )
      }
      if (!column %in% private$..household_columns(type)) {
        phrutils::phr_error(
          message = paste0("Column '", column, "' is not in the ", toupper(type), " household data."),
          origin = "MortalityReport$set_group"
        )
      }
      private$..group <- list(type = type, column = column)
      invisible(self)
    },

    #' @description Store the CBS population denominators table (the
    #'   `pop_table` Quarto param). Rows with no values are dropped; an empty
    #'   table clears it.
    #' @param pop_table A `data.frame` with columns `zone`, `period_start`,
    #'   `period_end` and `pop`, or `NULL` to clear.
    #' @return Invisibly returns `self`.
    set_pop_table = function(pop_table = NULL) {
      cols <- c("zone", "period_start", "period_end", "pop")
      if (is.null(pop_table)) {
        private$..pop_table <- NULL
        return(invisible(self))
      }
      if (!is.data.frame(pop_table) || !all(cols %in% names(pop_table))) {
        phrutils::phr_error(
          message = "The population table must be a data frame with the required columns.",
          origin = "MortalityReport$set_pop_table",
          hint = paste0("Required columns: ", paste(cols, collapse = ", "))
        )
      }
      df <- as.data.frame(pop_table[, cols, drop = FALSE], stringsAsFactors = FALSE)
      df$zone <- as.character(df$zone)
      to_date <- function(x) {
        if (inherits(x, "Date")) return(x)
        x <- as.character(x)
        x[!nzchar(trimws(x))] <- NA
        as.Date(x)
      }
      df$period_start <- to_date(df$period_start)
      df$period_end <- to_date(df$period_end)
      df$pop <- suppressWarnings(as.numeric(df$pop))
      empty <- (is.na(df$zone) | !nzchar(trimws(df$zone))) &
        is.na(df$period_start) & is.na(df$period_end) & is.na(df$pop)
      df <- df[!empty, , drop = FALSE]
      rownames(df) <- NULL
      private$..pop_table <- if (nrow(df)) df else NULL
      invisible(self)
    },

    #' @description Add an object to the report. Entries of `..datasets` must
    #'   be named after a survey type in `..datasets_registry` and be a
    #'   `MortalityData` object of that type.
    #' @param field,object,name,overwrite See [phr::Report].
    add = function(field, object, name = NULL, overwrite = FALSE) {
      if (identical(field, "..datasets")) {
        registry <- private$..datasets_registry()
        ok <- is.character(name) && length(name) == 1 && name %in% names(registry) &&
          inherits(object, registry[[name]]) &&
          identical(object$.mortality_type, name)
        if (!ok) {
          phrutils::phr_error(
            message = "Datasets must be a MortalityData object named after its type.",
            origin = "MortalityReport$add",
            hint = paste0("Allowed names: ", paste(names(registry), collapse = ", "))
          )
        }
      }
      super$add(field = field, object = object, name = name, overwrite = overwrite)
    },

    #' @description Get Quarto parameters for rendering. Extends
    #'   `phr::Report$get_quarto_params()` with the RHS and CBS mortality
    #'   template params.
    #' @return A named list of parameters to pass to Quarto rendering.
    get_quarto_params = function() {
      params <- super$get_quarto_params()

      c(
        params,
        list(
          location = self$.location,
          author = self$.author,
          rhs_household_data = private$..sanitize_quarto_df(self$.rhs_household_data),
          rhs_roster_data = private$..sanitize_quarto_df(self$.rhs_roster_data),
          rhs_births_data = private$..sanitize_quarto_df(self$.rhs_births_data),
          rhs_deaths_data = private$..sanitize_quarto_df(self$.rhs_deaths_data),
          rhs_migration_data = private$..sanitize_quarto_df(self$.rhs_migration_data),
          cbs_household_data = private$..sanitize_quarto_df(self$.cbs_household_data),
          cbs_births_data = private$..sanitize_quarto_df(self$.cbs_births_data),
          cbs_deaths_data = private$..sanitize_quarto_df(self$.cbs_deaths_data),
          cbs_migration_data = private$..sanitize_quarto_df(self$.cbs_migration_data),
          rhs_household_vars = self$.rhs_household_vars,
          rhs_household_vals = self$.rhs_household_vals,
          rhs_roster_vars = self$.rhs_roster_vars,
          rhs_roster_vals = self$.rhs_roster_vals,
          rhs_births_vars = self$.rhs_births_vars,
          rhs_births_vals = self$.rhs_births_vals,
          rhs_deaths_vars = self$.rhs_deaths_vars,
          rhs_deaths_vals = self$.rhs_deaths_vals,
          rhs_migration_vars = self$.rhs_migration_vars,
          rhs_migration_vals = self$.rhs_migration_vals,
          cbs_household_vars = self$.cbs_household_vars,
          cbs_household_vals = self$.cbs_household_vals,
          cbs_births_vars = self$.cbs_births_vars,
          cbs_births_vals = self$.cbs_births_vals,
          cbs_deaths_vars = self$.cbs_deaths_vars,
          cbs_deaths_vals = self$.cbs_deaths_vals,
          cbs_migration_vars = self$.cbs_migration_vars,
          cbs_migration_vals = self$.cbs_migration_vals,
          recall_start = self$.recall_start,
          recall_end = self$.recall_end,
          design = self$.design,
          hh_target = self$.hh_target,
          hh_size_max = self$.hh_size_max,
          rate_unit = self$.rate_unit,
          age_max = self$.age_max,
          keep_missing_persons = self$.keep_missing_persons,
          use_mid_interval_alt = self$.use_mid_interval_alt,
          surv_start = self$.surv_start,
          surv_end = self$.surv_end,
          surv_type = self$.surv_type,
          pop_table = self$.pop_table,
          prop_u5 = self$.prop_u5,
          prop_male = self$.prop_male,
          group = self$.group
        )
      )
    }
  ),

  active = list(
    # ---- Shared (RHS and CBS) ----
    #' @field .location Report location: the protocol's `country_name`.
    .location = function() private$..protocol_meta("country_name"),
    #' @field .author Report author.
    .author = function() private$..protocol_meta("author"),
    #' @field .rhs_household_data Raw household data of the RHS `MortalityData`.
    .rhs_household_data = function() private$..mortality_data("rhs", "household"),
    #' @field .rhs_roster_data Raw data of the RHS linked roster dataset.
    .rhs_roster_data = function() private$..mortality_data("rhs", "roster"),
    #' @field .rhs_births_data Raw data of the RHS linked women dataset.
    .rhs_births_data = function() private$..mortality_data("rhs", "women"),
    #' @field .rhs_deaths_data Raw data of the RHS linked deaths dataset.
    .rhs_deaths_data = function() private$..mortality_data("rhs", "deaths"),
    #' @field .rhs_migration_data Raw data of the RHS linked migration dataset.
    .rhs_migration_data = function() private$..mortality_data("rhs", "migration"),
    #' @field .cbs_household_data Raw household data of the CBS `MortalityData`.
    .cbs_household_data = function() private$..mortality_data("cbs", "household"),
    #' @field .cbs_births_data Raw data of the CBS linked women dataset.
    .cbs_births_data = function() private$..mortality_data("cbs", "women"),
    #' @field .cbs_deaths_data Raw data of the CBS linked deaths dataset.
    .cbs_deaths_data = function() private$..mortality_data("cbs", "deaths"),
    #' @field .cbs_migration_data Raw data of the CBS linked migration dataset.
    .cbs_migration_data = function() private$..mortality_data("cbs", "migration"),
    #' @field .rhs_household_vars Named list (variable role -> column name) from the dataset's `..variable_map`, or `NULL`.
    .rhs_household_vars = function() private$..mortality_map("rhs", "household", "variable"),
    #' @field .rhs_roster_vars Named list (variable role -> column name) from the dataset's `..variable_map`, or `NULL`.
    .rhs_roster_vars = function() private$..mortality_map("rhs", "roster", "variable"),
    #' @field .rhs_births_vars Named list (variable role -> column name) from the dataset's `..variable_map`, or `NULL`.
    .rhs_births_vars = function() private$..mortality_map("rhs", "women", "variable"),
    #' @field .rhs_deaths_vars Named list (variable role -> column name) from the dataset's `..variable_map`, or `NULL`.
    .rhs_deaths_vars = function() private$..mortality_map("rhs", "deaths", "variable"),
    #' @field .rhs_migration_vars Named list (variable role -> column name) from the dataset's `..variable_map`, or `NULL`.
    .rhs_migration_vars = function() private$..mortality_map("rhs", "migration", "variable"),
    #' @field .cbs_household_vars Named list (variable role -> column name) from the dataset's `..variable_map`, or `NULL`.
    .cbs_household_vars = function() private$..mortality_map("cbs", "household", "variable"),
    #' @field .cbs_births_vars Named list (variable role -> column name) from the dataset's `..variable_map`, or `NULL`.
    .cbs_births_vars = function() private$..mortality_map("cbs", "women", "variable"),
    #' @field .cbs_deaths_vars Named list (variable role -> column name) from the dataset's `..variable_map`, or `NULL`.
    .cbs_deaths_vars = function() private$..mortality_map("cbs", "deaths", "variable"),
    #' @field .cbs_migration_vars Named list (variable role -> column name) from the dataset's `..variable_map`, or `NULL`.
    .cbs_migration_vars = function() private$..mortality_map("cbs", "migration", "variable"),
    #' @field .rhs_household_vals Named list (variable role -> list(value key -> dataset value(s))) from the dataset's `..value_map`, or `NULL`.
    .rhs_household_vals = function() private$..mortality_map("rhs", "household", "value"),
    #' @field .rhs_roster_vals Named list (variable role -> list(value key -> dataset value(s))) from the dataset's `..value_map`, or `NULL`.
    .rhs_roster_vals = function() private$..mortality_map("rhs", "roster", "value"),
    #' @field .rhs_births_vals Named list (variable role -> list(value key -> dataset value(s))) from the dataset's `..value_map`, or `NULL`.
    .rhs_births_vals = function() private$..mortality_map("rhs", "women", "value"),
    #' @field .rhs_deaths_vals Named list (variable role -> list(value key -> dataset value(s))) from the dataset's `..value_map`, or `NULL`.
    .rhs_deaths_vals = function() private$..mortality_map("rhs", "deaths", "value"),
    #' @field .rhs_migration_vals Named list (variable role -> list(value key -> dataset value(s))) from the dataset's `..value_map`, or `NULL`.
    .rhs_migration_vals = function() private$..mortality_map("rhs", "migration", "value"),
    #' @field .cbs_household_vals Named list (variable role -> list(value key -> dataset value(s))) from the dataset's `..value_map`, or `NULL`.
    .cbs_household_vals = function() private$..mortality_map("cbs", "household", "value"),
    #' @field .cbs_births_vals Named list (variable role -> list(value key -> dataset value(s))) from the dataset's `..value_map`, or `NULL`.
    .cbs_births_vals = function() private$..mortality_map("cbs", "women", "value"),
    #' @field .cbs_deaths_vals Named list (variable role -> list(value key -> dataset value(s))) from the dataset's `..value_map`, or `NULL`.
    .cbs_deaths_vals = function() private$..mortality_map("cbs", "deaths", "value"),
    #' @field .cbs_migration_vals Named list (variable role -> list(value key -> dataset value(s))) from the dataset's `..value_map`, or `NULL`.
    .cbs_migration_vals = function() private$..mortality_map("cbs", "migration", "value"),
    #' @field .group Name of the household-level column used to group results
    #'   (set with `set_group()`), or `NULL` when none is selected.
    .group = function() {
      grp <- private$..group
      if (is.null(grp) || !grp$column %in% private$..household_columns(grp$type)) {
        return(NULL)
      }
      grp$column
    },
    #' @field .group_type Survey type (`"rhs"`/`"cbs"`) of the group column.
    .group_type = function() private$..group$type,
    #' @field .rate_unit `"per_10000_day"` or `"per_1000_year"`.
    .rate_unit = function() private$..protocol_meta("rate_unit"),
    #' @field .age_max Plausible maximum age for outlier checks.
    .age_max = function() private$..protocol_meta("age_max", "numeric"),

    # ---- RHS ----
    #' @field .recall_start Start of the recall period (YYYY-MM-DD).
    .recall_start = function() private$..protocol_meta("recall_start", "date"),
    #' @field .recall_end End of data collection (YYYY-MM-DD): the protocol's
    #'   `date_data_collection_end`.
    .recall_end = function() private$..protocol_meta("date_data_collection_end"),
    #' @field .design `"cluster"` when the protocol's sampling design uses
    #'   cluster site selection, otherwise `NULL`.
    .design = function() private$..protocol_design(),
    #' @field .hh_target Planned households per cluster.
    .hh_target = function() private$..protocol_meta("hh_target", "numeric"),
    #' @field .hh_size_max Plausible maximum household size.
    .hh_size_max = function() private$..protocol_meta("hh_size_max", "numeric"),
    #' @field .keep_missing_persons Keep missing persons in the denominator.
    .keep_missing_persons = function() private$..protocol_meta("keep_missing_persons", "logical"),
    #' @field .use_mid_interval_alt Also show the mid-interval rate.
    .use_mid_interval_alt = function() private$..protocol_meta("use_mid_interval_alt", "logical"),

    # ---- CBS ----
    #' @field .surv_start Start of the surveillance period: the protocol's
    #'   `date_data_collection_start`.
    .surv_start = function() private$..protocol_meta("date_data_collection_start"),
    #' @field .surv_end End of the surveillance period: the protocol's
    #'   `date_data_collection_end`.
    .surv_end = function() private$..protocol_meta("date_data_collection_end"),
    #' @field .surv_type `"Exhaustive"` or `"Sentinel"`.
    .surv_type = function() private$..protocol_meta("surv_type"),
    #' @field .pop_table Population denominators `data.frame` with columns
    #'   `zone`, `period_start`, `period_end`, `pop` (set with
    #'   `set_pop_table()`), or `NULL` when none is stored.
    .pop_table = function() private$..pop_table,
    #' @field .prop_u5 Proportion of the population under 5 years (0-1).
    .prop_u5 = function() private$..protocol_meta("prop_u5", "numeric"),
    #' @field .prop_male Proportion male (0-1).
    .prop_male = function() private$..protocol_meta("prop_male", "numeric")
  ),

  private = list(
    # Selected grouping column: list(type, column) or NULL (see set_group()).
    ..group = NULL,

    # Population denominators (see set_pop_table()) or NULL.
    ..pop_table = NULL,
    # Column names of the raw household data of the `type` MortalityData.
    ..household_columns = function(type) {
      names(private$..mortality_data(type, "household"))
    },

    # Document types this report can generate: the inherited ones plus the
    # RHS and CBS parameterized mortality templates shipped in meiApp.
    ..document_registry = function() {
      list(
          rhs = list(
            template = "RHS_Mortality_Template_v1.0_params.qmd",
            package = "meiApp",
            format = "html"
          ),
          cbs = list(
            template = "CBS_Mortality_Template_v1.0_params.qmd",
            package = "meiApp",
            format = "html"
          )
        )
    },

    # Allowable ..datasets: the entry name is the survey type and the value
    # the required class, so one RHS and one CBS MortalityData at most.
    ..datasets_registry = function() {
      list(rhs = "MortalityData", cbs = "MortalityData")
    },

    # The `type` ("rhs"/"cbs") MortalityData in `..datasets` (`kind` =
    # "household") or one of its linked datasets ("roster", "women",
    # "deaths", "migration"); NULL when not available.
    ..mortality_object = function(type, kind) {
      parent <- private$..datasets[[type]]
      if (!inherits(parent, "MortalityData")) return(NULL)
      obj <- if (identical(kind, "household")) {
        parent
      } else {
        links <- tryCatch(parent$get(field = "..linked_objects"), error = function(e) NULL)
        links[[kind]]$object
      }
      if (inherits(obj, "Data")) obj else NULL
    },

    # Raw data frame of that dataset; NULL when not available.
    ..mortality_data = function(type, kind) {
      obj <- private$..mortality_object(type, kind)
      if (is.null(obj)) return(NULL)
      df <- tryCatch(obj$get_data(stage = "raw"), error = function(e) NULL)
      if (is.data.frame(df)) df else NULL
    },

    # The dataset's `..variable_map` (`which` = "variable") or `..value_map`
    # (`which` = "value") as a list; NULL when empty or not available.
    ..mortality_map = function(type, kind, which = c("variable", "value")) {
      which <- match.arg(which)
      obj <- private$..mortality_object(type, kind)
      if (is.null(obj)) return(NULL)
      map <- tryCatch(
        obj$get(field = paste0("..", which, "_map")),
        error = function(e) NULL
      )
      if (is.list(map) && length(map)) map else NULL
    },

    # Non-empty scalar from the protocol's metadata, or NULL. `as` converts it:
    # "character" (default), "numeric", "logical" or "date" (YYYY-MM-DD string).
    ..protocol_meta = function(key, as = "character") {
      proto <- private$..protocol
      if (is.null(proto)) return(NULL)
      meta <- tryCatch(proto$get(field = "..metadata"), error = function(e) NULL)
      x <- meta[[key]]
      if (is.null(x) || length(x) != 1L || is.na(x) || !nzchar(trimws(as.character(x)))) {
        return(NULL)
      }
      switch(as,
        numeric = {
          n <- suppressWarnings(as.numeric(x))
          if (is.na(n)) NULL else n
        },
        logical = switch(toupper(as.character(x)), "TRUE" = TRUE, "FALSE" = FALSE, NULL),
        date = {
          d <- tryCatch(as.Date(x), error = function(e) NA)
          if (is.na(d)) NULL else format(d, "%Y-%m-%d")
        },
        as.character(x))
    },

    ..protocol_design = function() {
      proto <- private$..protocol
      if (!inherits(proto, "SurveyProtocol")) return(NULL)
      if (isTRUE(tryCatch(proto$.site_selection_cluster, error = function(e) FALSE))) "cluster" else NULL
    }
  )
)
