# One-off script: drafts the mortality variable schemas in inst/resources/ from the
# RHS and CBS XLSForms. The same schemas serve both survey types for now.
# Output follows the phr variable schema layout (one row per variable, plus one row per
# allowed value of select questions). Refine the generated files by hand afterwards.
res <- "inst/resources"
read_sheet <- function(file, sheet) {
  as.data.frame(readxl::read_excel(file.path(res, file), sheet = sheet, col_types = "text"),
                stringsAsFactors = FALSE)
}
forms <- c("RHS_Mortality_XLSForm_v1.0.xlsx", "CBS_Mortality_XLSForm_v1.0.xlsx")

lang <- c(en = "label::English (en)", fr = "label::French (fr)", ar = "label::Arabic (ar)")
# Repeat group -> dataset
repeat_map <- c(ppl_rpt = "roster", preg_rpt = "women", death_rpt = "deaths", mig_rpt = "migration")
# Form variable -> standard variable name, by dataset ("*" applies to all)
rename_map <- list(
  "*" = c(deviceid = "device_id", today = "date_survey", enum = "enum_id",
          sex = "sex", start = "start", end = "end"),
  general = c(zone = "admin1", village = "admin2", cluster = "cluster_id", hh_nb = "hh_id",
              age_y_rep = "respondent_age", sex_rep = "respondent_sex"),
  roster = c(age_y = "age_years", age_m = "age_months"),
  women = c(preg_age_y = "age_years"),
  deaths = c(death_age_y = "age_years", death_age_m = "age_months", death_sex = "sex",
             death_date = "date_death_final", death_cause = "cause_death",
             death_other = "cause_death_other", death_place = "location_death",
             death_care = "died_healthcare_yn"),
  migration = c(mig_age_y = "age_years", mig_age_m = "age_months", mig_sex = "sex")
)
# Choice lists that are free geography (not enumerated in the schema)
skip_lists <- c("zone", "village")
yes_no <- c(`1` = "yes", `0` = "no", `999` = "dont_know")

# Parse the survey sheets into one data frame of variables with their dataset
parse_form <- function(file) {
  s <- read_sheet(file, "survey")
  dataset <- "general"
  out <- list()
  for (i in seq_len(nrow(s))) {
    type <- s$type[i]
    nm <- s$name[i]
    if (is.na(type)) next
    if (type == "begin repeat") { dataset <- repeat_map[[nm]]; next }
    if (type == "end repeat") { dataset <- "general"; next }
    if (grepl("^(begin|end) group", type) || is.na(nm)) next
    out[[length(out) + 1]] <- data.frame(
      dataset = dataset, form_name = nm, type = type, stringsAsFactors = FALSE,
      label_en = s[[lang[["en"]]]][i], label_fr = s[[lang[["fr"]]]][i], label_ar = s[[lang[["ar"]]]][i])
  }
  do.call(rbind, out)
}
vars <- do.call(rbind, lapply(forms, parse_form))
vars <- vars[!duplicated(vars[c("dataset", "form_name")]), ]

choices <- do.call(rbind, lapply(forms, function(f) {
  ch <- read_sheet(f, "choices")
  data.frame(list_name = ch$list_name, name = ch$name, label_en = ch[[lang[["en"]]]],
             label_fr = ch[[lang[["fr"]]]], label_ar = ch[[lang[["ar"]]]], stringsAsFactors = FALSE)
}))
choices <- choices[!duplicated(choices[c("list_name", "name")]), ]

std_name <- function(dataset, form_name) {
  m <- c(rename_map[["*"]], rename_map[[dataset]])
  if (form_name %in% names(m)) m[[form_name]] else form_name
}

# Variable type -> (type, question_type)
type_info <- function(t) {
  base <- sub("\\s.*$", "", t)
  switch(base,
         integer = c("numeric", "integer"), decimal = c("numeric", "decimal"),
         date = c("date", "date"), today = c("date", "date"),
         start = c("datetime", NA), end = c("datetime", NA), deviceid = c("character", NA),
         select_one = c("character", "select_one"), c("character", "text"))
}

blank <- function(...) {
  cols <- c("rule_type", "variable", "value", "required", "type", "question_type", "is_other",
            "other_column_link", "allowed", "col_names", "unique", "variable_label_en",
            "variable_label_fr", "variable_label_ar", "value_label_en", "value_label_fr",
            "value_label_ar", "label", "comment")
  row <- as.list(stats::setNames(rep(NA_character_, length(cols)), cols))
  args <- list(...)
  row[names(args)] <- args
  as.data.frame(row, stringsAsFactors = FALSE)
}

# Identifier variables added to every dataset, following the phr templates
id_rows <- function(dataset) {
  if (dataset == "general") {
    list(blank(rule_type = "variable", variable = "uuid", required = "TRUE", type = "character",
               question_type = "uuid", col_names = "_uuid,uuid,_submission__uuid", unique = "1",
               variable_label_en = "Unique Identifier"))
  } else {
    id <- c(roster = "person_id", women = "person_id", deaths = "death_id", migration = "person_id")[[dataset]]
    list(
      blank(rule_type = "variable", variable = "hh_uuid", required = "TRUE", type = "character",
            question_type = "uuid", col_names = "_submission__uuid,hh_uuid,uuid,_parent_index",
            variable_label_en = "Household Unique ID"),
      blank(rule_type = "variable", variable = id, required = "TRUE", type = "character",
            question_type = "uuid", col_names = paste0(id, ",_index"), unique = "1",
            variable_label_en = "Record ID")
    )
  }
}

build_schema <- function(dataset) {
  v <- vars[vars$dataset == dataset, , drop = FALSE]
  rows <- id_rows(dataset)
  # Link variables to the (possibly renamed) select question they are the "other" of
  for (i in seq_len(nrow(v))) {
    nm <- v$form_name[i]
    if (nm %in% c("_uuid")) next
    var <- std_name(dataset, nm)
    ti <- type_info(v$type[i])
    is_other <- grepl("_other$", nm)
    parent <- if (is_other) std_name(dataset, sub("_other$", "", nm)) else NA
    if (is_other && dataset == "deaths") parent <- "cause_death"
    cn <- unique(c(nm, var))
    base <- blank(rule_type = "variable", variable = var, required = "0", type = ti[1], question_type = ti[2],
                  is_other = if (is_other) "TRUE" else "FALSE",
                  other_column_link = parent, col_names = paste(cn, collapse = ","),
                  variable_label_en = v$label_en[i], variable_label_fr = v$label_fr[i],
                  variable_label_ar = v$label_ar[i])
    list_name <- if (grepl("^select_one ", v$type[i])) sub("^select_one\\s+", "", v$type[i]) else NA
    if (is.na(list_name) || list_name %in% skip_lists) {
      rows[[length(rows) + 1]] <- base
      next
    }
    ch <- choices[choices$list_name == list_name, , drop = FALSE]
    ch <- ch[!ch$name %in% "ND", , drop = FALSE]
    for (j in seq_len(nrow(ch))) {
      val <- if (list_name %in% c("yes_no1", "yes_no_dk")) yes_no[[ch$name[j]]] else tolower(ch$name[j])
      if (list_name == "sex") val <- tolower(ch$name[j])
      allowed <- unique(c(ch$name[j], val, if (val %in% c("yes", "no", "dont_know")) names(yes_no)[yes_no == val]))
      r <- base
      r$value <- val; r$allowed <- paste(allowed, collapse = ",")
      r$value_label_en <- ch$label_en[j]; r$value_label_fr <- ch$label_fr[j]; r$value_label_ar <- ch$label_ar[j]
      rows[[length(rows) + 1]] <- r
    }
  }
  out <- do.call(rbind, rows)
  out$rule_type[is.na(out$rule_type)] <- "variable"
  out
}

files <- c(general = "variable_schema_data_mortality.xlsx",
           roster = "variable_schema_data_mortality_roster.xlsx",
           women = "variable_schema_data_mortality_women.xlsx",
           deaths = "variable_schema_data_mortality_deaths.xlsx",
           migration = "variable_schema_data_mortality_migration.xlsx")
for (ds in names(files)) {
  writexl::write_xlsx(build_schema(ds), file.path(res, files[[ds]]))
}
