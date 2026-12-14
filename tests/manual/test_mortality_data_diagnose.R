# Manual test: MortalityData schema loading and data_diagnose()
#
# Run interactively, section by section, from the meiApp project root:
#   source("tests/manual/test_mortality_data_diagnose.R")
#
# Reinstall phr first (and phrshiny if the UI is involved) so the latest code is used.

devtools::load_all(".")

check <- function(label, ok) {
  cat(sprintf("[%s] %s\n", if (isTRUE(ok)) "PASS" else "FAIL", label))
  invisible(isTRUE(ok))
}

# ---- 1. Schema files are resolvable -----------------------------------------
schema_files <- c(
  "variable_schema_data_mortality.xlsx",
  "variable_schema_data_mortality_roster.xlsx",
  "variable_schema_data_mortality_women.xlsx",
  "variable_schema_data_mortality_deaths.xlsx",
  "variable_schema_data_mortality_migration.xlsx"
)
for (f in schema_files) {
  p <- system.file("resources", f, package = "meiApp")
  check(paste("system.file finds", f), nzchar(p))
}

# ---- 2. Minimal household data ----------------------------------------------
# Edit the columns to match your variable schema col_names if you want
# mapped variables; unmapped ones will show up as issues in the diagnostics.
hh_df <- data.frame(
  uuid = as.character(1:5),
  date_survey = as.character(Sys.Date() - 0:4),
  admin1 = c("A", "A", "B", "B", "C"),
  stringsAsFactors = FALSE
)

obj <- MortalityData$new(
  data = hh_df,
  dataset_name = "rhs_test",
  uuid = "uuid",
  mortality_type = "rhs"
)

# ---- 3. Schema loaded on the object -----------------------------------------
sch <- obj$get(field = "..variable_schema")
check("variable schema is a data frame", is.data.frame(sch))
check("variable schema has rows", is.data.frame(sch) && nrow(sch) > 0)
check("variable schema has rule_type == 'variable' rows",
      is.data.frame(sch) && any(sch$rule_type == "variable", na.rm = TRUE))
cat("Schema dim:", paste(dim(sch), collapse = " x "), "\n")

# ---- 4. Diagnose each stage that has data -----------------------------------
priv <- obj$.__enclos_env__$private
priv$..map_schema_vars(stage = "raw")

res <- obj$data_diagnose(stage = "raw")
check("data_diagnose(raw) returns a data frame", is.data.frame(res))
check("data_diagnose(raw) has rows", is.data.frame(res) && nrow(res) > 0)

stored <- obj$get(field = "..data_diagnostics_raw")
check("diagnostics stored in ..data_diagnostics_raw",
      is.data.frame(stored) && nrow(stored) > 0)

if (is.data.frame(stored)) {
  print(utils::head(stored, 10))
  cat("Issues found:", sum(nzchar(stored$issues)), "of", nrow(stored), "rows\n")
}

# ---- 5. Sub-dataset classes also load their schemas -------------------------
roster_df <- data.frame(
  person_id = as.character(1:5),
  hh_uuid = as.character(c(1, 1, 2, 3, 4)),
  stringsAsFactors = FALSE
)
roster <- MortalityRosterData$new(
  data = roster_df,
  dataset_name = "rhs_roster_test",
  uuid = "person_id"
)
rsch <- roster$get(field = "..variable_schema")
check("roster schema has rows", is.data.frame(rsch) && nrow(rsch) > 0)
rres <- roster$data_diagnose(stage = "raw")
check("roster data_diagnose(raw) has rows", is.data.frame(rres) && nrow(rres) > 0)

# ---- 6. Missing-schema behaviour (should warn, not store) -------------------
empty <- MortalityData$new(
  data = hh_df, dataset_name = "rhs_empty", uuid = "uuid", mortality_type = "rhs"
)
empty$set(field = "..variable_schema", value = NULL)
r_empty <- empty$data_diagnose(stage = "raw")
check("empty schema warns and returns NULL (no diagnostics)", is.null(r_empty))
