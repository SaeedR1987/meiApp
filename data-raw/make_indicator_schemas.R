# One-off script: writes the placeholder mortality indicator schemas to
# inst/resources/. Each indicator calls the no-op `mei_placeholder_indicator`
# so that indicators and their required variables are listed during data
# standardization without computing anything yet.
res <- "inst/resources"

ind <- function(name, variables) {
  data.frame(
    indicator_name = name,
    function_name = "mei_placeholder_indicator",
    variables = variables,
    arguments = NA_character_,
    label = name,
    comment = "Placeholder: lists required variables only; no indicator is computed yet.",
    stringsAsFactors = FALSE
  )
}

schemas <- list(
  indicator_schema_data_mortality.xlsx = rbind(
    ind("Crude Mortality Rate", "death_nb"),
    ind("Birth Rate", "preg_nb"),
    ind("In-Migration Rate", "mig_nb"),
    ind("Out-Migration Rate", "mig_nb")
  ),
  indicator_schema_data_mortality_roster.xlsx = ind("Under-5 Child", "age_months"),
  indicator_schema_data_mortality_women.xlsx = rbind(
    ind("Woman of Reproductive Health", "age_years"),
    ind("Still Birth Rate", "preg_stat")
  ),
  indicator_schema_data_mortality_deaths.xlsx = rbind(
    ind("Cause of Death", "cause_death"),
    ind("Sex-Specific Mortality Rate", "sex")
  ),
  indicator_schema_data_mortality_migration.xlsx = ind("Depart Reason", "depart_reas")
)

for (f in names(schemas)) writexl::write_xlsx(schemas[[f]], file.path(res, f))
