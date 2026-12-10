# One-off script: splits the combined mortality XLSForm into standalone RHS and CBS forms.
src <- "inst/resources/03A. Kobo_Mortality_XLSForm_v1.0_for_review.xlsx"
rd <- function(s) as.data.frame(readxl::read_excel(src, sheet = s, col_types = "text"))
drop_blank <- function(d) d[rowSums(!is.na(d)) > 0, , drop = FALSE]

choices <- drop_blank(rd("Choices"))
names(choices)[names(choices) == "list name"] <- "list_name"
settings <- rd("Settings")

used_lists <- function(survey) {
  t <- survey$type[grepl("^select_(one|multiple) ", survey$type)]
  unique(sub("^select_(one|multiple)\\s+", "", t))
}

write_form <- function(sheet, out, title, id) {
  survey <- drop_blank(rd(sheet))
  ch <- choices[choices$list_name %in% used_lists(survey), , drop = FALSE]
  st <- settings
  st$form_title <- title
  st$form_id <- id
  wb <- openxlsx::createWorkbook()
  for (n in c("survey", "choices", "settings")) openxlsx::addWorksheet(wb, n)
  openxlsx::writeData(wb, "survey", survey, na.string = "")
  openxlsx::writeData(wb, "choices", ch, na.string = "")
  openxlsx::writeData(wb, "settings", st, na.string = "")
  openxlsx::saveWorkbook(wb, out, overwrite = TRUE)
}

write_form("RHS", "inst/resources/RHS_Mortality_XLSForm_v1.0.xlsx",
           "Retrospective Household Mortality Survey", "mortality_rhs")
write_form("CBS", "inst/resources/CBS_Mortality_XLSForm_v1.0.xlsx",
           "Community-Based Mortality Survey", "mortality_cbs")
