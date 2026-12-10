#' Read an XLSForm workbook
#'
#' Reads the `survey`, `choices` and `settings` sheets of an XLSForm file.
#'
#' @param path Path to an `.xlsx` XLSForm.
#' @return A list with data frames `survey`, `choices` and `settings`.
#' @noRd
read_xlsform <- function(path) {
  rd <- function(sheet) {
    as.data.frame(readxl::read_excel(path, sheet = sheet, col_types = "text"),
                  stringsAsFactors = FALSE)
  }
  list(survey = rd("survey"), choices = rd("choices"), settings = rd("settings"))
}

#' Path to a bundled XLSForm
#' @noRd
xlsform_path <- function(file) {
  system.file("resources", file, package = "meiApp", mustWork = TRUE)
}
