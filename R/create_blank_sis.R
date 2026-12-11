#' Create blank templates for SIS data transfer
#'
#' @param dir Path. Directory in which to save the SIS templates. Defaults to
#'   the working directory (`getwd()`).
#'
#' @returns Download status values for any templates created, or `NULL` if both
#'   files already exist. Creates the templates in `dir` when needed.
#'
#' @seealso [export_to_sis()]
#' @export
#'
#' @examples
#' \dontrun{
#' create_blank_sis(getwd())
#' }
#'
create_blank_sis <- function(dir = getwd()) {
  if (!file.exists(fs::path(dir, "sis_assmt_template.csv"))) {
    download.file(
      "https://raw.githubusercontent.com/nmfs-ost/stockplotr/refs/heads/main/inst/resources/sis_assmt_template.csv",
      fs::path(dir, "sis_assmt_template.csv")
    )
  }
  if (!file.exists(fs::path(dir, "sis_ts_template.csv"))) {
    download.file(
      "https://raw.githubusercontent.com/nmfs-ost/stockplotr/refs/heads/main/inst/resources/sis_ts_template.csv",
      fs::path(dir, "sis_ts_template.csv")
    )
  }
}
