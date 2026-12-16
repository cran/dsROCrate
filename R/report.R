#' Create an RO-Crate report
#'
#' Create an RO-Crate report that follows the Five Safes framework. This report
#' includes a graphical overview of an audit crate (run [audit()] first).
#'
#' @param x This can be an RO-Crate ([rocrate][rocrateR::rocrate()] class) or a
#'     string with the path to an RO-Crate.
#' @inheritParams shared_params
#' @returns This function generates/returns few components:
#'     \itemize{
#'      \item An RO-Crate report as a markdown (.md) file, stored in `filepath`.
#'      \item A rendered report, IF `render = TRUE`, also stored in `filepath`.
#'        Valid formats are:
#'        \itemize{
#'          \item **HTML:** this is a self-contained webpage with all the report
#'          details. Set `doc_format` to either `"html"` or `"html_document"`.
#'          \item **PDF:** this is a self-contained file with all the report
#'          details. Set `doc_format` to either `"pdf"` or `"pdf_document"`.
#'        }
#'      \item A list (return invisibly) containing the following elements:
#'       \itemize{
#'        \item `overview_diagram`: List with overview diagram, see
#'        [vtree::vtree] for further details.
#'        \item `overview_data`: Data frame with 'tidy' version of the data used
#'        to create the diagram.
#'        \item `safe_people`: Data frame with safe people details.
#'        \item `safe_project`: Data frame with safe project details.
#'        \item `safe_data`: Data frame with safe data details.
#'        \item `safe_data_permissions`: Data frame with safe data permissions.
#'        \item `safe_setting`: Data frame with safe setting details.
#'        \item `safe_output`: Data frame with safe output details.
#'       }
#'     }
#' @export
#'
#' @source
#' \itemize{
#'  \item Research Data Scotland, 2025. "What is the Five Safes framework?".
#'  <https://www.researchdata.scot/engage-and-learn/data-explainers/>
#' }
report <- function(x, ...) {
  UseMethod("report")
}

#' @rdname report
#' @export
report.ArmadilloCredentials <- function(x, ...) {
  s3_method_not_implemented("report", backend = "Armadillo")
}

#' @rdname report
#' @export
report.character <- function(
  x,
  ...,
  title = "DataSHIELD Report",
  filepath = tempfile(fileext = ".md"),
  render = TRUE,
  doc_format = "html",
  overwrite = FALSE,
  include_user_perm = TRUE,
  diag_title = "DataSHIELD server",
  max_line_length = 200
) {
  # attempt loading the RO-Crate and set the Crate context
  rocrate <- rocrateR::load_rocrate(x) |>
    set_crate_context(path = .crate_root(x))

  # call the next generic method
  rocrate |>
    report(
      title = title,
      filepath = filepath,
      render = render,
      doc_format = doc_format,
      overwrite = overwrite,
      include_user_perm = include_user_perm,
      diag_title = diag_title,
      max_line_length = max_line_length,
      ...
    )
}

# @rdname report
#' @export
report.default <- function(x, ...) {
  s3_method_not_available(
    "report",
    class = class(x),
    hint = "Please try either a file path or an object with `rocrate` class."
  )
}

#' @rdname report
#' @export
report.list <- function(
  x,
  ...,
  title = "DataSHIELD Report",
  filepath = tempfile(fileext = ".md"),
  render = TRUE,
  doc_format = "html",
  overwrite = FALSE,
  include_user_perm = TRUE,
  diag_title = "DataSHIELD server",
  max_line_length = 200
) {
  # validate that all the objects in the list, `x`, are valid RO-Crates
  valid <- vapply(x, rocrateR::is_rocrate, logical(1), error = FALSE)
  if (!all(valid)) {
    stop(
      "All elements of `x` must be valid RO-Crates.",
      "\nInvalid RO-Crate(s) found: ",
      sum(!valid),
      "\nPosition(s) of invalid RO-Crate(s): ",
      paste0(which(!valid), collapse = " | "),
      call. = FALSE
    )
  }

  # ensure the given file path is valid
  .validate_report_path(filepath, overwrite)

  # the names of the list are used as the names of the servers
  server_names <- names(x)
  if (is.null(server_names)) {
    server_names <- rep("", times = length(x))
  }
  server_names_missing <- !nchar(server_names)
  if (any(server_names_missing)) {
    names(x)[server_names_missing] <- paste0(
      "server_",
      which(server_names_missing)
    )
  }

  # extract the tables from each RO-Crate (and load their contents)
  crate_tables <- lapply(x, .report_tables)

  # combine the tables of the RO-Crates (one per server)
  combined_tables <- .combine_report_tables(crate_tables)

  res <- .generate_report(
    overview_tbl = combined_tables$overview_tbl,
    safe_people_tbl = combined_tables$safe_people,
    safe_project_tbl = combined_tables$safe_project,
    safe_data_tbl = combined_tables$safe_data,
    safe_user_perm_tbl = combined_tables$safe_data_permissions,
    safe_setting_tbl = combined_tables$safe_setting,
    safe_output_tbl = combined_tables$safe_output,
    rocrates = lapply(crate_tables, getElement, name = "rocrate"),
    title = title,
    filepath = filepath,
    render = render,
    doc_format = doc_format,
    include_user_perm = include_user_perm,
    diag_title = diag_title,
    max_line_length = max_line_length,
    break_by = "server"
  )

  # `safe_project_tbl` was the name used by previous versions
  res$safe_project_tbl <- res$safe_project
  invisible(res)
}

#' @param title String with title for the report (default: 'DataSHIELD Report').
#' @param filepath String with file path for Markdown report with the summary
#'     of the given object, `x`.
#' @param render Boolean flag to indicate whether to render the markdown report.
#' @param doc_format String with file format for the markdown report.
#' @param overwrite Boolean flag to indicate whether to overwrite a previous
#'     version of markdown report.
#' @param include_user_perm Boolean flag to indicate whether to include user
#'     permissions in the report overview's diagram.
#' @param diag_title String with title for the 'root' of the diagram (default:
#'     'DataSHIELD server').
#' @param max_line_length Integer with the maximum number of characters per line
#'     in the RO-Crate to be printed in the report.
#' @rdname report
#' @export
report.rocrate <- function(
  x,
  ...,
  title = "DataSHIELD Report",
  filepath = tempfile(fileext = ".md"),
  render = TRUE,
  doc_format = "html",
  overwrite = FALSE,
  include_user_perm = TRUE,
  diag_title = "DataSHIELD server",
  max_line_length = 200
) {
  # validate RO-Crate
  rocrateR::is_rocrate(x)

  # ensure the given file path is valid
  .validate_report_path(filepath, overwrite)

  # extract the tables from the RO-Crate (and load its contents)
  crate_tables <- .report_tables(x)

  .generate_report(
    overview_tbl = crate_tables$overview_tbl,
    safe_people_tbl = crate_tables$safe_people,
    safe_project_tbl = crate_tables$safe_project,
    safe_data_tbl = crate_tables$safe_data,
    safe_user_perm_tbl = crate_tables$safe_data_permissions,
    safe_setting_tbl = crate_tables$safe_setting,
    safe_output_tbl = crate_tables$safe_output,
    rocrates = list(crate_tables$rocrate),
    title = title,
    filepath = filepath,
    render = render,
    doc_format = doc_format,
    include_user_perm = include_user_perm,
    diag_title = diag_title,
    max_line_length = max_line_length,
    break_by = NULL
  )
}
