# Create an RO-Crate with the Five Safes, using mocked requests to the backend.
#
# - `table_perm_subjects`: users with permissions on the tables of the project.
# - `with_outputs`: if `TRUE`, the logs of `dsuser` are included (Safe Output).
# - `path`: directory where the files of the RO-Crate (e.g., logs) are stored.
mock_report_crate <- function(
  project = "P1",
  table_perm_subjects = "dsuser",
  with_outputs = FALSE,
  path = NULL
) {
  timestamps <- list(
    created = "2026-10-13T04:26:14.076Z",
    lastUpdate = "2026-10-13T14:17:32.082Z"
  )
  no_perms <- data.frame(
    subject = character(),
    type = character(),
    permission = character(),
    stringsAsFactors = FALSE
  )
  table_perms <- no_perms
  if (length(table_perm_subjects)) {
    table_perms <- data.frame(
      subject = table_perm_subjects,
      type = "user",
      permission = "view",
      stringsAsFactors = FALSE
    )
  }
  logs <- tibble::tibble(
    `@timestamp` = as.POSIXct(
      c(
        "2026-09-24 10:00:00",
        "2026-09-24 10:00:01",
        "2026-09-24 10:00:02",
        "2026-09-24 10:00:03"
      ),
      tz = "UTC"
    ),
    logger_name = "datashield.user",
    level = "INFO",
    message = c("Session opened", "Resolved", "Assigned", "Aggregate"),
    ds_action = c("OPEN", "RESOLVE", "ASSIGN", "AGGREGATE"),
    ds_id = "session-1",
    ds_profile = "default",
    username = "dsuser",
    ds_symbol = c(NA, "D", "D", NA),
    ds_table = c(NA, paste0(project, ".T1"), paste0(project, ".T1"), NA),
    ds_resource = NA_character_,
    ds_eval = c(NA, NA, NA, "meanDS(D$AGE)")
  )

  # nolint start
  testthat::with_mocked_bindings(
    suppressWarnings(suppressMessages({
      crate <- init(
        fake_opal_con("auditor"),
        project = project,
        user = "dsuser",
        path = path
      ) |>
        safe_people() |>
        safe_project() |>
        safe_data()

      if (with_outputs) {
        crate <- safe_output(
          crate,
          logs_from = as.POSIXct("2026-09-24 09:59:00", tz = "UTC"),
          logs_to = as.POSIXct("2026-09-24 10:01:00", tz = "UTC")
        )
      }
      crate
    })),
    validate_backend = function(x, ...) invisible(TRUE),
    validate_backend_version = function(x, ..., minimum = "5.7.2") {
      invisible(TRUE)
    },
    project_exists = function(x, ...) invisible(TRUE),
    backend_users = function(x, ...) {
      list(list(principal = "dsuser", groups = list("g1")))
    },
    backend_project = function(x, project, ...) {
      list(name = project, timestamps = timestamps)
    },
    backend_project_perms = function(x, project, ...) {
      data.frame(subject = "dsuser", type = "user", permission = "view")
    },
    backend_tables = function(x, project, ...) {
      list(
        list(name = "T1", timestamps = timestamps),
        list(name = "T2", timestamps = timestamps)
      )
    },
    backend_resources = function(x, project, ...) list(),
    backend_table_perms = function(x, project, ...) table_perms,
    backend_resource_perms = function(x, project, ...) no_perms,
    backend_logs = function(x, ...) logs
  )
  # nolint end
}

# Skip the (slow) overview diagram, which also needs `{vtree}`
local_mock_overview_diagram <- function(.env = parent.frame()) {
  testthat::local_mocked_bindings(
    .overview_diagram = function(...) {
      list(diag_lst = "diagram", diag_path = "diagram.png")
    },
    .env = .env
  )
}
