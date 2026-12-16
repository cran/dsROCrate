#' @export
backend_can_audit.opal <- function(x, ..., role = FALSE) {
  res <- .try_load(backend_profile_exists(x, "default"))
  out <- list(ok = !is.null(res$value), role = NA_character_, error = res$error)
  # the extra probe is only needed to report the role
  if (role && out$ok) {
    out$role <- if (
      is.null(.try_load(backend_user_exists(x, x$username))$error)
    ) {
      "administrator"
    } else {
      "auditor"
    }
  }
  out
}

#' @export
backend_logs.opal <- function(x, ...) {
  logs <- suppressMessages(opalr::dsadmin.log(x, ...))
  logs[["@timestamp"]] <- parse_utc(logs[["@timestamp"]])
  logs
}

#' @export
backend_name.opal <- function(x, ...) {
  "OBiBa's Opal"
}

#' @export
backend_options.opal <- function(x, ...) {
  opalr::dsadmin.get_options(x, ...)
}

#' @export
backend_packages.opal <- function(x, ..., profile = "default") {
  opalr::dsadmin.package_descriptions(x, profile = profile, ...)
}

#' @export
backend_profile_exists.opal <- function(x, ...) {
  opalr::dsadmin.profile_exists(x, ...)
}

#' @export
backend_project.opal <- function(x, ...) {
  opalr::opal.project(x, ...)
}

#' @export
backend_project_exists.opal <- function(x, ...) {
  opalr::opal.project_exists(x, ...)
}

#' @export
backend_project_members.opal <- function(
  x,
  ...,
  project,
  tables = NULL,
  resources = NULL,
  permissions = NULL
) {
  # local bindings
  permission <- subject <- type <- NULL

  # `NULL` means all the assets of the project, an empty vector means none
  if (is.null(tables)) {
    tables <- get_project_assets(x, project, "tables")$name
  }
  if (is.null(resources)) {
    resources <- get_project_assets(x, project, "resources")$name
  }

  # by default, the permissions are requested to the backend, a function can be
  # given to retrieve them in another way (e.g., from a cache)
  if (is.null(permissions)) {
    permissions <- function(type, asset = NULL) {
      switch(
        type,
        project = backend_project_perms(x, project),
        table = backend_table_perms(x, project, asset),
        resource = backend_resource_perms(x, project, asset)
      )
    }
  }

  project_level <- permissions("project") |>
    dplyr::transmute(
      subject,
      type,
      permission,
      via = "project",
      asset = NA_character_
    )

  asset_level <- function(assets, via) {
    purrr::map(assets, \(a) {
      p <- permissions(via, a)
      if (length(p$subject)) {
        tibble::tibble(
          subject = p$subject,
          type = p$type,
          permission = p$permission,
          via = via,
          asset = a
        )
      }
    }) |>
      dplyr::bind_rows()
  }

  project_level |>
    dplyr::bind_rows(
      asset_level(tables, "table"),
      asset_level(resources, "resource")
    )
}

#' @export
backend_project_perms.opal <- function(x, ...) {
  opalr::opal.project_perm(x, ...)
}

#' @export
backend_projects.opal <- function(x, ...) {
  opalr::opal.projects(x, ...)
}

#' @export
backend_resource_perms.opal <- function(x, ...) {
  opalr::opal.resource_perm(x, ...)
}

#' @export
backend_resources.opal <- function(x, ...) {
  opalr::opal.resources(x, ...)
}

#' @export
backend_sys_perms.opal <- function(x, ...) {
  opalr::oadmin.system_perm(x, ...)
}

#' @export
backend_table_perms.opal <- function(x, ...) {
  opalr::opal.table_perm(x, ...)
}

#' @export
backend_tables.opal <- function(x, ...) {
  opalr::opal.tables(x, ...)
}

#' @export
backend_user_exists.opal <- function(x, ...) {
  opalr::oadmin.user_exists(x, ...)
}

#' @export
backend_users.opal <- function(x, ...) {
  opalr::oadmin.user_profiles(x, ...)
}

#' @export
backend_validated.opal <- function(x, ..., rocrate = NULL) {
  # validate both the `backend_validated` flag and the connection object
  isTRUE(attr(rocrate, "backend_validated")) &&
    identical(x, attr(rocrate, "connection"))
}

#' @export
validate_backend_version.opal <- function(x, ..., minimum = "5.7.2") {
  if (suppressWarnings(utils::compareVersion(x$version, minimum)) < 0) {
    stop(
      sprintf(
        "Opal >= %s is required, but server version is %s.",
        minimum,
        x$version
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' @export
validate_con.opal <- function(x, ...) {
  tryCatch(
    {
      status <- xptr::is_null_xptr(x$handle$handle)
      if (status) {
        stop("The given connection is not valid!", call. = FALSE)
      }
    },
    error = function(e) {
      stop("The given connection is not valid!", call. = FALSE)
    }
  )
}
