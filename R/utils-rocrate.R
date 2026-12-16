#' Load `content` from external files
#'
#' RO-Crates can come from third parties, so only files inside the root of the
#' RO-Crate are read (see `.resolve_crate_file()`).
#'
#' @param rocrate Object with the [rocrate][rocrateR::rocrate()] class.
#' @param roc_path String with path to the root of the RO-Crate.
#' @param max_file_size Maximum size (in bytes) of a file to be loaded. It can
#'     be changed with the `dsROCrate.max_file_size` option.
#'
#' @returns Updated `rocrate` object.
#' @keywords internal
#' @noRd
load_content <- function(
  rocrate,
  roc_path,
  max_file_size = getOption("dsROCrate.max_file_size", 10 * 1024^2)
) {
  # get 'File' entities with missing `content` (if any)
  file_ents <- rocrate |>
    .get_entity(type = "File") |>
    Filter(f = function(x) is.null(getElement(x, "content")))
  ## attempt loading contents, if any entities were found
  for (ent in file_ents) {
    # path to the file given by `@id`, `NULL` if it must not be read
    file <- .resolve_crate_file(roc_path, getElement(ent, "@id"), max_file_size)
    if (is.null(file)) {
      next
    }

    content <- tryCatch(
      {
        # `raw = TRUE` disables the transparent decompression, which would
        # otherwise bypass `max_file_size`
        con <- file(file, raw = TRUE)
        if (getElement(ent, "encodingFormat") == "text/csv") {
          # `read.csv()` closes the connection that it opens
          utils::read.csv(con)
        } else {
          tryCatch(readLines(con), finally = close(con))
        }
      },
      error = function(e) {
        NULL
      },
      warning = function(e) {
        NULL
      }
    )

    # update entity within the RO-Crate
    if (!is.null(content)) {
      rocrate <- rocrate |>
        rocrateR::add_entity_value(
          id = getElement(ent, "@id"),
          key = "content",
          value = list(content)
        )
    }
  }

  rocrate
}

#' Resolve the path of a file referenced by an RO-Crate
#'
#' @inheritParams load_content
#' @param id String with the `@id` of a `File` entity.
#'
#' @returns String with the normalised path to the file, or `NULL` if there is
#'     no file to read. A warning is shown if the file exists or is referenced
#'     but must not be read: absolute paths, paths with `..` components, paths
#'     (e.g., symbolic links) resolving outside `roc_path` and files larger
#'     than `max_file_size`.
#' @keywords internal
#' @noRd
.resolve_crate_file <- function(roc_path, id, max_file_size) {
  skip <- function(reason) {
    warning(
      "The file `",
      id,
      "` was not loaded: ",
      reason,
      ".",
      call. = FALSE
    )
    NULL
  }

  # web resources (e.g., `https://`) are not local files
  if (
    !is.character(id) ||
      length(id) != 1 ||
      is.na(id) ||
      !nzchar(id) ||
      grepl("^[A-Za-z][A-Za-z0-9+.-]+://", id)
  ) {
    return(NULL)
  }
  if (grepl("^([/\\\\~]|[A-Za-z]:)", id)) {
    return(skip("absolute paths are not allowed"))
  }
  if (".." %in% strsplit(id, "[/\\\\]")[[1]]) {
    return(skip("paths with `..` are not allowed"))
  }

  path <- file.path(roc_path, id)
  if (!file.exists(path) || dir.exists(path)) {
    return(NULL)
  }

  # resolve symbolic links before checking that the file is inside the root
  root <- normalizePath(roc_path, winslash = "/", mustWork = TRUE)
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  if (!startsWith(path, paste0(sub("/+$", "", root), "/"))) {
    return(skip("it resolves to a location outside the RO-Crate"))
  }
  if (isTRUE(file.size(path) > max_file_size)) {
    return(skip("it is larger than `getOption(\"dsROCrate.max_file_size\")`"))
  }

  path
}

#' Get RO-Crate context/attributes
#'
#' Reads the context stored in an RO-Crate by `set_crate_context()`, e.g., the
#' connection and the Five Safes details given to [init()].
#'
#' @param rocrate RO-Crate object.
#' @param which String with the name of a single context value to extract (one
#'     of `attrs`). If `NULL` (default), all the values are
#'     returned.
#'
#' @returns The requested value (`NULL` if it was not set) or, if `which` is
#'     `NULL`, a named list with all the context values.
#' @keywords internal
#' @noRd
get_crate_context <- function(rocrate, which = NULL) {
  attrs <- c(
    "connection",
    "path",
    "profile",
    "project",
    "resources",
    "tables",
    "user",
    "backend_validated"
  )
  if (is.null(which)) {
    ctx <- attrs |>
      lapply(\(field) attr(rocrate, field, exact = TRUE))
    return(stats::setNames(ctx, attrs))
  }

  if (!is.character(which) || length(which) != 1 || !which %in% attrs) {
    stop(
      sprintf(
        "`which` must be one of: %s.",
        paste0("`", attrs, "`", collapse = ", ")
      ),
      call. = FALSE
    )
  }

  # NOTE: no partial matching, e.g., `path` must not match `pathway`
  attr(rocrate, which, exact = TRUE)
}

#' Set RO-Crate context/attributes
#'
#' Stores the connection and the Five Safes details in the attributes of an
#' RO-Crate, so that the `safe_*()` functions need no further arguments.
#' Values that are `NULL` remove the corresponding attribute.
#'
#' @param rocrate RO-Crate object.
#' @param connection,path,profile,project,resources,tables,user Context values
#'     (see `attrs`).
#' @param validated Boolean flag to indicate that the backend `connection` has
#'     been validated (see `validate_backend()`). It must only be `TRUE` when
#'     the caller has validated the connection (default: `FALSE`, so the
#'     connection is validated again by the next function).
#'
#' @returns Updated `rocrate` object.
#' @keywords internal
#' @noRd
set_crate_context <- function(
  rocrate,
  connection = NULL,
  path = NULL,
  profile = NULL,
  project = NULL,
  resources = NULL,
  tables = NULL,
  user = NULL,
  validated = FALSE
) {
  # attach input arguments as attributes
  attr(rocrate, "connection") <- connection
  attr(rocrate, "path") <- path
  attr(rocrate, "profile") <- profile
  attr(rocrate, "project") <- project
  attr(rocrate, "resources") <- resources
  attr(rocrate, "tables") <- tables
  attr(rocrate, "user") <- user
  # only trusted when the caller validated the backend connection
  attr(rocrate, "backend_validated") <- isTRUE(validated)
  rocrate
}
