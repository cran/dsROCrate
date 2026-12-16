#' Safe Project details
#'
#' Safe Project details for the RO-Crate.
#'
#' Data must be used ethically, for research that delivers clear public benefit.
#'
#' As part of their application, researchers are asked to provide an overview
#' of their project, including how the data will be used and what outputs will
#' be achieved. This allows data providers to make an informed decision about
#' whether they are comfortable preparing data for the researcher to use for
#' ethical purposes serving a public good.
#'
#' A user is a member of the project when they hold a direct user permission on
#' the project, or on any of the audited tables or resources (all of them, if
#' `tables` and `resources` are not given). Permissions granted through groups
#' are not expanded. This definition is also used by [safe_people()], so the
#' order in which both functions are called does not change who is linked to
#' the project.
#'
#' @inheritParams safe_data
#'
#' @returns Updated RO-Crate object with Safe Project information.
#' @export
#'
#' @source
#' \itemize{
#'  \item Research Data Scotland, 2025. "What is the Five Safes framework?".
#'  <https://www.researchdata.scot/engage-and-learn/data-explainers/>
#' }
safe_project <- function(x, ...) {
  UseMethod("safe_project")
}

# @rdname safe_project
#' @export
safe_project.default <- function(x, ...) {
  s3_method_not_available("safe_project", class = class(x))
}

#' @rdname safe_project
#' @export
safe_project.ArmadilloCredentials <- function(
  x,
  ...,
  profile = "default",
  project = NULL,
  rocrate = rocrateR::rocrate_5s(),
  asset_id_suffix = "#asset:",
  project_id_suffix = "#project:",
  path = NULL,
  resources = NULL,
  tables = NULL,
  user = NULL
) {
  .require_armadillo("MolgenisArmadillo")

  # check if the given `project` exists
  project_exists(x, project = project)

  # retrieve details associated to `project`
  project_details_tbl <- MolgenisArmadillo::armadillo.get_projects_info() |>
    purrr::map(\(x) tibble::tibble(name = x$name, users = unlist(x$users))) |>
    purrr::list_c()
  project_details_tbl
}

#' @rdname safe_project
#' @export
safe_project.character <- function(
  x,
  ...,
  asset_id_suffix = "#asset:",
  project_id_suffix = "#project:",
  connection = NULL,
  path = NULL,
  profile = "default",
  project = NULL,
  resources = NULL,
  tables = NULL,
  user = NULL
) {
  # attempt loading the RO-Crate
  rocrate <- rocrateR::load_rocrate(x)

  # call method with given `rocrate` object:
  safe_project(
    rocrate,
    connection = connection,
    profile = profile,
    project = project,
    asset_id_suffix = asset_id_suffix,
    project_id_suffix = project_id_suffix,
    path = path,
    resources = resources,
    tables = tables,
    user = user
  )
}

#' @rdname safe_project
#' @export
safe_project.opal <- function(
  x,
  ...,
  profile = "default",
  project = NULL,
  rocrate = rocrateR::rocrate_5s(),
  asset_id_suffix = "#asset:",
  project_id_suffix = "#project:",
  path = NULL,
  resources = NULL,
  tables = NULL,
  user = NULL
) {
  # declare local bindings
  subject <- type <- NULL

  # validate backend
  validate_backend(x, ..., rocrate = rocrate)

  # enforce that `project` is a single value
  if (is.null(project)) {
    stop("A value for `project` is required!", call. = FALSE)
  } else if (length(project) != 1) {
    stop("`project` must be a single value!", call. = FALSE)
  }

  # get the context for `project`, to share requests with the other safe_*()
  context <- get_project_context(x, project, rocrate)

  # check if the given `project` exists
  project_context_exists(context)

  # create project @id
  project_id <- id_hash(project_id_suffix, project)

  # retrieve details associated to `project`
  project_details_tbl <- backend_project(x, project)

  # filter out asset entities associated with the project based on the
  # value for `asset_id_suffix`.
  crate_asset_entities <- rocrate$`@graph` |>
    purrr::keep(\(x) grepl(paste0("^", asset_id_suffix), x$`@id`))

  # create project entity
  timestamps <- getElement(project_details_tbl, "timestamps")
  project_entity <- rocrateR::entity(
    id = project_id,
    type = "Project",
    name = getElement(project_details_tbl, "name"),
    dateCreated = getElement(timestamps, "created"),
    dateModified = getElement(timestamps, "lastUpdate"),
    hasPart = if (length(crate_asset_entities) > 0) {
      purrr::map(crate_asset_entities, ~ list("@id" = .x$`@id`))
    } else {
      NULL
    }
  )

  # add new project entity to the RO-Crate
  rocrate <- rocrate |>
    rocrateR::add_entity(project_entity, overwrite = TRUE)

  # Opal permissions ----
  # project members: users with permissions on the project or on any of the
  # (audited) tables and resources, requested once and shared with safe_data()
  members <- project_context_members(context, tables, resources)

  project_users <- members |>
    dplyr::filter(type == "user") |>
    dplyr::pull(subject) |>
    unique()

  # link existing Person entities ----
  people <- .get_entity(rocrate, type = "Person")

  if (!is.null(people)) {
    for (p in people) {
      if (!is.null(p$name) && (p$name %in% project_users)) {
        rocrate <- append_entity_ref(
          rocrate,
          id = p[["@id"]],
          key = "memberOf",
          ref_id = project_id
        )
      }
    }
  }

  # link existing asset entities ----
  # extract assets for the given project
  project_tbl_assets <- project_context_assets(context, "tables")
  project_res_assets <- project_context_assets(context, "resources")
  # combine assets
  proj_assets_tbl <- dplyr::bind_rows(project_tbl_assets, project_res_assets)

  # filter crate's assets based on the assets associated to the project
  crate_asset_entities <- crate_asset_entities |>
    purrr::keep(\(x) getElement(x, "name") %in% proj_assets_tbl$name)

  if (!is.null(crate_asset_entities) && length(crate_asset_entities) > 0) {
    for (ass in crate_asset_entities) {
      rocrate <- append_entity_ref(
        rocrate,
        id = ass[["@id"]],
        key = "isPartOf",
        ref_id = project_id
      )
    }
  }

  # attach input arguments as attributes and return RO-Crate
  rocrate |>
    set_project_context(context) |>
    set_crate_context(
      connection = x,
      path = path,
      profile = profile,
      project = project,
      resources = resources,
      tables = tables,
      user = user,
      validated = TRUE
    )
}

#' @rdname safe_project
#' @export
safe_project.rocrate <- function(
  x,
  ...,
  asset_id_suffix = "#asset:",
  project_id_suffix = "#project:",
  connection = get_crate_context(x, "connection"),
  path = get_crate_context(x, "path"),
  profile = get_crate_context(x, "profile"),
  project = get_crate_context(x, "project"),
  resources = get_crate_context(x, "resources"),
  tables = get_crate_context(x, "tables"),
  user = get_crate_context(x, "user")
) {
  # check if the connection was given
  if (is.null(connection)) {
    stop("A `connection` object is required!", call. = FALSE)
  }

  # call method with given `connection` object:
  safe_project(
    connection,
    rocrate = x,
    path = path,
    profile = profile,
    project = project,
    asset_id_suffix = asset_id_suffix,
    project_id_suffix = project_id_suffix,
    resources = resources,
    tables = tables,
    user = user
  )
}
