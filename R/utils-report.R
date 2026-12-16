#' Break tibble by group, `varname`
#'
#' @param df Data frame to be broken down into groups.
#' @param varname String with variable name
#'
#' @returns String with data frame rendered with `kable`.
#' @keywords internal
#' @noRd
.break_tibble <- function(df, varname) {
  # local bindings
  temp <- NULL

  # if `varname` is NULL or not a column in `df`, render all the data
  if (is.null(varname) || !(varname %in% colnames(df))) {
    return(.kable_escaped(df))
  }

  # extract unique values for `varname` in `df`
  unique_vals <- unique(getElement(df, varname))

  # render data frame based on groups
  sapply(unique_vals, function(v) {
    c(
      paste0("\n#### '", .escape_md(v), "' ", varname, "\n"),
      df |>
        dplyr::rename(temp = !!varname) |>
        dplyr::filter(temp == v) |>
        dplyr::select(-temp) |>
        # drop out empty columns, equivalent to `janitor::remove_empty`
        Filter(f = function(x) any(!is.na(x))) |>
        .kable_escaped()
    ) |>
      paste0(collapse = "\n")
  })
}

#' Get the root directory of an RO-Crate stored on disk
#'
#' The files referenced by the RO-Crate (e.g., logs) are stored in the root
#' directory, next to the metadata file.
#'
#' @param x String with the path to an RO-Crate: either its metadata file
#'     (`.json`) or its directory.
#'
#' @returns String with the path to the root directory of the RO-Crate, or
#'     `NULL` if it cannot be determined (e.g., for archives).
#' @keywords internal
#' @noRd
.crate_root <- function(x) {
  if (!is.character(x) || length(x) != 1) {
    return(NULL)
  }

  if (dir.exists(x)) {
    # the files of BagIt directories are not stored in the root directory
    if (file.exists(file.path(x, "bagit.txt"))) {
      return(NULL)
    }
    return(x)
  }

  if (grepl("\\.json$", x)) {
    return(dirname(x))
  }

  NULL
}


#' Combine the report tables of several RO-Crates (one per server)
#'
#' @param crate_tables Named list with the output of `.report_tables()` for
#'     each RO-Crate. The names are used as the server names.
#'
#' @returns List with the combined tables (each with a `server` column):
#'     `overview_tbl`, `safe_people`, `safe_project`, `safe_data`,
#'     `safe_data_permissions`, `safe_setting` and `safe_output`.
#' @keywords internal
#' @noRd
.combine_report_tables <- function(crate_tables) {
  # local bindings
  permission <- NULL

  # the overview table of each server already combines its permissions, people
  # and projects, so the servers only need to be put together
  overview_tbl <- crate_tables |>
    lapply(getElement, name = "overview_tbl") |>
    # attach the server name as a new column
    purrr::imap(~ dplyr::mutate(.x, server = .y)) |>
    # combine rows
    dplyr::bind_rows()

  # servers without permissions have no access level
  if ("permission" %in% colnames(overview_tbl)) {
    overview_tbl <- overview_tbl |>
      dplyr::mutate(permission = dplyr::coalesce(permission, ""))
  }

  list(
    overview_tbl = overview_tbl,
    safe_people = .extract_srvr_comp(crate_tables, "safe_people"),
    safe_project = .extract_srvr_comp(crate_tables, "safe_project"),
    safe_data = .extract_srvr_comp(crate_tables, "safe_data"),
    safe_data_permissions = .extract_srvr_comp(
      crate_tables,
      "safe_data_permissions"
    ),
    safe_setting = .extract_srvr_comp(crate_tables, "safe_setting"),
    safe_output = .extract_srvr_comp(crate_tables, "safe_output")
  )
}

.extract_srvr_comp <- function(x, component) {
  tryCatch(
    {
      x |>
        # extract each component per server
        purrr::map(component) |>
        # filter out NULL elements
        purrr::keep(\(x) !is.null(x)) |>
        # attach the server name as a new column
        purrr::imap(~ dplyr::mutate(.x, server = .y)) |>
        # combine rows
        dplyr::bind_rows()
    },
    error = function(e) {
      NULL
    }
  )
}

#' Escape text to be written to the Markdown report
#'
#' Values taken from an RO-Crate are untrusted: raw HTML, LaTeX or Markdown
#' (e.g., images pointing to local files, which are embedded in self-contained
#' reports) must be shown as text. Characters that can start any of these are
#' replaced by numeric character references and line breaks by spaces.
#'
#' @param x Vector (or list) of values.
#'
#' @returns Character vector, if `x` is a character, factor or list; otherwise,
#'     `x` unchanged.
#' @keywords internal
#' @noRd
.escape_md <- function(x) {
  if (is.list(x)) {
    x <- vapply(x, paste, character(1), collapse = ", ")
  }
  if (!is.character(x) && !is.factor(x)) {
    return(x)
  }

  x <- gsub("[\r\n]+", " ", as.character(x))
  # `&` must be replaced first, as it is part of every reference
  chars <- c(
    "&",
    "<",
    ">",
    "\\",
    "`",
    "[",
    "]",
    "{",
    "}",
    "$",
    "*",
    "^",
    "~",
    "|"
  )
  for (char in chars) {
    x <- gsub(char, sprintf("&#%d;", utf8ToInt(char)), x, fixed = TRUE)
  }

  x
}

#' Helper to generate report
#' @noRd
.generate_report <- function(
  overview_tbl,
  safe_people_tbl,
  safe_project_tbl,
  safe_data_tbl,
  safe_user_perm_tbl,
  safe_setting_tbl,
  safe_output_tbl,
  rocrates,
  title = "DataSHIELD Report",
  filepath = tempfile(fileext = ".md"),
  render = TRUE,
  doc_format = "html",
  include_user_perm = TRUE,
  diag_title = "DataSHIELD server",
  max_line_length = 200,
  break_by = NULL
) {
  # generate overview diagram
  overview_lst <- .overview_diagram(
    overview_tbl,
    include_user_perm,
    filepath,
    render,
    diag_title
  )

  # generate tidy overview
  tidy_overview_tbl <- .tidy_overview(overview_tbl, include_user_perm)

  # generate Markdown header
  report_contents <- c(
    .markdown_report_header(title, overview_tbl, overview_lst$diag_path),
    tidy_overview_tbl |>
      dplyr::distinct() |>
      .kable_escaped() |>
      paste0(collapse = "\n")
  )

  # generate Markdown body
  ## attach entities for 5 safes
  report_contents <- .markdown_report_body(
    report_contents = report_contents,
    overview_tbl = overview_tbl,
    safe_people_tbl = safe_people_tbl,
    safe_project_tbl = safe_project_tbl,
    safe_data_tbl = safe_data_tbl,
    safe_user_perm_tbl = safe_user_perm_tbl,
    safe_setting_tbl = safe_setting_tbl,
    safe_output_tbl = safe_output_tbl,
    break_by = break_by
  )

  report_contents <- c(report_contents, "\n<hr />\n")

  # append RO-Crates (the contents were already loaded)
  for (i in seq_along(rocrates)) {
    # a single RO-Crate (without name) is not labelled as a server
    section_txt <- "## RO-Crate"
    if (!is.null(names(rocrates))) {
      server <- .escape_md(names(rocrates)[i])
      section_txt <- ifelse(
        i == 1,
        paste0("## RO-Crates\n### '", server, "' server"),
        paste0("### '", server, "' server")
      )
    }

    report_contents <- .markdown_report_rocrate(
      report_contents = report_contents,
      rocrate = rocrates[[i]],
      section_txt = section_txt,
      max_line_length = max_line_length
    )
  }

  # write Markdown
  .write_report(report_contents, filepath)

  # render document
  if (render) {
    if (tolower(doc_format) %in% c("html", "html_document")) {
      suppressWarnings({
        rmarkdown::render(
          filepath,
          "html_document",
          sub("\\.md$", ".html", filepath)
        )
        utils::browseURL(paste0("file://", sub("\\.md$", ".html", filepath)))
      })
    } else if (tolower(doc_format) %in% c("pdf", "pdf_document")) {
      suppressWarnings({
        rmarkdown::render(
          filepath,
          "pdf_document",
          sub("\\.md$", ".pdf", filepath)
        )
        utils::browseURL(paste0("file://", sub("\\.md$", ".pdf", filepath)))
      })
    } else {
      stop("The format `", doc_format, "` is not valid! Try 'html' or 'pdf'.")
    }

    message("A report has been written to:\n ", filepath)
  }

  # return list of data frames with Safe People, Projects, Data, etc.
  invisible(
    list(
      overview_diagram = overview_lst$diag_lst,
      overview_data = tidy_overview_tbl,
      safe_people = safe_people_tbl,
      safe_project = safe_project_tbl,
      safe_data = safe_data_tbl,
      safe_data_permissions = safe_user_perm_tbl,
      safe_setting = safe_setting_tbl,
      safe_output = safe_output_tbl
    )
  )
}

#' Render a data frame as a Markdown table, escaping its values and names
#'
#' @param df Data frame.
#'
#' @returns Table rendered with `kable`.
#' @keywords internal
#' @noRd
.kable_escaped <- function(df) {
  df[] <- lapply(df, .escape_md)
  colnames(df) <- .escape_md(colnames(df))
  knitr::kable(df)
}

#' Generate Markdown report's header
#'
#' @inheritParams .overview_diagram
#' @inheritParams report
#'
#' @returns String with report's header
#' @keywords internal
#' @noRd
.markdown_report_header <- function(title, overview_tbl, diagram_filepath) {
  # initialise variables for the report header
  unique_users_vct <- unique(c(
    getElement(overview_tbl, "name"),
    getElement(overview_tbl, "user")
  ))
  unique_project_vct <- unique(getElement(overview_tbl, "project"))
  unique_servers_vct <- unique(getElement(overview_tbl, "server"))
  ## init. markdown header (see https://rmarkdown.rstudio.com/lesson-9.html)
  paste0(
    "---\n",
    paste0("title: ", yaml::as.yaml(title)),
    "output:\n",
    "  pdf_document:\n",
    "    df_print: kable\n",
    "    highlight: tango\n",
    "  html_document: default\n",
    "fontsize: 11pt\n",
    "geometry:\n",
    "  - margin=.5in\n",
    "  - landscape\n",
    "header-includes: \n",
    "  - \\usepackage{array}\n",
    "  - \\usepackage{longtable}\n",
    "  - \\usepackage{xurl}\n",
    "  - \\usepackage{hyphenat}\n",
    "  - \\usepackage{microtype}\n",
    "  - \\sloppy\n",
    "  - \\setlength{\\emergencystretch}{3em}\n",
    "  - \\usepackage{float}\n",
    "  - \\usepackage{titling}\n",
    "  - \\setlength{\\droptitle}{-1.5cm}\n",
    "  - \\usepackage[breakable]{tcolorbox}\n",
    "  - \\usepackage{tcolorbox}\n",
    "  - \\tcbuselibrary{breakable}\n",
    "  - \\renewenvironment{Shaded}{\\begin{tcolorbox}[breakable, ",
    "boxrule = 0pt, colback = gray!10]}{\\end{tcolorbox}}\n",
    paste0("date: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC")),
    "\n---\n",
    paste0(
      "This report contains details for ",
      length(unique_users_vct),
      " user",
      ifelse(length(unique_users_vct) > 1, "s", ""),
      " and ",
      length(unique_project_vct),
      " project",
      ifelse(length(unique_project_vct) > 1, "s", ""),
      ". In addition, the tables they have access to within",
      ifelse(length(unique_project_vct) > 1, " a ", " the "),
      "project. \n",
      ifelse(
        "server" %in% colnames(overview_tbl),
        paste0(
          "\n**Note:** the data shown in this report was extracted from ",
          length(unique_servers_vct),
          " server",
          ifelse(length(unique_servers_vct) > 1, "s", ""),
          "."
        ),
        ""
      ),
      "\n\n"
    ),
    "## Overview\n\n",
    "<div style=\"margin:0;\">\n",
    "<!-- PDF-only -->\n",
    "```{=latex}\n",
    paste0(
      "\\begin{figure}[H]\n",
      "\\centering\n",
      "\\includegraphics[height = 0.75\\textheight, keepaspectratio, ",
      "width = 0.9\\textwidth]{",
      diagram_filepath,
      "}",
      "\\caption{RO-Crate Overview}\n",
      "\\end{figure}\n```\n"
    ),
    "<!-- HTML-only -->",
    "```{=html}\n",
    paste0(
      "<img src=\"",
      diagram_filepath,
      "\" alt=\"RO-Crate Overview\" ",
      "style=\"display:block; margin-left:auto; margin-right:auto;\" />\n"
    ),
    "```\n</div>\n\n\\newpage"
  )
}

#' Generate Markdown report's body
#'
#' @inheritParams .overview_diagram
#' @param report_contents String with Markdown report (e.g., header).
#' @param safe_people_tbl Data frame with Safe People details.
#' @param safe_project_tbl Data frame with Safe Project details.
#' @param safe_data_tbl Data frame with Safe Data details.
#' @param safe_user_perm_tbl Data frame with Safe Data user permissions.
#' @param safe_setting_tbl Data frame with Safe Setting details.
#' @param safe_output_tbl Data frame with Safe Output details.
#' @param break_by Optional string with variable to be used for breaking down
#'     each table (e.g., server), as opposed to display all the results in a
#'     single table.
#'
#' @returns String with updated Markdown report.
#' @keywords internal
#' @noRd
.markdown_report_body <- function(
  report_contents,
  overview_tbl,
  safe_people_tbl,
  safe_project_tbl,
  safe_data_tbl,
  safe_user_perm_tbl,
  safe_setting_tbl,
  safe_output_tbl,
  break_by = NULL
) {
  # local bindings
  actionStatus <- description <- permission <- NULL

  report_contents <- c(report_contents, "\n<hr />\n", "## Entities")

  ## append Safe People details
  report_contents <- c(
    report_contents,
    "\n### People\n",
    safe_people_tbl |>
      .break_tibble(varname = break_by) |>
      paste0(collapse = "\n")
  )

  ## append Safe Project & Safe Data details
  report_contents <- c(
    report_contents,
    "### Project(s)\n",
    safe_project_tbl |>
      .break_tibble(varname = break_by) |>
      paste0(collapse = "\n")
  )

  ## append Safe Data details
  report_contents <- c(
    report_contents,
    "### Data\n",
    safe_data_tbl |>
      .break_tibble(varname = break_by) |>
      paste0(collapse = "\n")
  )

  ## append Safe Data permissions
  #### check if `overview_tbl` has `permission` field
  if ("permission" %in% colnames(overview_tbl)) {
    report_contents <- c(
      report_contents,
      "#### Data permissions\n",
      safe_user_perm_tbl |>
        dplyr::select(-actionStatus, -description, -permission) |>
        .break_tibble(varname = break_by) |>
        paste0(collapse = "\n")
    )
  }

  ## append Safe Settings details
  report_contents <- c(
    report_contents,
    "### Settings\n",
    safe_setting_tbl |>
      .break_tibble(varname = break_by) |>
      paste0(collapse = "\n")
  )

  if (!is.null(safe_output_tbl) && nrow(safe_output_tbl) > 0) {
    ## append Safe Outputs details
    report_contents <- c(
      report_contents,
      "### Outputs\n",
      safe_output_tbl |>
        .break_tibble(varname = break_by) |>
        paste0(collapse = "\n")
    )
  }

  report_contents
}

#' Embed RO-Crate in Markdown report
#'
#' @inheritParams .markdown_report_body
#' @param rocrate RO-Crate object (see [rocrateR::rocrate]).
#' @param section_txt String with to be used as the section header
#'     (e.g., RO-Crate).
#'
#' @returns String with update Markdown report.
#' @keywords internal
#' @noRd
.markdown_report_rocrate <- function(
  report_contents,
  rocrate,
  section_txt,
  max_line_length = 200
) {
  # save the input into intermediate JSON file
  tmp_file <- tempfile(fileext = ".json")
  # delete temporary file
  on.exit(unlink(tmp_file, recursive = TRUE, force = TRUE))
  # store RO-Crate in JSON format
  jsonlite::write_json(
    rocrate,
    path = tmp_file,
    pretty = TRUE,
    auto_unbox = TRUE
  )
  # load formatted RO-Crate as text
  rocrate_txt <- readLines(tmp_file) |>
    # shorten long lines, beyond `max_line_length`
    sapply(function(x) {
      if (nchar(x) > max_line_length && max_line_length > 10) {
        return(paste0(
          substr(x, 1, max_line_length - 10),
          "... <line truncated> ...",
          substr(x, nchar(x) - 10, nchar(x))
        ))
      }
      x
    })
  report_contents <- c(
    report_contents,
    "\n\\newpage\n",
    section_txt,
    "\n```json",
    # display formatted RO-Crate
    rocrate_txt,
    "\n```"
  )
}

#' Create diagram for RO-Crate overview
#'
#' @param overview_tbl Data frame with overview details for the RO-Crate.
#' @inheritParams report
#'
#' @returns Diagram object
#' @keywords internal
#' @noRd
.overview_diagram <- function(
  overview_tbl,
  include_user_perm,
  filepath,
  render,
  diag_title
) {
  # local bindings
  fx <- permission <- NULL

  ## initialise `vars` and `labelvar`
  vars <- c("project", "asset")
  labelvar <- c(project = "Project", asset = "Data")

  # check if `overview_tbl` has `permission` field AND include_user_perm = TRUE
  if ("permission" %in% colnames(overview_tbl) && include_user_perm) {
    vars <- c(vars, "permission")
    labelvar <- c(labelvar, permission = "Access Level")
  }

  # attach name/user and label it 'People'
  vars <- c(vars, "name")
  labelvar <- c(labelvar, name = "People")

  # check if `overview_tbl` has a `fx` field
  if ("fx" %in% colnames(overview_tbl)) {
    vars <- c(vars, "fx")
    labelvar <- c(labelvar, fx = "Function")

    # replace 'NA' with empty string for `fx`
    overview_tbl <- overview_tbl |>
      dplyr::mutate(fx = ifelse(is.na(fx), "", fx))
  }

  # attach 'server' if found in `overview_tbl`
  if ("server" %in% colnames(overview_tbl)) {
    vars <- c("server", vars)
    labelvar <- c(server = "Server", labelvar)
  }

  # aggregate the data if `permission` exists in `overview_tbl`
  if ("permission" %in% colnames(overview_tbl)) {
    overview_agg <- overview_tbl |>
      dplyr::group_by(dplyr::pick(vars[vars != "permission"])) |>
      dplyr::reframe(
        permission = paste0(unique(permission), collapse = " & "),
      )
  } else {
    overview_agg <- overview_tbl
  }

  ## generate diagram
  diagram_lst <- overview_agg |>
    vtree::vtree(
      vars = vars,
      labelvar = labelvar,
      showpct = FALSE,
      showcount = FALSE,
      horiz = FALSE,
      varnamebold = TRUE,
      splitwidth = 1,
      vsplitwidth = 1,
      folder = dirname(filepath),
      title = diag_title,
      pngknit = render,
      prune = list(fx = "")
    )

  ## if `render = TRUE`, then render diagram as PNG
  diagram_filepath <- NULL

  if (render) {
    diagram_filepath <- diagram_lst |>
      vtree::grVizToImageFile(
        folder = dirname(filepath),
        filename = gsub("md$", "png", basename(filepath))
      )
  }

  list(diag_lst = diagram_lst, diag_path = diagram_filepath)
}

#' Extract the tables needed to report on an RO-Crate
#'
#' Extracts the Five Safes details from an RO-Crate and combines them in an
#' overview table. This is shared by the reports for a single RO-Crate and for
#' a list of RO-Crates.
#'
#' @param x RO-Crate object. If it has a `path` attribute, the contents of its
#'     `File` entities are loaded from that directory.
#'
#' @returns List with the elements `rocrate` (RO-Crate with the contents
#'     loaded), `overview_tbl` (overview table), `safe_people`, `safe_project`,
#'     `safe_data`, `safe_data_permissions`, `safe_setting` and `safe_output`
#'     (tables).
#' @keywords internal
#' @noRd
.report_tables <- function(x) {
  # local bindings
  asset <- encodingFormat <- fx <- name <- permission <- NULL
  perm_id <- person_id <- project <- timestamp <- user <- NULL
  asset_id <- NULL

  # check if the input object has a `path` attribute
  roc_path <- get_crate_context(x, "path")
  if (!is.null(roc_path)) {
    # check if any of the entities with `@type = 'File'` have empty `content`
    x <- x |>
      load_content(roc_path = roc_path)
  }

  # extract details for ... ----
  ## Safe People ----
  safe_people_rocrate <- .try_load(extract_safe_people(x))$value

  ## Safe Data ----
  safe_data_rocrate <- .try_load(extract_safe_data(x))$value

  # attempt to extract user permission entities
  user_perm_entity_lst <- .try_load(
    x |>
      .get_entity(type = c("ReadAction", "WriteAction", "ControlAction"))
  )$value

  ## Safe Projects ----
  # extract project IDs from the Safe People RO-Crate
  member_of <- .try_load(
    safe_people_rocrate |>
      .get_entity(type = "Person") |>
      sapply(\(x) getElement(x, "memberOf")) |>
      unlist()
  )$value

  # use Safe People membership to extract Project details
  safe_project_rocrate <- .try_load(
    extract_safe_project(x, id = member_of)
  )$value

  ## Safe Settings ----
  safe_setting_rocrate <- .try_load(extract_safe_setting(x))$value

  ## Safe Outputs ----
  safe_outputs_rocrate <- .try_load(extract_safe_output(x))$value

  # verify contents of RO-Crate ----
  has_project_ents <- !is.null(safe_project_rocrate)
  has_data_ents <- !is.null(safe_data_rocrate)
  has_people_ents <- !is.null(safe_people_rocrate)

  # if not all these flags are `TRUE`, return error message
  if (!all(has_project_ents, has_data_ents, has_people_ents)) {
    stop(
      paste(
        "The given RO-Crate is missing the following:",
        ifelse(has_project_ents, "", " - Project entity (`@type = 'Project'`)"),
        ifelse(has_data_ents, "", " - Data entity (`@type = 'Dataset'`)"),
        ifelse(has_people_ents, "", " - People entity (`type = 'Person'`)"),
        sep = "\n"
      ),
      call. = FALSE
    )
  }

  # flatten the entities into tables ----
  ### extract (if available) table with user permissions
  user_perm_tbl <- flatten_user_perm_entity(user_perm_entity_lst)
  ### extract table with Safe People details
  safe_people_tbl <- flatten_safe_people(safe_people_rocrate)
  ### extract table with Safe Project details
  safe_project_tbl <- flatten_safe_project(safe_project_rocrate)
  ### extract table with Safe Data details
  safe_data_tbl <- flatten_safe_data(safe_data_rocrate)

  # create overview ----
  overview_tbl <- tibble::tibble()
  if (!is.null(user_perm_tbl) && nrow(user_perm_tbl) > 0) {
    overview_tbl <- user_perm_tbl |>
      # combine with Safe People details
      dplyr::left_join(safe_people_tbl, by = "person_id") |>
      # subset columns of interest
      dplyr::select(perm_id, person_id, name, asset_id, permission) |>
      # combine with Safe Data details
      dplyr::left_join(safe_data_tbl, by = "asset_id") |>
      # combine with Safe Project details
      dplyr::left_join(safe_project_tbl, by = c("asset_id", "asset"))
  } else {
    overview_tbl <- safe_people_tbl |>
      purrr::pmap(function(person_id, name, ...) {
        tibble::tibble(person_id, name) |>
          dplyr::bind_cols(safe_project_tbl)
      }) |>
      purrr::list_c()
  }

  # attempt extracting list of functions executed by the users from Safe Outputs
  safe_output_tbl <- flatten_safe_output(safe_outputs_rocrate) |>
    # extract only entities with mappings and functions, stored in CSV format
    dplyr::filter(encodingFormat == "text/csv") |>
    # extract content
    purrr::pluck("content", .default = list()) |>
    purrr::list_flatten() |>
    purrr::map(tibble::as_tibble) |>
    purrr::list_rbind()

  # initialise safe_output_tbl_v2, to be included in the returned outputs
  safe_output_tbl_v2 <- tibble::tibble()

  if (!is.null(safe_output_tbl) && nrow(safe_output_tbl) > 0) {
    # split `asset` into `project` and `asset`
    safe_output_tbl_v2 <- safe_output_tbl |>
      dplyr::mutate(
        project = gsub("(?=\\.).*$", "", asset, perl = TRUE),
        asset = gsub("^.*(?<=\\.)", "", asset, perl = TRUE)
      ) |>
      dplyr::distinct(project, asset, user, fx, timestamp)

    # append the list of functions to the overview table
    overview_tbl <- overview_tbl |>
      dplyr::left_join(
        safe_output_tbl_v2,
        by = c("project" = "project", "asset" = "asset", "name" = "user")
      ) |>
      # replace 'NA' in fx & timestamp with empty string
      dplyr::mutate(
        timestamp = dplyr::case_when(is.na(timestamp) ~ "", TRUE ~ timestamp),
        fx = dplyr::case_when(is.na(fx) ~ "", TRUE ~ fx)
      )
  }

  list(
    rocrate = x,
    overview_tbl = overview_tbl,
    safe_people = safe_people_tbl,
    safe_project = safe_project_tbl,
    safe_data = safe_data_tbl,
    safe_data_permissions = user_perm_tbl,
    safe_setting = flatten_safe_setting(safe_setting_rocrate),
    safe_output = safe_output_tbl_v2
  )
}

#' Create tidy version of the overview table
#'
#' @inheritParams .overview_diagram
#'
#' @returns Data frame with tidy overview table.
#' @keywords internal
#' @noRd
.tidy_overview <- function(overview_tbl, include_user_perm) {
  # local bindings
  fx <- permission <- timestamp <- NULL

  ## initialise `vars` and `varslab`
  vars <- c("project", "asset")
  varslab <- c("Project" = "project", "Data" = "asset")

  # check if `overview_tbl` has `permission` field AND include_user_perm = TRUE
  if ("permission" %in% colnames(overview_tbl) && include_user_perm) {
    vars <- c(vars, "permission")
    varslab <- c(varslab, "Access Level" = "permission")
  }

  # attach name/user and label it 'People'
  vars <- c(vars, "name")
  varslab <- c(varslab, "People" = "name")

  # check if `overview_tbl` has a `fx` field
  if ("fx" %in% colnames(overview_tbl)) {
    vars <- c(vars, "fx", "timestamp")
    varslab <- c(
      varslab,
      "Function" = "fx",
      "Timestamp" = "timestamp"
    )

    # replace 'NA' with empty string for `fx` and `timestamp`
    overview_tbl <- overview_tbl |>
      dplyr::mutate(
        fx = ifelse(is.na(fx), "", fx),
        timestamp = ifelse(is.na(timestamp), "", timestamp)
      )
  }

  # attach 'server' if found in `overview_tbl`
  if ("server" %in% colnames(overview_tbl)) {
    vars <- c("server", vars)
    varslab <- c("Server" = "server", varslab)
  }

  # create tidy data frame
  tidy_overview_tbl <- overview_tbl |>
    dplyr::distinct(dplyr::pick(dplyr::all_of(vars)))

  if ("permission" %in% colnames(overview_tbl)) {
    if ("fx" %in% colnames(overview_tbl)) {
      vars_agg <- vars[!vars %in% c("permission", "fx", "timestamp")]
      tidy_overview_tbl <- tidy_overview_tbl |>
        dplyr::group_by(dplyr::pick(dplyr::all_of(vars_agg))) |>
        dplyr::reframe(
          permission = paste0(unique(permission), collapse = " & "),
          fx = fx,
          timestamp = timestamp,
          .groups = "drop"
        )
    } else {
      tidy_overview_tbl <- tidy_overview_tbl |>
        dplyr::group_by(dplyr::pick(vars[vars != "permission"])) |>
        dplyr::reframe(
          permission = paste0(unique(permission), collapse = " & ")
        )
    }
  }

  tidy_overview_tbl |>
    dplyr::select(dplyr::all_of(varslab)) |>
    dplyr::distinct()
}

#' Write the Markdown report
#'
#' The report is written to a temporary file in the same directory and then
#' renamed, so a previous version is only replaced once the new one is
#' complete. Directories are never deleted.
#'
#' @inheritParams .validate_report_path
#' @param report_contents Vector of strings with the report.
#'
#' @returns `filepath`, invisibly.
#' @keywords internal
#' @noRd
.write_report <- function(report_contents, filepath) {
  tmp_file <- tempfile(".report-", tmpdir = dirname(filepath), fileext = ".md")
  on.exit(unlink(tmp_file))
  writeLines(report_contents, tmp_file)

  if (!file.rename(tmp_file, filepath)) {
    stop("The report could not be written to: ", filepath, call. = FALSE)
  }

  invisible(filepath)
}

#' Validate the file path of a report
#'
#' @param filepath String with the path to the report (markdown) file.
#' @param overwrite Boolean flag to indicate if an existing file can be
#'     overwritten.
#'
#' @returns `TRUE`, invisibly. If the path is not valid, an error is thrown.
#' @keywords internal
#' @noRd
.validate_report_path <- function(filepath, overwrite) {
  if (
    !is.character(filepath) ||
      length(filepath) != 1 ||
      is.na(filepath) ||
      !nzchar(filepath)
  ) {
    stop("`filepath` must be a single file path.", call. = FALSE)
  }

  # a directory is never a valid report, even if `overwrite = TRUE`
  if (dir.exists(filepath) || grepl("[/\\\\]$", filepath)) {
    stop(
      "The given file path points to a directory, not a file: ",
      filepath,
      call. = FALSE
    )
  }

  # ensure the given file path exists
  if (!dir.exists(dirname(filepath))) {
    stop(
      "The given file path directory does not exist. Try running the ",
      "following command first:\n\t`mkdir -p ",
      dirname(filepath),
      "`",
      call. = FALSE
    )
  }

  # check if the filepath points to an existing file
  if (file.exists(filepath) && !overwrite) {
    stop(
      "The given file path points to an existing file. Try setting ",
      "`overwrite = TRUE` or changing the file path!",
      call. = FALSE
    )
  }

  invisible(TRUE)
}
