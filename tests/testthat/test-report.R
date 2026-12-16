test_that("report.default errors", {
  expect_error(report(123))
})

test_that("report.character errors for invalid path", {
  expect_error(
    report("nonexistent_path", render = FALSE),
    "The provided path does not exist"
  )
})

test_that("report.character errors if read_rocrate fails", {
  # create temporary file
  tmp_dir <- file.path(tempdir(), "dsROCRate_tests")
  tmp_file <- tempfile(tmpdir = tmp_dir)
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE))
  file.create(tmp_file)

  testthat::with_mocked_bindings(
    read_rocrate = function(...) stop("fail"),
    code = {
      expect_error(
        report(tmp_file, render = FALSE),
        "Could not determine how to load RO-Crate from provided input"
      )
    },
    .package = "rocrateR"
  )
})

test_that("report.character errors if input is invalid .zip", {
  # create temporary file
  tmp_dir <- file.path(tempdir(), "dsROCRate_tests")
  tmp_file <- tempfile(tmpdir = tmp_dir, fileext = ".zip")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE))
  file.create(tmp_file)

  expect_error(report(tmp_file, render = FALSE))
})

test_that("report.character dispatches to rocrate method", {
  # create temporary file
  tmp_dir <- file.path(tempdir(), "dsROCRate_tests")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE))
  json_file <- file.path(tmp_dir, "ro-crate-metadata.json")
  writeLines("{}", json_file)

  fake_rocrate <- structure(list(), class = "rocrate")

  testthat::local_mocked_bindings(
    read_rocrate = function(...) fake_rocrate,
    .package = "rocrateR"
  )
  testthat::with_mocked_bindings(
    load_content = function(x, ...) x,
    report.character = function(x, ...) "OK",
    code = {
      result <- report(tmp_dir, render = FALSE)
      expect_equal(result, "OK")
    },
    .package = "dsROCrate"
  )
})

test_that("report.rocrate errors if required entities missing", {
  fake_rocrate <- structure(list(), class = "rocrate")

  testthat::local_mocked_bindings(
    is_rocrate = function(...) TRUE,
    .package = "rocrateR"
  )

  testthat::with_mocked_bindings(
    extract_safe_people = function(...) NULL,
    extract_safe_project = function(...) NULL,
    extract_safe_data = function(...) NULL,
    code = {
      expect_error(
        report(fake_rocrate, render = FALSE),
        "missing"
      )
    },
    .package = "dsROCrate"
  )
})

test_that("report.rocrate returns expected structure", {
  fake_rocrate <- structure(list(), class = "rocrate")

  safe_people <- list()
  safe_project <- list()
  safe_data <- list()

  testthat::local_mocked_bindings(
    is_rocrate = function(...) TRUE,
    .package = "rocrateR"
  )

  testthat::with_mocked_bindings(
    extract_safe_people = function(...) safe_people,
    extract_safe_project = function(...) safe_project,
    extract_safe_data = function(...) safe_data,
    extract_safe_setting = function(...) NULL,
    extract_safe_output = function(...) NULL,
    flatten_safe_people = function(...) {
      tibble::tibble(person_id = "u1", name = "dsuser", project = "P1")
    },
    flatten_safe_project = function(...) {
      tibble::tibble(
        project_id = "p1",
        project = "P1",
        asset_id = "t1",
        asset = "T1"
      )
    },
    flatten_safe_data = function(...) {
      tibble::tibble(asset_id = "t1", asset = "T1")
    },
    flatten_safe_output = function(...) tibble::tibble(),
    flatten_user_perm_entity = function(...) NULL,
    .overview_diagram = function(...) list(diag_lst = "diag", diag_path = NULL),
    .tidy_overview = function(...) tibble::tibble(project = "P1"),
    .markdown_report_header = function(...) "HEADER",
    .markdown_report_body = function(...) "BODY",
    .markdown_report_rocrate = function(...) "ROCRATE",
    code = {
      result <- report(
        fake_rocrate,
        render = FALSE,
        filepath = tempfile(fileext = ".md")
      )

      expect_type(result, "list")
      expect_named(
        result,
        c(
          "overview_diagram",
          "overview_data",
          "safe_people",
          "safe_project",
          "safe_data",
          "safe_data_permissions",
          "safe_setting",
          "safe_output"
        )
      )
    },
    .package = "dsROCrate"
  )
})

test_that("report.rocrate prevents overwrite", {
  fake_rocrate <- structure(list(), class = "rocrate")
  # create temporary file
  tmp_dir <- file.path(tempdir(), "dsROCRate_tests")
  tmp_file <- tempfile(tmpdir = tmp_dir, fileext = ".md")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE))
  file.create(tmp_file)

  testthat::local_mocked_bindings(
    is_rocrate = function(...) TRUE,
    .package = "rocrateR"
  )

  testthat::with_mocked_bindings(
    extract_safe_people = function(...) list(),
    extract_safe_project = function(...) list(),
    extract_safe_data = function(...) list(),
    code = {
      expect_error(
        report(fake_rocrate, filepath = tmp_file, overwrite = FALSE),
        "existing file"
      )
    },
    .package = "dsROCrate"
  )
})

test_that("report.list fails when given an invalid RO-Crate", {
  crates <- list(
    site_a = mock_report_crate("P1", with_outputs = TRUE),
    site_b = structure(list(), class = c("rocrate", "list"))
  )

  expect_error(
    report(crates, render = FALSE, filepath = tempfile(fileext = ".md"))
  )
})

test_that("report.list() reports on a list of RO-Crates", {
  local_mock_overview_diagram()
  crates <- list(
    site_a = mock_report_crate("P1", with_outputs = TRUE),
    site_b = mock_report_crate("P2", with_outputs = TRUE)
  )

  res <- suppressMessages(
    report(crates, render = FALSE, filepath = tempfile(fileext = ".md"))
  )

  expect_named(
    res,
    c(
      "overview_diagram",
      "overview_data",
      "safe_people",
      "safe_project",
      "safe_data",
      "safe_data_permissions",
      "safe_setting",
      "safe_output",
      "safe_project_tbl"
    )
  )
  expect_equal(res$safe_people$server, c("site_a", "site_b"))
  expect_equal(unique(res$safe_project$project), c("P1", "P2"))
  expect_equal(unique(res$safe_output$server), c("site_a", "site_b"))
  # name used by previous versions
  expect_identical(res$safe_project_tbl, res$safe_project)
  expect_equal(unique(res$overview_data$Server), c("site_a", "site_b"))
})

test_that("report.list() writes a section for each server", {
  local_mock_overview_diagram()
  filepath <- tempfile(fileext = ".md")
  crates <- list(
    site_a = mock_report_crate("P1"),
    site_b = mock_report_crate("P2")
  )

  suppressMessages(report(crates, render = FALSE, filepath = filepath))
  md <- readLines(filepath)

  expect_true("## RO-Crates" %in% md)
  expect_true("### 'site_a' server" %in% md)
  expect_true("### 'site_b' server" %in% md)
})

test_that("report.list() names the servers if the list has no names", {
  local_mock_overview_diagram()
  filepath <- tempfile(fileext = ".md")
  crates <- list(mock_report_crate("P1"), mock_report_crate("P2"))

  res <- suppressMessages(report(crates, render = FALSE, filepath = filepath))

  expect_equal(res$safe_people$server, c("server_1", "server_2"))
  expect_true("### 'server_2' server" %in% readLines(filepath))
})

test_that("report.list() works if the RO-Crates have no permissions", {
  local_mock_overview_diagram()
  crates <- list(
    a = mock_report_crate("P1", table_perm_subjects = character()),
    b = mock_report_crate("P2", table_perm_subjects = character())
  )

  res <- suppressMessages(
    report(crates, render = FALSE, filepath = tempfile(fileext = ".md"))
  )

  expect_equal(res$overview_data$Server, c("a", "a", "b", "b"))
  expect_equal(res$overview_data$People, rep("dsuser", 4))
  expect_equal(nrow(res$safe_data_permissions), 0)
})

test_that("report.list() keeps the servers without permissions", {
  local_mock_overview_diagram()
  crates <- list(
    a = mock_report_crate("P1", table_perm_subjects = "dsuser"),
    b = mock_report_crate("P2", table_perm_subjects = character())
  )

  res <- suppressMessages(
    report(crates, render = FALSE, filepath = tempfile(fileext = ".md"))
  )

  expect_equal(unique(res$overview_data$Server), c("a", "b"))
  # the server without permissions has no access level (and no `NA`)
  expect_equal(res$overview_data[["Access Level"]], c("read", "read", "", ""))
})

test_that("report.list() builds the diagram once and each RO-Crate once", {
  n_diagrams <- 0L
  n_crates <- 0L
  original <- .markdown_report_rocrate
  local_mocked_bindings(
    .overview_diagram = function(...) {
      n_diagrams <<- n_diagrams + 1L
      list(diag_lst = "diagram", diag_path = "diagram.png")
    },
    .markdown_report_rocrate = function(...) {
      n_crates <<- n_crates + 1L
      original(...)
    }
  )
  crates <- list(
    a = mock_report_crate("P1"),
    b = mock_report_crate("P2"),
    c = mock_report_crate("P3")
  )

  suppressMessages(
    report(crates, render = FALSE, filepath = tempfile(fileext = ".md"))
  )

  expect_equal(n_diagrams, 1L)
  expect_equal(n_crates, 3L)
})

test_that("report.list() does not overwrite files unless told to", {
  local_mock_overview_diagram()
  filepath <- tempfile(fileext = ".md")
  writeLines("previous version", filepath)
  crates <- list(a = mock_report_crate("P1"), b = mock_report_crate("P2"))

  expect_error(
    report(crates, render = FALSE, filepath = filepath),
    "points to an existing file"
  )
  expect_equal(readLines(filepath), "previous version")

  suppressMessages(
    report(crates, render = FALSE, filepath = filepath, overwrite = TRUE)
  )
  expect_gt(length(readLines(filepath)), 1)
})

test_that("report.list() fails if the directory of the file does not exist", {
  crates <- list(a = mock_report_crate("P1"))
  filepath <- file.path(withr::local_tempdir(), "nope", "report.md")

  expect_error(
    report(crates, render = FALSE, filepath = filepath),
    "directory does not exist"
  )
})

test_that("report.list() and report.rocrate() agree on a single RO-Crate", {
  local_mock_overview_diagram()
  crate <- mock_report_crate("P1", with_outputs = TRUE)

  single <- suppressMessages(
    report(crate, render = FALSE, filepath = tempfile(fileext = ".md"))
  )
  listed <- suppressMessages(
    report(
      list(site = crate),
      render = FALSE,
      filepath = tempfile(fileext = ".md")
    )
  )

  # same tables (the list also has the name of the server)
  for (name in c("safe_people", "safe_project", "safe_data", "safe_output")) {
    expect_equal(
      dplyr::select(listed[[name]], -server),
      single[[name]],
      info = name
    )
  }
  expect_equal(
    dplyr::select(listed$safe_data_permissions, -server),
    single$safe_data_permissions
  )
})

test_that("report.rocrate() labels the RO-Crate, not a server", {
  local_mock_overview_diagram()
  filepath <- tempfile(fileext = ".md")

  suppressMessages(
    report(mock_report_crate(), render = FALSE, filepath = filepath)
  )
  md <- readLines(filepath)

  expect_true("## RO-Crate" %in% md)
  expect_false(any(grepl("server$", md[grepl("^#+ '", md)])))
  expect_false("## RO-Crates" %in% md)
})

test_that("report.character() loads the files of an RO-Crate directory", {
  local_mock_overview_diagram()
  dir <- withr::local_tempdir()
  crate <- mock_report_crate(with_outputs = TRUE, path = dir)
  rocrateR::write_rocrate(crate, file.path(dir, "ro-crate-metadata.json"))

  res <- suppressMessages(
    report(dir, render = FALSE, filepath = tempfile(fileext = ".md"))
  )

  expect_gt(nrow(res$safe_output), 0)
})

test_that("report.character() loads the files from the metadata file", {
  local_mock_overview_diagram()
  dir <- withr::local_tempdir()
  crate <- mock_report_crate(with_outputs = TRUE, path = dir)
  metadata <- file.path(dir, "ro-crate-metadata.json")
  rocrateR::write_rocrate(crate, metadata)

  res <- suppressMessages(
    report(metadata, render = FALSE, filepath = tempfile(fileext = ".md"))
  )

  expect_gt(nrow(res$safe_output), 0)
})

test_that(".tidy_overview collapses permissions correctly", {
  df <- tibble::tibble(
    project = "P1",
    asset = "T1",
    name = "dsuser",
    permission = c("read", "write")
  )

  result <- .tidy_overview(df, include_user_perm = TRUE)

  expect_true("Access Level" %in% colnames(result))
  expect_match(result$`Access Level`, "read")
})

test_that(".break_tibble splits by group", {
  df <- tibble::tibble(
    server = c("A", "B"),
    value = 1:2
  )

  result <- .break_tibble(df, "server")

  expect_length(result, 2)
})

test_that(".break_tibble returns input table when varname = NULL", {
  df <- tibble::tibble(
    server = c("A", "B"),
    value = 1:2
  )

  expect_equal(knitr::kable(df), .break_tibble(df, NULL))
})

test_that("report fails if the given path points to a non-existing directory", {
  expect_error(
    report(rocrateR::rocrate_5s(), filepath = "path/to/dir")
  )
})

test_that("report works end-to-end with real dsROCrate audit outputs", {
  # create temporary file
  tmp_dir <- file.path(tempdir(), "dsROCRate_tests")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE))

  # open connection to OBiBa's Opal demo server
  opal_con <- opal_demo_con()

  # generate audit RO-Crate for a Safe Project
  # suppress warnings about missing logs
  suppressWarnings({
    roc <- audit(
      opal_con,
      project = "CNSIM",
      path = tmp_dir
    )
  })

  out_file <- file.path(tmp_dir, "report.md")

  # ignore warnings about missing permission entities
  suppressWarnings(
    result <- report(
      roc,
      filepath = out_file,
      render = FALSE,
      overwrite = TRUE
    )
  )

  # ---- assertions ----
  expect_true(file.exists(out_file))
  expect_type(result, "list")

  expect_true("safe_people" %in% names(result))
  expect_true("safe_project" %in% names(result))
  expect_true("safe_data" %in% names(result))

  # close connection to OBiBa's Opal demo server
  opalr::opal.logout(opal_con)
})

test_that("report.character loads crate from disk", {
  # create temporary file
  tmp_dir <- file.path(tempdir(), "dsROCRate_tests")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE))

  # open connection to OBiBa's Opal demo server
  opal_con <- opal_demo_con()

  # generate audit RO-Crate for a Safe Project
  # suppress warnings about missing logs
  suppressWarnings({
    roc <- audit(
      opal_con,
      project = "CNSIM",
      path = tmp_dir
    )
  })

  # write crate to disk (real metadata file)
  path_to_rocrate_bag <- rocrateR::bag_rocrate(roc, path = tmp_dir)

  out_file <- file.path(tmp_dir, "report.md")

  # ignore warnings about missing permission entities
  suppressWarnings(
    result <- report(
      path_to_rocrate_bag,
      filepath = out_file,
      render = FALSE,
      overwrite = TRUE
    )
  )

  # ---- assertions ----
  expect_true(file.exists(out_file))
  expect_type(result, "list")

  # close connection to OBiBa's Opal demo server
  opalr::opal.logout(opal_con)
})

test_that("report.list aggregates outputs from a study audit", {
  # create temporary file
  tmp_dir <- file.path(tempdir(), "dsROCRate_tests")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE))

  # open connection to OBiBa's Opal demo server
  opal_con <- opal_demo_con()

  # generate audit RO-Crate for a study
  ## ignore warnings about missing logs
  suppressWarnings(
    roc <- audit(
      list(demo = opal_con),
      project = "CNSIM",
      path = tmp_dir
    )
  )

  out_file <- file.path(tmp_dir, "report.md")

  # ignore warnings about missing permission entities
  suppressWarnings(
    result <- report(
      roc,
      filepath = out_file,
      render = FALSE,
      overwrite = TRUE
    )
  )

  # ---- assertions ----
  expect_true(file.exists(out_file))
  expect_type(result, "list")

  # close connection to OBiBa's Opal demo server
  opalr::opal.logout(opal_con)
})

test_that("report.list handles missing outputs from a study audit", {
  local_mock_overview_diagram()
  # RO-Crates without Safe Outputs (e.g., no activity from the users)
  crates <- list(
    server1 = mock_report_crate("P1", with_outputs = FALSE),
    server2 = mock_report_crate("P2", with_outputs = FALSE)
  )

  result <- suppressMessages(
    report(crates, render = FALSE, filepath = tempfile(fileext = ".md"))
  )

  expect_type(result, "list")
  expect_equal(nrow(result$safe_output), 0)
  expect_false("fx" %in% names(result$overview_data))
  expect_equal(unique(result$overview_data$Server), c("server1", "server2"))
})
