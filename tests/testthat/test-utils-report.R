test_that(".validate_report_path() accepts a new file in a directory", {
  filepath <- file.path(withr::local_tempdir(), "report.md")

  expect_invisible(.validate_report_path(filepath, overwrite = FALSE))
  expect_true(.validate_report_path(filepath, overwrite = FALSE))
})

test_that(".validate_report_path() errors if the directory does not exist", {
  filepath <- file.path(withr::local_tempdir(), "nope", "report.md")

  expect_error(
    .validate_report_path(filepath, overwrite = TRUE),
    "directory does not exist"
  )
  # the suggested command can be copied and pasted
  expect_error(
    .validate_report_path(filepath, overwrite = TRUE),
    paste0("following command first:\n\t`mkdir -p ", dirname(filepath), "`"),
    fixed = TRUE
  )
})

test_that(".validate_report_path() only overwrites existing files if asked", {
  filepath <- file.path(withr::local_tempdir(), "report.md")
  writeLines("previous version", filepath)

  expect_error(
    .validate_report_path(filepath, overwrite = FALSE),
    "points to an existing file"
  )
  expect_true(.validate_report_path(filepath, overwrite = TRUE))
})

test_that(".crate_root() returns the directory of a metadata file", {
  expect_equal(
    .crate_root("path/to/crate/ro-crate-metadata.json"),
    "path/to/crate"
  )
})

test_that(".crate_root() returns an RO-Crate directory as it is", {
  dir <- withr::local_tempdir()

  expect_equal(.crate_root(dir), dir)
})

test_that(".crate_root() does not guess the root of other RO-Crate formats", {
  # BagIt directory
  bag <- withr::local_tempdir()
  writeLines("BagIt-Version: 1.0", file.path(bag, "bagit.txt"))
  expect_null(.crate_root(bag))

  # archive
  expect_null(.crate_root("path/to/crate.zip"))
  expect_null(.crate_root(NULL))
  expect_null(.crate_root(c("a.json", "b.json")))
})

test_that(".report_tables() extracts the tables from an RO-Crate", {
  crate <- mock_report_crate(with_outputs = TRUE)

  res <- .report_tables(crate)

  expect_named(
    res,
    c(
      "rocrate",
      "overview_tbl",
      "safe_people",
      "safe_project",
      "safe_data",
      "safe_data_permissions",
      "safe_setting",
      "safe_output"
    )
  )
  expect_s3_class(res$rocrate, "rocrate")
  expect_equal(res$safe_people$name, "dsuser")
  expect_equal(res$safe_project$project, c("P1", "P1"))
  # one permission per table
  expect_equal(nrow(res$safe_data_permissions), 2)
  expect_true(
    all(
      c("name", "project", "asset", "permission") %in% names(res$overview_tbl)
    )
  )
  expect_equal(unique(res$overview_tbl$asset), c("T1", "T2"))
  # ... with the functions executed by the user
  expect_true("fx" %in% names(res$overview_tbl))
  expect_gt(nrow(res$safe_output), 0)
  expect_true(any(res$overview_tbl$fx != ""))
})

test_that(".report_tables() combines people and projects without permissions", {
  crate <- mock_report_crate(table_perm_subjects = character())

  res <- .report_tables(crate)

  expect_equal(nrow(res$safe_data_permissions %||% tibble::tibble()), 0)
  expect_false("permission" %in% names(res$overview_tbl))
  expect_equal(res$overview_tbl$name, c("dsuser", "dsuser"))
  expect_equal(res$overview_tbl$project, c("P1", "P1"))
})

test_that(".report_tables() reports which entities are missing", {
  expect_error(
    .report_tables(rocrateR::rocrate_5s()),
    "RO-Crate is missing the following"
  )
})

test_that(".report_tables() loads the contents from the path of the RO-Crate", {
  crate <- mock_report_crate()
  crate <- set_crate_context(crate, path = "path/to/crate")
  loaded_from <- NULL
  local_mocked_bindings(
    load_content = function(rocrate, roc_path, ...) {
      loaded_from <<- roc_path
      rocrate
    }
  )

  .report_tables(crate)

  expect_equal(loaded_from, "path/to/crate")
})

test_that(".report_tables() does not load contents without a path", {
  crate <- mock_report_crate()
  n_calls <- 0L
  local_mocked_bindings(
    load_content = function(rocrate, ...) {
      n_calls <<- n_calls + 1L
      rocrate
    }
  )

  .report_tables(crate)

  expect_equal(n_calls, 0L)
})

test_that(".combine_report_tables() puts the servers together", {
  tables <- list(
    site_a = .report_tables(mock_report_crate("P1", with_outputs = TRUE)),
    site_b = .report_tables(mock_report_crate("P2", with_outputs = TRUE))
  )

  res <- .combine_report_tables(tables)

  expect_named(
    res,
    c(
      "overview_tbl",
      "safe_people",
      "safe_project",
      "safe_data",
      "safe_data_permissions",
      "safe_setting",
      "safe_output"
    )
  )
  expect_equal(unique(res$overview_tbl$server), c("site_a", "site_b"))
  expect_equal(unique(res$overview_tbl$project), c("P1", "P2"))
  expect_equal(
    unique(res$overview_tbl[res$overview_tbl$server == "site_b", ]$project),
    "P2"
  )
  expect_equal(res$safe_people$server, c("site_a", "site_b"))
  expect_equal(unique(res$safe_project$server), c("site_a", "site_b"))
  expect_equal(unique(res$safe_output$server), c("site_a", "site_b"))
})

test_that(".combine_report_tables() works if no server has permissions", {
  tables <- list(
    a = .report_tables(mock_report_crate("P1", character())),
    b = .report_tables(mock_report_crate("P2", character()))
  )

  res <- .combine_report_tables(tables)

  expect_equal(res$overview_tbl$server, c("a", "a", "b", "b"))
  expect_equal(res$overview_tbl$name, rep("dsuser", 4))
  expect_false("permission" %in% names(res$overview_tbl))
})

test_that(".combine_report_tables() keeps servers without permissions", {
  tables <- list(
    a = .report_tables(mock_report_crate("P1", "dsuser")),
    b = .report_tables(mock_report_crate("P2", character()))
  )

  res <- .combine_report_tables(tables)

  expect_equal(unique(res$overview_tbl$server), c("a", "b"))
  # no access level for the server without permissions (and no `NA`)
  expect_equal(res$overview_tbl$permission, c("read", "read", "", ""))
})

test_that(".validate_report_path() rejects directories and invalid paths", {
  dir <- withr::local_tempdir()

  for (overwrite in c(FALSE, TRUE)) {
    expect_error(.validate_report_path(dir, overwrite), "points to a directory")
    expect_error(
      .validate_report_path(paste0(dir, "/new/"), overwrite),
      "points to a directory"
    )
  }
  for (filepath in list(c("a.md", "b.md"), NA_character_, "", NULL)) {
    expect_error(.validate_report_path(filepath, TRUE), "single file path")
  }
})

test_that(".write_report() replaces files, but never directories", {
  dir <- withr::local_tempdir()
  filepath <- file.path(dir, "report.md")
  writeLines("old", filepath)
  .write_report("new", filepath)
  expect_equal(readLines(filepath), "new")

  victim <- file.path(dir, "victim")
  dir.create(victim)
  writeLines("keep", file.path(victim, "keep.txt"))
  expect_error(
    suppressWarnings(.write_report("new", victim)),
    "could not be written"
  )
  expect_equal(readLines(file.path(victim, "keep.txt")), "keep")
  # no temporary files are left behind
  expect_setequal(
    list.files(dir, all.files = TRUE, no.. = TRUE),
    c("report.md", "victim")
  )
})

test_that(".escape_md() escapes markup and keeps other values", {
  expect_equal(.escape_md("<b>&"), "&#60;b&#62;&#38;")
  expect_equal(.escape_md("a\nb"), "a b")
  expect_equal(.escape_md(list(c("x", "y"), "[z]")), c("x, y", "&#91;z&#93;"))
  expect_equal(.escape_md(1:2), 1:2)
})

test_that("escaped values are shown as text, not interpreted", {
  skip_if_not(rmarkdown::pandoc_available())
  dir <- withr::local_tempdir()
  secret <- file.path(dir, "secret.txt")
  writeLines("LOCALSECRET", secret)
  values <- c(
    sprintf('<img src="%s">', secret),
    sprintf("![x](%s)", secret),
    sprintf("\\input{%s}", secret),
    sprintf("`\\input{%s}`{=latex}", secret),
    "x\n\n<script>alert(1)</script>"
  )
  input <- file.path(dir, "in.md")
  writeLines(.kable_escaped(data.frame(name = values)), input)

  convert <- function(to) {
    output <- file.path(dir, paste0("out.", to))
    rmarkdown::pandoc_convert(input, to = to, output = output)
    paste(readLines(output), collapse = "\n")
  }
  html <- convert("html")
  expect_false(grepl("<img|<script", html))
  expect_match(html, "&lt;img\\s+src")
  latex <- convert("latex")
  expect_false(grepl("\\input{", latex, fixed = TRUE))
  expect_false(grepl("\\includegraphics", latex, fixed = TRUE))
})
