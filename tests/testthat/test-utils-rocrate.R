test_that("CSV file content is loaded correctly", {
  skip_if_not_installed("rocrateR")

  # create temporary directory
  tmp_dir <- file.path(tempdir(), "dsROCRate_tests")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE))

  # create a CSV file
  csv_path <- file.path(tmp_dir, "data.csv")
  write.csv(data.frame(a = 1:3, b = letters[1:3]), csv_path, row.names = FALSE)

  # create minimal RO-Crate
  roc <- rocrateR::rocrate_5s()

  # Add File entity without content
  roc <- rocrateR::add_entity(
    roc,
    entity = rocrateR::entity(
      id = "data.csv",
      type = "File",
      encodingFormat = "text/csv"
    )
  )

  # Run function
  roc2 <- load_content(roc, tmp_dir)

  # Retrieve entity
  ent <- rocrateR::get_entity(roc2, id = "data.csv")[[1]]

  expect_false(is.null(ent$content))
  expect_s3_class(ent$content[[1]], "data.frame")
  expect_equal(nrow(ent$content[[1]]), 3)
})

test_that("Text file content is loaded correctly", {
  skip_if_not_installed("rocrateR")

  # create temporary directory
  tmp_dir <- file.path(tempdir(), "dsROCRate_tests")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE))

  # create text file
  txt_path <- file.path(tmp_dir, "notes.txt")
  writeLines(c("line1", "line2"), txt_path)

  # create minimal RO-Crate
  roc <- rocrateR::rocrate_5s()

  roc <- rocrateR::add_entity(
    roc,
    entity = rocrateR::entity(
      id = "notes.txt",
      type = "File",
      encodingFormat = "text/plain"
    )
  )

  roc2 <- load_content(roc, tmp_dir)

  ent <- rocrateR::get_entity(roc2, id = "notes.txt")[[1]]

  expect_false(is.null(ent$content))
  expect_equal(ent$content[[1]], c("line1", "line2"))
})

test_that("Entities with existing content are not modified", {
  skip_if_not_installed("rocrateR")

  # create temporary directory
  tmp_dir <- file.path(tempdir(), "dsROCRate_tests")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE))

  # create minimal RO-Crate
  roc <- rocrateR::rocrate_5s()

  roc <- rocrateR::add_entity(
    roc,
    entity = rocrateR::entity(
      id = "existing.txt",
      type = "File",
      encodingFormat = "text/plain",
      content = list("already here")
    )
  )

  roc2 <- load_content(roc, tmp_dir)

  ent <- rocrateR::get_entity(roc2, id = "existing.txt")[[1]]

  expect_equal(ent$content[[1]], "already here")
})

test_that("Missing files do not break function and are skipped", {
  skip_if_not_installed("rocrateR")

  # create temporary directory
  tmp_dir <- file.path(tempdir(), "dsROCRate_tests")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE))

  # create minimal RO-Crate
  roc <- rocrateR::rocrate_5s()

  roc <- rocrateR::add_entity(
    roc,
    entity = rocrateR::entity(
      id = "missing.txt",
      type = "File",
      encodingFormat = "text/plain"
    )
  )

  expect_no_error({
    roc2 <- load_content(roc, tmp_dir)
  })

  ent <- rocrateR::get_entity(roc2, id = "missing.txt")[[1]]

  expect_true(is.null(ent$content))
})

test_that("load_content works end-to-end with real RO-Crate structure", {
  skip_if_not_installed("rocrateR")

  # create temporary directory
  tmp_dir <- file.path(tempdir(), "dsROCRate_tests")
  dir.create(tmp_dir, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE, force = TRUE))

  # create files inside RO-Crate
  writeLines("hello world", file.path(tmp_dir, "file1.txt"))
  write.csv(
    data.frame(x = 42),
    file.path(tmp_dir, "file2.csv"),
    row.names = FALSE
  )

  # create minimal RO-Crate
  roc <- rocrateR::rocrate_5s()

  # add both files as entities
  roc <- rocrateR::add_entity(
    roc,
    entity = rocrateR::entity(
      id = "file1.txt",
      type = "File",
      encodingFormat = "text/plain"
    )
  )

  roc <- rocrateR::add_entity(
    roc,
    entity = rocrateR::entity(
      id = "file2.csv",
      type = "File",
      encodingFormat = "text/csv"
    )
  )

  # run function
  roc2 <- load_content(roc, tmp_dir)

  ent1 <- rocrateR::get_entity(roc2, id = "file1.txt")[[1]]
  ent2 <- rocrateR::get_entity(roc2, id = "file2.csv")[[1]]

  expect_equal(ent1$content[[1]], "hello world")
  expect_s3_class(ent2$content[[1]], "data.frame")
  expect_equal(ent2$content[[1]]$x, 42)
})

# RO-Crate root next to a file that must not be read
local_crate_with_secret <- function(.env = parent.frame()) {
  base <- withr::local_tempdir(.local_envir = .env)
  root <- file.path(base, "crate")
  dir.create(root)
  writeLines("secret", file.path(base, "secret.txt"))
  list(root = root, secret = file.path(base, "secret.txt"))
}

file_crate <- function(id) {
  rocrateR::rocrate_5s() |>
    rocrateR::add_entity(
      rocrateR::entity(id = id, type = "File", encodingFormat = "text/plain")
    )
}

file_content <- function(rocrate, id) {
  rocrateR::get_entity(rocrate, id = id)[[1]]$content
}

test_that("load_content reads relative paths inside the RO-Crate", {
  paths <- local_crate_with_secret()
  dir.create(file.path(paths$root, "logs"))
  writeLines("ok", file.path(paths$root, "logs", "a.txt"))

  for (id in c("logs/a.txt", "./logs/a.txt")) {
    roc <- load_content(file_crate(id), paths$root)
    expect_equal(file_content(roc, id)[[1]], "ok")
  }
})

test_that("load_content rejects paths with `..`", {
  paths <- local_crate_with_secret()
  dir.create(file.path(paths$root, "logs"))

  for (id in c("../secret.txt", "logs/../../secret.txt", "..\\secret.txt")) {
    expect_warning(
      roc <- load_content(file_crate(id), paths$root),
      "paths with `..` are not allowed"
    )
    expect_null(file_content(roc, id))
  }
})

test_that("load_content rejects absolute paths", {
  paths <- local_crate_with_secret()

  for (id in c(paths$secret, "~/secret.txt", "C:/secret.txt")) {
    expect_warning(
      roc <- load_content(file_crate(id), paths$root),
      "absolute paths are not allowed"
    )
    expect_null(file_content(roc, id))
  }
})

test_that("load_content rejects symlinks pointing outside the RO-Crate", {
  skip_on_os("windows")
  paths <- local_crate_with_secret()
  file.symlink(paths$secret, file.path(paths$root, "link.txt"))
  file.symlink(dirname(paths$secret), file.path(paths$root, "up"))

  for (id in c("link.txt", "up/secret.txt")) {
    expect_warning(
      roc <- load_content(file_crate(id), paths$root),
      "outside the RO-Crate"
    )
    expect_null(file_content(roc, id))
  }
})

test_that("load_content silently skips missing files, directories and URLs", {
  paths <- local_crate_with_secret()
  dir.create(file.path(paths$root, "logs"))

  for (id in c("missing.txt", "logs", "https://example.org/a.txt")) {
    expect_silent(roc <- load_content(file_crate(id), paths$root))
    expect_null(file_content(roc, id))
  }
})

test_that("load_content limits the file size and does not decompress", {
  paths <- local_crate_with_secret()
  writeLines(strrep("a", 100), file.path(paths$root, "big.txt"))
  expect_warning(
    roc <- load_content(file_crate("big.txt"), paths$root, max_file_size = 10),
    "larger than"
  )
  expect_null(file_content(roc, "big.txt"))

  con <- gzfile(file.path(paths$root, "a.txt"), "w")
  writeLines(rep("bomb", 1000), con)
  close(con)
  roc <- load_content(file_crate("a.txt"), paths$root)
  expect_false("bomb" %in% unlist(file_content(roc, "a.txt")))
})
