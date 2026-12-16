test_that("validate_backend() validates an unvalidated crate", {
  con <- fake_opal_con()
  crate <- structure(list(), class = "rocrate")
  calls <- new.env(parent = emptyenv())
  calls$con <- 0L
  calls$version <- 0L
  calls$permissions <- 0L

  local_mocked_bindings(
    validate_con = function(x, ...) {
      calls$con <- calls$con + 1L
      invisible(TRUE)
    },
    validate_backend_version = function(x, ...) {
      calls$version <- calls$version + 1L
      invisible(TRUE)
    },
    check_permissions = function(x, ...) {
      calls$permissions <- calls$permissions + 1L
      invisible(TRUE)
    }
  )

  expect_invisible(validate_backend(con, rocrate = crate))
  expect_identical(calls$con, 1L)
  expect_identical(calls$version, 1L)
  expect_identical(calls$permissions, 1L)
})

test_that("validated crates skip checks with the same connection", {
  con <- fake_opal_con()
  crate <- structure(list(), class = "rocrate")
  attr(crate, "connection") <- con
  attr(crate, "backend_validated") <- TRUE

  local_mocked_bindings(
    validate_con = function(...) {
      testthat::fail("validate_con() should not be called")
    },
    validate_backend_version = function(...) {
      testthat::fail("validate_backend_version() should not be called")
    },
    check_permissions = function(...) {
      testthat::fail("check_permissions() should not be called")
    }
  )

  expect_invisible(validate_backend(con, rocrate = crate))
})

test_that("a crate is validated when the connection differs", {
  original_con <- fake_opal_con(username = "original")
  new_con <- fake_opal_con(username = "different")
  crate <- structure(list(), class = "rocrate")
  attr(crate, "connection") <- original_con
  attr(crate, "backend_validated") <- TRUE

  calls <- new.env(parent = emptyenv())
  calls$con <- 0L
  calls$version <- 0L
  calls$permissions <- 0L

  local_mocked_bindings(
    validate_con = function(x, ...) {
      calls$con <- calls$con + 1L
      expect_identical(x, new_con)
      invisible(TRUE)
    },
    validate_backend_version = function(x, ...) {
      calls$version <- calls$version + 1L
      expect_identical(x, new_con)
      invisible(TRUE)
    },
    check_permissions = function(x, ...) {
      calls$permissions <- calls$permissions + 1L
      expect_identical(x, new_con)
      invisible(TRUE)
    }
  )

  expect_invisible(validate_backend(new_con, rocrate = crate))
  expect_identical(calls$con, 1L)
  expect_identical(calls$version, 1L)
  expect_identical(calls$permissions, 1L)
})

test_that("validate_backend() does not continue after a validation failure", {
  con <- fake_opal_con()
  crate <- structure(list(), class = "rocrate")
  calls <- new.env(parent = emptyenv())
  calls$version <- 0L
  calls$permissions <- 0L

  local_mocked_bindings(
    validate_con = function(x, ...) stop("connection invalid", call. = FALSE),
    validate_backend_version = function(x, ...) {
      calls$version <- calls$version + 1L
      invisible(TRUE)
    },
    check_permissions = function(x, ...) {
      calls$permissions <- calls$permissions + 1L
      invisible(TRUE)
    }
  )

  expect_error(validate_backend(con, rocrate = crate), "connection invalid")
  expect_identical(calls$version, 0L)
  expect_identical(calls$permissions, 0L)
})

test_that("crate validation requires a TRUE flag and an identical connection", {
  con <- fake_opal_con()
  other_con <- fake_opal_con(username = "other")
  crate <- structure(list(), class = "rocrate")

  expect_false(backend_validated(con, rocrate = crate))

  attr(crate, "backend_validated") <- TRUE
  expect_false(backend_validated(con, rocrate = crate))

  attr(crate, "connection") <- con
  expect_true(backend_validated(con, rocrate = crate))
  expect_false(backend_validated(other_con, rocrate = crate))

  attr(crate, "backend_validated") <- NA
  expect_false(backend_validated(con, rocrate = crate))
})

test_that("a crating session validates once and reuses the context flag", {
  con <- fake_opal_con()
  crate <- structure(list(), class = "rocrate")
  calls <- new.env(parent = emptyenv())
  calls$con <- 0L
  calls$version <- 0L
  calls$permissions <- 0L

  local_mocked_bindings(
    validate_con = function(x, ...) {
      calls$con <- calls$con + 1L
      invisible(TRUE)
    },
    validate_backend_version = function(x, ...) {
      calls$version <- calls$version + 1L
      invisible(TRUE)
    },
    check_permissions = function(x, ...) {
      calls$permissions <- calls$permissions + 1L
      invisible(TRUE)
    }
  )

  # Initialisation validates the connection before marking the crate context.
  expect_invisible(validate_backend(con, rocrate = crate))
  crate <- set_crate_context(crate, connection = con, validated = TRUE)

  # Subsequent operations in the same session reuse the validation result.
  expect_invisible(validate_backend(con, rocrate = crate))
  expect_invisible(validate_backend(con, rocrate = crate))

  expect_identical(calls$con, 1L)
  expect_identical(calls$version, 1L)
  expect_identical(calls$permissions, 1L)
})

# helper: mock the requests made to get the members of a project
mock_members_requests <- function(.env = parent.frame()) {
  calls <- new.env(parent = emptyenv())
  calls$exists <- 0L
  calls$tables <- 0L
  calls$resources <- 0L
  calls$perms <- character()
  perms <- function(subject) {
    data.frame(
      subject = subject,
      type = "user",
      permission = "view",
      stringsAsFactors = FALSE
    )
  }

  testthat::local_mocked_bindings(
    project_exists = function(x, ...) {
      calls$exists <- calls$exists + 1L
      invisible(TRUE)
    },
    backend_tables = function(x, project, ...) {
      calls$tables <- calls$tables + 1L
      list(list(name = "T1"))
    },
    backend_resources = function(x, project, ...) {
      calls$resources <- calls$resources + 1L
      list(list(name = "R1", parameters = ""))
    },
    backend_project_perms = function(x, project, ...) {
      calls$perms <- c(calls$perms, "project")
      perms("admin")
    },
    backend_table_perms = function(x, project, table, ...) {
      calls$perms <- c(calls$perms, paste0("table:", table))
      perms("table_user")
    },
    backend_resource_perms = function(x, project, resource, ...) {
      calls$perms <- c(calls$perms, paste0("resource:", resource))
      perms("resource_user")
    },
    .env = .env
  )

  calls
}

test_that("backend_project_members() combines project and asset permissions", {
  mock_members_requests()

  res <- backend_project_members(fake_opal_con(), project = "P1")

  expect_equal(res$subject, c("admin", "table_user", "resource_user"))
  expect_equal(res$via, c("project", "table", "resource"))
  expect_equal(res$asset, c(NA, "T1", "R1"))
  expect_named(res, c("subject", "type", "permission", "via", "asset"))
})

test_that("backend_project_members() lists the assets if none are given", {
  calls <- mock_members_requests()

  backend_project_members(fake_opal_con(), project = "P1")

  expect_equal(calls$tables, 1L)
  expect_equal(calls$resources, 1L)
  expect_equal(calls$perms, c("project", "table:T1", "resource:R1"))
})

test_that("backend_project_members() uses the given assets as they are", {
  calls <- mock_members_requests()

  # `character(0)` means no tables, it is not the same as `NULL` (all of them)
  res <- backend_project_members(
    fake_opal_con(),
    project = "P1",
    tables = character(0),
    resources = "R2"
  )

  expect_equal(calls$tables, 0L)
  expect_equal(calls$resources, 0L)
  expect_equal(calls$exists, 0L)
  expect_equal(calls$perms, c("project", "resource:R2"))
  expect_equal(res$via, c("project", "resource"))
})

test_that("backend_project_members() can get the permissions from elsewhere", {
  calls <- mock_members_requests()
  requested <- list()

  res <- backend_project_members(
    fake_opal_con(),
    project = "P1",
    tables = "T1",
    resources = character(0),
    permissions = function(type, asset = NULL) {
      requested[[length(requested) + 1]] <<- list(type = type, asset = asset)
      data.frame(subject = "cached", type = "user", permission = "view")
    }
  )

  expect_equal(res$subject, c("cached", "cached"))
  expect_equal(
    requested,
    list(
      list(type = "project", asset = NULL),
      list(type = "table", asset = "T1")
    )
  )
  # the backend is not requested
  expect_length(calls$perms, 0)
})
