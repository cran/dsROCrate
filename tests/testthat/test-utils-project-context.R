# helper: mock the backend requests about a project and count them
mock_asset_requests <- function(.env = parent.frame()) {
  calls <- new.env(parent = emptyenv())
  calls$exists <- 0L
  calls$tables <- 0L
  calls$resources <- 0L

  testthat::local_mocked_bindings(
    project_exists = function(x, ...) {
      calls$exists <- calls$exists + 1L
      invisible(TRUE)
    },
    backend_tables = function(x, project, ...) {
      calls$tables <- calls$tables + 1L
      list(list(name = "T1"), list(name = "T2"))
    },
    backend_resources = function(x, project, ...) {
      calls$resources <- calls$resources + 1L
      list()
    },
    .env = .env
  )

  calls
}

test_that("get_project_context() creates a context for the project", {
  con <- fake_opal_con()

  context <- get_project_context(con, "P1")

  expect_true(is_project_context(context))
  expect_equal(context$project, "P1")
  expect_identical(context$connection, con)
})

test_that("get_project_context() creates a context without an RO-Crate", {
  con <- fake_opal_con()
  crate <- structure(list(), class = "rocrate")

  expect_true(is_project_context(get_project_context(con, "P1", NULL)))
  expect_true(is_project_context(get_project_context(con, "P1", crate)))
})

test_that("get_project_context() reuses the context stored in the RO-Crate", {
  con <- fake_opal_con()
  crate <- structure(list(), class = "rocrate")
  context <- get_project_context(con, "P1", crate)
  crate <- set_project_context(crate, context)

  expect_identical(get_project_context(con, "P1", crate), context)
})

test_that("get_project_context() does not reuse another project's context", {
  con <- fake_opal_con()
  crate <- structure(list(), class = "rocrate")
  crate <- set_project_context(crate, get_project_context(con, "P1", crate))

  other <- get_project_context(con, "P2", crate)

  expect_equal(other$project, "P2")
  expect_false(identical(other, get_project_context(con, "P1", crate)))
})

test_that("get_project_context() does not reuse another connection's one", {
  crate <- structure(list(), class = "rocrate")
  context <- get_project_context(fake_opal_con("user_a"), "P1", crate)
  crate <- set_project_context(crate, context)

  other <- get_project_context(fake_opal_con("user_b"), "P1", crate)

  expect_false(identical(other, context))
  expect_equal(other$connection$username, "user_b")
})

test_that("set_project_context() keeps the contexts of other projects", {
  con <- fake_opal_con()
  crate <- structure(list(), class = "rocrate")
  context_1 <- new_project_context(con, "P1")
  context_2 <- new_project_context(con, "P2")

  crate <- crate |>
    set_project_context(context_1) |>
    set_project_context(context_2)

  expect_identical(get_project_context(con, "P1", crate), context_1)
  expect_identical(get_project_context(con, "P2", crate), context_2)
  expect_equal(sort(names(attr(crate, "project_context"))), c("P1", "P2"))
})

test_that("set_project_context() leaves the crate and its context untouched", {
  con <- fake_opal_con()
  crate <- structure(
    list(`@graph` = list(list(`@id` = "a"))),
    class = "rocrate"
  )
  crate <- set_crate_context(crate, connection = con, project = "P1")

  res <- set_project_context(crate, new_project_context(con, "P1"))

  expect_s3_class(res, "rocrate")
  expect_equal(unclass(res)$`@graph`, unclass(crate)$`@graph`)
  expect_equal(get_crate_context(res, "project"), "P1")
  # the input object is not modified
  expect_null(attr(crate, "project_context"))
})

test_that("reset_project_context() removes the stored contexts", {
  con <- fake_opal_con()
  crate <- structure(list(), class = "rocrate")
  crate <- set_project_context(crate, new_project_context(con, "P1"))

  res <- reset_project_context(crate)

  expect_null(attr(res, "project_context"))
  expect_false(
    identical(
      get_project_context(con, "P1", res),
      get_project_context(con, "P1", crate)
    )
  )
})

test_that("project_context_exists() asks the backend only once", {
  calls <- mock_asset_requests()
  context <- new_project_context(fake_opal_con(), "P1")

  expect_invisible(project_context_exists(context))
  project_context_exists(context)
  project_context_exists(context)

  expect_equal(calls$exists, 1L)
})

test_that("project_context_exists() does not remember a missing project", {
  calls <- new.env(parent = emptyenv())
  calls$exists <- 0L
  local_mocked_bindings(
    project_exists = function(x, ...) {
      calls$exists <- calls$exists + 1L
      stop("project not found", call. = FALSE)
    }
  )
  context <- new_project_context(fake_opal_con(), "P1")

  expect_error(project_context_exists(context), "project not found")
  expect_error(project_context_exists(context), "project not found")
  expect_equal(calls$exists, 2L)
})

test_that("project_context_assets() lists each type of asset once", {
  calls <- mock_asset_requests()
  context <- new_project_context(fake_opal_con(), "P1")

  first <- project_context_assets(context, "tables")
  second <- project_context_assets(context, "tables")
  project_context_assets(context, "resources")
  project_context_assets(context, "resources")

  expect_identical(first, second)
  expect_equal(first$name, c("T1", "T2"))
  expect_equal(calls$tables, 1L)
  expect_equal(calls$resources, 1L)
  # ... and the project is verified only once
  expect_equal(calls$exists, 1L)
})

test_that("project_context_assets() remembers that there are no assets", {
  calls <- mock_asset_requests()
  context <- new_project_context(fake_opal_con(), "P1")

  expect_null(project_context_assets(context, "resources"))
  expect_null(project_context_assets(context, "resources"))

  expect_equal(calls$resources, 1L)
})

test_that("project_context_assets() verifies the project before listing", {
  calls <- new.env(parent = emptyenv())
  calls$tables <- 0L
  local_mocked_bindings(
    project_exists = function(x, ...) stop("project not found", call. = FALSE),
    backend_tables = function(x, project, ...) {
      calls$tables <- calls$tables + 1L
      list(list(name = "T1"))
    }
  )
  context <- new_project_context(fake_opal_con(), "P1")

  expect_error(project_context_assets(context, "tables"), "project not found")
  expect_equal(calls$tables, 0L)
})

test_that("filtering the shared assets does not change them", {
  mock_asset_requests()
  context <- new_project_context(fake_opal_con(), "P1")

  assets <- project_context_assets(context, "tables")
  filtered <- dplyr::filter(assets, name == "T1")

  expect_equal(nrow(filtered), 1)
  expect_equal(project_context_assets(context, "tables")$name, c("T1", "T2"))
})

test_that("project_context_assets() requires a valid type", {
  context <- new_project_context(fake_opal_con(), "P1")

  expect_error(project_context_assets(context, "users"), "should be one of")
})

# helper: mock the permission requests of a project and count them
mock_permission_requests <- function(.env = parent.frame()) {
  calls <- new.env(parent = emptyenv())
  calls$exists <- 0L
  calls$tables <- 0L
  calls$resources <- 0L
  calls$project_perms <- 0L
  calls$table_perms <- 0L
  calls$resource_perms <- 0L
  perms <- function(subject, permission) {
    data.frame(
      subject = subject,
      type = "user",
      permission = permission,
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
      list(list(name = "T1"), list(name = "T2"))
    },
    backend_resources = function(x, project, ...) {
      calls$resources <- calls$resources + 1L
      list(list(name = "R1", parameters = ""))
    },
    backend_project_perms = function(x, project, ...) {
      calls$project_perms <- calls$project_perms + 1L
      perms("admin", "administrate")
    },
    backend_table_perms = function(x, project, table, ...) {
      calls$table_perms <- calls$table_perms + 1L
      perms(paste0("user_", table), "view")
    },
    backend_resource_perms = function(x, project, resource, ...) {
      calls$resource_perms <- calls$resource_perms + 1L
      perms(paste0("user_", resource), "view")
    },
    .env = .env
  )

  calls
}

test_that("project_context_permissions() requests each permission once", {
  calls <- mock_permission_requests()
  context <- new_project_context(fake_opal_con(), "P1")

  project_context_permissions(context, "project")
  project_context_permissions(context, "project")
  first <- project_context_permissions(context, "table", "T1")
  second <- project_context_permissions(context, "table", "T1")
  project_context_permissions(context, "table", "T2")
  project_context_permissions(context, "resource", "R1")
  project_context_permissions(context, "resource", "R1")

  expect_identical(first, second)
  expect_equal(first$subject, "user_T1")
  expect_equal(calls$project_perms, 1L)
  expect_equal(calls$table_perms, 2L)
  expect_equal(calls$resource_perms, 1L)
})

test_that("project_context_permissions() separates tables and resources", {
  mock_permission_requests()
  context <- new_project_context(fake_opal_con(), "P1")

  # same name, different type of asset
  table <- project_context_permissions(context, "table", "X")
  resource <- project_context_permissions(context, "resource", "X")

  expect_equal(table$subject, "user_X")
  expect_equal(resource$subject, "user_X")
  expect_equal(
    sort(ls(context$cache)),
    c("resource_permissions_X", "table_permissions_X")
  )
})

test_that("project_context_permissions() needs the name of the asset", {
  calls <- mock_permission_requests()
  context <- new_project_context(fake_opal_con(), "P1")

  expect_error(
    project_context_permissions(context, "table"),
    "`asset` name is required"
  )
  expect_error(
    project_context_permissions(context, "resource", c("R1", "R2")),
    "`asset` name is required"
  )
  expect_error(project_context_permissions(context, "users"), "should be one")
  expect_equal(calls$table_perms + calls$resource_perms, 0L)
})

test_that("project_context_members() combines the permissions", {
  mock_permission_requests()
  context <- new_project_context(fake_opal_con(), "P1")

  res <- project_context_members(context)

  expect_equal(
    res$subject,
    c("admin", "user_T1", "user_T2", "user_R1")
  )
  expect_equal(res$via, c("project", "table", "table", "resource"))
  expect_equal(res$asset, c(NA, "T1", "T2", "R1"))
})

test_that("project_context_members() requests everything once", {
  calls <- mock_permission_requests()
  context <- new_project_context(fake_opal_con(), "P1")

  first <- project_context_members(context)
  second <- project_context_members(context)

  expect_identical(first, second)
  expect_equal(calls$exists, 1L)
  expect_equal(calls$tables, 1L)
  expect_equal(calls$resources, 1L)
  expect_equal(calls$project_perms, 1L)
  expect_equal(calls$table_perms, 2L)
  expect_equal(calls$resource_perms, 1L)
})

test_that("project_context_members() does not list the assets again", {
  # projects without resources must not trigger another request: `NULL` means
  # that the assets are unknown, not that there are none
  calls <- new.env(parent = emptyenv())
  calls$exists <- 0L
  calls$resources <- 0L
  local_mocked_bindings(
    project_exists = function(x, ...) {
      calls$exists <- calls$exists + 1L
      invisible(TRUE)
    },
    backend_tables = function(x, project, ...) list(list(name = "T1")),
    backend_resources = function(x, project, ...) {
      calls$resources <- calls$resources + 1L
      list()
    },
    backend_project_perms = function(x, project, ...) {
      data.frame(subject = "admin", type = "user", permission = "administrate")
    },
    backend_table_perms = function(x, project, table, ...) {
      data.frame(subject = "dsuser", type = "user", permission = "view")
    }
  )
  context <- new_project_context(fake_opal_con(), "P1")

  res <- project_context_members(context)

  expect_equal(res$subject, c("admin", "dsuser"))
  expect_equal(calls$exists, 1L)
  expect_equal(calls$resources, 1L)
})

test_that("project_context_members() only considers the selected assets", {
  calls <- mock_permission_requests()
  context <- new_project_context(fake_opal_con(), "P1")

  res <- project_context_members(
    context,
    tables = c("T2", "unknown"),
    resources = character(0)
  )

  expect_equal(res$subject, c("admin", "user_T2"))
  expect_equal(calls$table_perms, 1L)
  expect_equal(calls$resource_perms, 0L)
})

test_that("project_context_members() shares the permissions it requested", {
  calls <- mock_permission_requests()
  context <- new_project_context(fake_opal_con(), "P1")

  project_context_members(context, tables = "T1")
  # ... for a selection of the assets, and for the rest
  project_context_members(context, tables = c("T1", "T2"))

  expect_equal(calls$table_perms, 2L)
  expect_equal(calls$project_perms, 1L)
})
