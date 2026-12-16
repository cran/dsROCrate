# helper: mock all the backend requests made by `safe_project()` and
# `safe_data()`, and count them
mock_project_backend <- function(.env = parent.frame()) {
  calls <- new.env(parent = emptyenv())
  for (name in c(
    "validate",
    "exists",
    "project",
    "project_perms",
    "tables",
    "resources",
    "table_perms",
    "resource_perms"
  )) {
    calls[[name]] <- 0L
  }
  count <- function(name) {
    calls[[name]] <- calls[[name]] + 1L
  }
  timestamps <- list(
    created = "2026-10-13T04:26:14.076Z",
    lastUpdate = "2026-10-13T14:17:32.082Z"
  )

  testthat::local_mocked_bindings(
    validate_backend = function(x, ...) {
      count("validate")
      invisible(TRUE)
    },
    project_exists = function(x, ...) {
      count("exists")
      invisible(TRUE)
    },
    backend_users = function(x, ...) {
      list(
        list(principal = "administrator", groups = list("opal-administrator")),
        # (Opal does not return `groups` for the users without groups)
        list(principal = "dsuser"),
        list(principal = "outsider")
      )
    },
    backend_sys_perms = function(x, ...) {
      data.frame(
        subject = "opal-administrator",
        type = "group",
        permission = "administrate",
        stringsAsFactors = FALSE
      )
    },
    backend_projects = function(x, ...) data.frame(name = "CNSIM"),
    backend_project = function(x, project, ...) {
      count("project")
      list(name = project, timestamps = timestamps)
    },
    backend_project_perms = function(x, project, ...) {
      count("project_perms")
      data.frame(
        subject = "administrator",
        type = "user",
        permission = "administrate",
        stringsAsFactors = FALSE
      )
    },
    backend_tables = function(x, project, ...) {
      count("tables")
      list(
        list(name = "T1", timestamps = timestamps),
        list(name = "T2", timestamps = timestamps)
      )
    },
    backend_resources = function(x, project, ...) {
      count("resources")
      list()
    },
    backend_table_perms = function(x, project, ...) {
      count("table_perms")
      data.frame(
        subject = "dsuser",
        type = "user",
        permission = "view",
        stringsAsFactors = FALSE
      )
    },
    backend_resource_perms = function(x, project, ...) {
      count("resource_perms")
      data.frame(
        subject = character(),
        type = character(),
        permission = character(),
        stringsAsFactors = FALSE
      )
    },
    .env = .env
  )

  calls
}

test_that("safe_project() and safe_data() share requests about a project", {
  calls <- mock_project_backend()
  con <- fake_opal_con()

  crate <- init(con, project = "CNSIM") |>
    safe_project() |>
    safe_data()

  expect_equal(calls$exists, 1L)
  expect_equal(calls$tables, 1L)
  expect_equal(calls$resources, 1L)
  # the permissions of each table are still requested (see issue #42)
  expect_equal(calls$table_perms, 2L)
  expect_s3_class(crate, "rocrate")
})

test_that("safe_project() alone requests the project and assets once", {
  calls <- mock_project_backend()
  con <- fake_opal_con()

  safe_project(con, project = "CNSIM")

  expect_equal(calls$exists, 1L)
  expect_equal(calls$tables, 1L)
  expect_equal(calls$resources, 1L)
})

test_that("safe_data() alone requests the project and assets once", {
  calls <- mock_project_backend()
  con <- fake_opal_con()

  safe_data(con, project = "CNSIM")

  expect_equal(calls$exists, 1L)
  expect_equal(calls$tables, 1L)
  expect_equal(calls$resources, 1L)
})

test_that("functions called with a new RO-Crate do not share requests", {
  calls <- mock_project_backend()
  con <- fake_opal_con()

  safe_project(con, project = "CNSIM")
  safe_data(con, project = "CNSIM")

  expect_equal(calls$exists, 2L)
  expect_equal(calls$tables, 2L)
  expect_equal(calls$resources, 2L)
})

test_that("each project in the RO-Crate has its own shared requests", {
  calls <- mock_project_backend()
  con <- fake_opal_con()

  crate <- init(con) |>
    safe_project(project = "P1") |>
    safe_project(project = "P2") |>
    safe_data(project = "P1") |>
    safe_data(project = "P2")

  expect_equal(calls$exists, 2L)
  expect_equal(calls$tables, 2L)
  expect_equal(calls$resources, 2L)
  expect_equal(sort(names(attr(crate, "project_context"))), c("P1", "P2"))
})

test_that("init() discards the requests shared by a previous initialisation", {
  calls <- mock_project_backend()
  con <- fake_opal_con()

  crate <- init(con, project = "CNSIM") |> safe_project()
  expect_equal(calls$tables, 1L)

  crate <- init(con, rocrate = crate, project = "CNSIM")
  expect_null(attr(crate, "project_context"))

  safe_data(crate)
  expect_equal(calls$tables, 2L)
})

test_that("the requests are not shared with a different connection", {
  calls <- mock_project_backend()
  crate <- init(fake_opal_con("user_a"), project = "CNSIM") |> safe_project()

  safe_data(fake_opal_con("user_b"), rocrate = crate, project = "CNSIM")

  expect_equal(calls$tables, 2L)
})

test_that("sharing the requests does not change the RO-Crate", {
  mock_project_backend()
  con <- fake_opal_con()

  shared <- init(con, project = "CNSIM") |>
    safe_project() |>
    safe_data()

  # same steps, without sharing the requests
  separate <- init(con, project = "CNSIM") |>
    safe_project() |>
    reset_project_context() |>
    safe_data()

  expect_equal(shared$`@graph`, separate$`@graph`)
})

test_that("a missing project is reported by every function", {
  local_mocked_bindings(
    validate_backend = function(x, ...) invisible(TRUE),
    project_exists = function(x, ...) stop("project not found", call. = FALSE)
  )
  con <- fake_opal_con()

  expect_error(safe_project(con, project = "NOPE"), "project not found")
  expect_error(safe_data(con, project = "NOPE"), "project not found")
})

test_that("safe_project() and safe_data() share the permissions", {
  calls <- mock_project_backend()
  con <- fake_opal_con()

  init(con, project = "CNSIM") |>
    safe_project() |>
    safe_data()

  # requested by safe_project(), to get the members of the project
  expect_equal(calls$project_perms, 1L)
  expect_equal(calls$table_perms, 2L)
  expect_equal(calls$resource_perms, 0L)
})

test_that("the permissions are not shared between new RO-Crates", {
  calls <- mock_project_backend()
  con <- fake_opal_con()

  safe_project(con, project = "CNSIM")
  safe_data(con, project = "CNSIM")

  expect_equal(calls$project_perms, 1L)
  expect_equal(calls$table_perms, 4L)
})

test_that("safe_project() only requests the permissions of audited tables", {
  calls <- mock_project_backend()
  con <- fake_opal_con()

  init(con, project = "CNSIM", tables = "T1") |>
    safe_project() |>
    safe_data()

  expect_equal(calls$tables, 1L)
  # (the permissions of `T2` are not needed)
  expect_equal(calls$table_perms, 1L)
})

test_that("users with permissions on a table are members of the project", {
  # `dsuser` only has permissions on the tables, not on the project
  mock_project_backend()
  con <- fake_opal_con()

  crate <- init(con, project = "CNSIM", user = "dsuser") |>
    safe_people() |>
    safe_project()

  person <- .get_entity(crate, type = "Person")[[1]]
  project <- .get_entity(crate, type = "Project")[[1]]

  expect_equal(person$name, "dsuser")
  expect_true(project[["@id"]] %in% unlist(person$memberOf))
})

# is the (only) person of the RO-Crate linked to the project?
person_is_member <- function(crate) {
  person <- .get_entity(crate, type = "Person")[[1]]
  project <- .get_entity(crate, type = "Project")[[1]]

  project[["@id"]] %in% unlist(person$memberOf)
}

test_that("project membership does not depend on the order of the functions", {
  mock_project_backend()
  con <- fake_opal_con()

  members <- function(user, order) {
    crate <- init(con, project = "CNSIM", user = user)
    if (order == "people_project") {
      crate <- crate |> safe_people() |> safe_project()
    } else {
      crate <- crate |> safe_project() |> safe_people()
    }
    person_is_member(crate)
  }

  # `dsuser` has permissions on the tables, `outsider` has no permissions
  expect_true(members("dsuser", "people_project"))
  expect_true(members("dsuser", "project_people"))
  expect_false(members("outsider", "people_project"))
  expect_false(members("outsider", "project_people"))
})

test_that("safe_people() shares the requests made by safe_project()", {
  calls <- mock_project_backend()
  con <- fake_opal_con()

  init(con, project = "CNSIM", user = "dsuser") |>
    safe_project() |>
    safe_people() |>
    safe_data()

  expect_equal(calls$exists, 1L)
  expect_equal(calls$tables, 1L)
  expect_equal(calls$resources, 1L)
  expect_equal(calls$project_perms, 1L)
  expect_equal(calls$table_perms, 2L)
})

test_that("safe_people() requests the permissions if nothing was shared", {
  calls <- mock_project_backend()
  con <- fake_opal_con()
  crate <- init(con, project = "CNSIM", user = "dsuser") |> safe_project()
  # the same RO-Crate, without the shared requests
  crate <- reset_project_context(crate)
  tables_before <- calls$tables

  crate <- safe_people(crate)

  expect_true(person_is_member(crate))
  expect_equal(calls$tables, tables_before + 1L)
})

test_that("safe_people() shares the requests it makes with safe_data()", {
  calls <- mock_project_backend()
  con <- fake_opal_con()
  crate <- init(con, project = "CNSIM", user = "dsuser") |>
    safe_project() |>
    reset_project_context()

  # (requests the permissions again, there is nothing to share)
  crate <- safe_people(crate)
  safe_data(crate)

  expect_equal(calls$tables, 2L)
  expect_equal(calls$table_perms, 4L)
})

test_that("safe_people(set_project = FALSE) does not check the membership", {
  calls <- mock_project_backend()
  con <- fake_opal_con()
  crate <- init(con, project = "CNSIM", user = "dsuser") |> safe_project()
  crate <- reset_project_context(crate)
  tables_before <- calls$tables
  perms_before <- calls$table_perms

  crate <- safe_people(crate, set_project = FALSE)

  expect_false(person_is_member(crate))
  expect_equal(calls$tables, tables_before)
  expect_equal(calls$table_perms, perms_before)
})

test_that("audit() links the users with access to the project", {
  calls <- mock_project_backend()
  local_mocked_bindings(
    safe_setting = function(x, ...) x,
    safe_output = function(x, ...) x
  )
  con <- fake_opal_con()

  crate <- suppressMessages(
    audit(
      con,
      project = "CNSIM",
      tables = "T1",
      user = c("dsuser", "outsider")
    )
  )

  people <- .get_entity(crate, type = "Person")
  project_id <- .get_entity(crate, type = "Project")[[1]][["@id"]]
  member <- vapply(
    people,
    \(p) project_id %in% unlist(p$memberOf),
    logical(1)
  )
  names(member) <- vapply(people, \(p) p$name, character(1))

  expect_equal(sort(names(member)), c("dsuser", "outsider"))
  expect_true(member[["dsuser"]])
  expect_false(member[["outsider"]])
  # the requests are made once, for the audited table only
  expect_equal(calls$exists, 1L)
  expect_equal(calls$tables, 1L)
  expect_equal(calls$resources, 1L)
  expect_equal(calls$project_perms, 1L)
  expect_equal(calls$table_perms, 1L)
})
