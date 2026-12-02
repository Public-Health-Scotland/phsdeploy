rules_for <- function(user_role, app_role, locked = FALSE) {
  rules <- connect_rules(user_role, app_role, locked)
  stats::setNames(rules$allowed, rules$action)
}

test_that("internal rules follow Connect's roles", {
  expect_equal(
    rules_for("publisher", "owner"),
    c(view = TRUE, download = TRUE, deploy = TRUE, set_access = TRUE, delete = TRUE)
  )
  expect_equal(
    rules_for("publisher", "editor"),
    c(view = TRUE, download = TRUE, deploy = TRUE, set_access = TRUE, delete = FALSE)
  )
  expect_equal(
    rules_for("viewer", "viewer"),
    c(view = TRUE, download = FALSE, deploy = FALSE, set_access = FALSE, delete = FALSE)
  )
  expect_equal(
    rules_for("publisher", "none"),
    c(view = FALSE, download = FALSE, deploy = FALSE, set_access = FALSE, delete = FALSE)
  )
  expect_true(all(rules_for("administrator", "none")))
})

test_that("a locked item can't be changed, even by an administrator", {
  rules <- connect_rules("administrator", "owner", locked = TRUE)
  expect_equal(rules$allowed, c(TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_match(rules$reason[rules$action == "deploy"], "locked")
})

test_that("every refusal has a reason and every permission has none", {
  rules <- connect_rules("viewer", "viewer", FALSE)
  expect_true(all(nzchar(rules$reason[!rules$allowed])))
  expect_true(all(!nzchar(rules$reason[rules$allowed])))
})

test_that("connect_permissions_frame adds a column per action from the listing alone", {
  items <- data.frame(guid = c("a", "b"), app_role = c("owner", "viewer"))
  out <- connect_permissions_frame(items, list(user_role = "publisher"))
  expect_equal(out$can_deploy, c(TRUE, FALSE))
  expect_equal(out$can_view, c(TRUE, TRUE))
  expect_error(connect_permissions_frame(data.frame(x = 1), list()), class = "phsdeploy_bad_argument")
})

test_that("check_connect_can names the end that refused", {
  me <- list(user_role = "publisher")
  item <- list(guid = "g", app_role = "viewer", locked = FALSE)
  err <- expect_error(check_connect_can(me, item, "deploy", "to"), class = "phsdeploy_forbidden")
  expect_equal(err$end, "to")
  locked <- list(guid = "g", app_role = "owner", locked = TRUE)
  expect_error(check_connect_can(me, locked, "deploy", "to"), class = "phsdeploy_locked")
  expect_true(check_connect_can(me, list(app_role = "editor"), "download", "from"))
})

test_that("cloud_permissions reads the item's permissions", {
  local_mocked_bindings(
    check_cld = function(cld, ...) invisible(cld),
    cloud_get_content = function(cld, id) list(id = id, permissions = list("content:read", "content:update"))
  )
  perms <- cloud_permissions(list(), "c0000002-0000-0000-0000-000000000001")
  expect_equal(perms$allowed[perms$action == "deploy"], TRUE)
  expect_true(perms$allowed[perms$action == "view"])
  expect_true(is.na(perms$allowed[perms$action == "delete"]))
  expect_equal(attr(perms, "permissions"), c("content:read", "content:update"))
})

test_that("cloud_permissions refuses deploys without content:update", {
  local_mocked_bindings(
    check_cld = function(cld, ...) invisible(cld),
    cloud_get_content = function(cld, id) list(id = id, permissions = list("content:read"))
  )
  perms <- cloud_permissions(list(), "c0000002-0000-0000-0000-000000000001")
  expect_false(perms$allowed[perms$action == "deploy"])
  expect_match(perms$reason[perms$action == "deploy"], "collaborator")
})
