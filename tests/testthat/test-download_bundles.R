test_that("bundle_ids needs internal Connect and one id per app", {
  expect_error(check_bundle_ids_arg("1", "a", "sio"), class = "phsdeploy_bad_argument")
  expect_error(check_bundle_ids_arg(c("1", "2"), "a", "int"), class = "phsdeploy_bad_argument")
  expect_error(check_bundle_ids_arg("1", NULL, "int"), class = "phsdeploy_bad_argument")
  expect_error(check_bundle_ids_arg("x1", "a", "int"), class = "phsdeploy_bad_argument")
  expect_equal(check_bundle_ids_arg(c(5, NA), c("a", "b"), "int"), c(a = "5"))
  expect_null(check_bundle_ids_arg(NULL, "a", "int"))
})

test_that("pick_bundles points ready apps at the chosen bundle only", {
  found <- data.frame(
    app_id = c("g1", "g2", "g3"), app_name = c("one", "two", "three"),
    bundle_id = c("10", "20", NA), bundle_created = c("t", "t", NA),
    status = c("ready", "ready", "never_deployed")
  )
  out <- pick_bundles(found, c("g1", "three"), c("9", "5"))
  expect_equal(out$bundle_id, c("9", "20", NA))
  expect_true(is.na(out$bundle_created[1]))
  expect_equal(out$status, c("ready", "ready", "never_deployed"))
})
