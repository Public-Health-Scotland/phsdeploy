from <- "11111111-1111-1111-1111-111111111111"
to <- "22222222-2222-2222-2222-222222222222"

# A fake internal Connect, answering int_call() by path.
fake_int <- function(items, env = list(), task = list(finished = TRUE, code = 0L, output = list("built")),
                     user_role = "publisher", calls = new.env()) {
  calls$log <- character()
  function(client, method, path, query = list(), body = NULL, body_path = NULL, ...) {
    calls$log <- c(calls$log, paste(method, path))
    guid <- sub("^v1/content/([^/]+).*$", "\\1", path)
    if (path == "v1/user") return(list(guid = "u", username = "me", user_role = user_role))
    if (grepl("/environment$", path)) return(env[[guid]] %||% list())
    if (grepl("/deploy$", path)) {
      items[[guid]]$bundle_id <<- body$bundle_id
      return(list(task_id = "t1"))
    }
    if (startsWith(path, "v1/tasks/")) return(task)
    if (method == "GET" && startsWith(path, "v1/content/")) return(items[[guid]])
    stop("Unexpected call: ", method, " ", path)
  }
}

items <- function(target_role = "owner", target_mode = "shiny", locked = FALSE) {
  stats::setNames(list(
    list(guid = from, app_role = "editor", app_mode = "shiny", bundle_id = "10"),
    list(guid = to, app_role = target_role, app_mode = target_mode, bundle_id = "20", locked = locked, content_url = "https://connect/live/")
  ), c(from, to))
}

mock_move <- function(fake, manifest_mode = "shiny") {
  local_mocked_bindings(
    int_call = fake,
    download_bundle = function(guid, dir, bundle_id = NULL, client) {
      list(path = file.path(dir, "b.tar.gz"), guid = guid, bundle_id = bundle_id %||% "10", sha256 = "abc")
    },
    read_bundle_manifest = function(path) list(metadata = list(appmode = manifest_mode)),
    connect_upload_bundle = function(client, guid, path) data.frame(id = "30", active = FALSE, size = 1, created_time = "now"),
    get_int_content_bundles = function(guid, client) data.frame(id = c("20", "30")),
    .env = parent.frame()
  )
}

test_that("connect_deploy_bundle moves the bundle and reports what ran before", {
  mock_move(fake_int(items()))
  progress <- character()
  result <- withCallingHandlers(
    connect_deploy_bundle(list(api_key = "k"), from, to, wait = 5),
    phsdeploy_progress = function(m) {
      progress <<- c(progress, m$step)
      invokeRestart("muffleMessage")
    }
  )
  expect_equal(result$bundle_id, "30")
  expect_equal(result$previous_bundle_id, "20")
  expect_equal(result$from$bundle_id, "10")
  expect_equal(result$to$guid, to)
  expect_equal(progress, c("check", "download", "upload", "activate", "verify", "done"))
})

test_that("connect_deploy_bundle refuses the same item twice", {
  expect_error(connect_deploy_bundle(list(), from, from), class = "phsdeploy_bad_argument")
})

test_that("connect_deploy_bundle refuses a target the key can only view, before downloading", {
  mock_move(fake_int(items(target_role = "viewer")))
  local_mocked_bindings(download_bundle = function(...) stop("downloaded"))
  err <- expect_error(connect_deploy_bundle(list(), from, to), class = "phsdeploy_forbidden")
  expect_equal(err$end, "to")
})

test_that("connect_deploy_bundle refuses a locked target", {
  mock_move(fake_int(items(locked = TRUE)))
  expect_error(connect_deploy_bundle(list(), from, to), class = "phsdeploy_locked")
})

test_that("connect_deploy_bundle refuses a bundle of another content type", {
  mock_move(fake_int(items(target_mode = "quarto-static")))
  expect_error(connect_deploy_bundle(list(), from, to), class = "phsdeploy_app_mode_mismatch")
})

test_that("a target never deployed takes any content type", {
  mock_move(fake_int(items(target_mode = "unknown")), manifest_mode = "quarto-static")
  expect_equal(suppressMessages(connect_deploy_bundle(list(), from, to))$bundle_id, "30")
})

test_that("missing environment variables warn, not stop", {
  env <- stats::setNames(list(list("DB_HOST", "API_KEY"), list("DB_HOST")), c(from, to))
  mock_move(fake_int(items(), env = env))
  expect_warning(
    result <- suppressMessages(connect_deploy_bundle(list(), from, to)),
    class = "phsdeploy_env_mismatch"
  )
  expect_equal(result$env_missing, "API_KEY")
})

test_that("a failed build is an error, with the task id", {
  mock_move(fake_int(items(), task = list(finished = TRUE, code = 1L, error = "install failed", output = list())))
  err <- expect_error(suppressMessages(connect_deploy_bundle(list(api_key = "k"), from, to)), class = "phsdeploy_connect_deploy_failed")
  expect_equal(err$task_id, "t1")
})

test_that("a build still running when wait ends is a timeout error", {
  mock_move(fake_int(items(), task = list(finished = FALSE, output = list(), last = 0L)))
  expect_error(suppressMessages(connect_deploy_bundle(list(), from, to, wait = 0)), class = "phsdeploy_connect_deploy_timeout")
})

test_that("connect_activate_bundle refuses a bundle that isn't the item's", {
  local_mocked_bindings(
    int_call = fake_int(items()),
    get_int_content_bundles = function(guid, client) data.frame(id = "20")
  )
  expect_error(connect_activate_bundle(list(), to, "99"), class = "phsdeploy_unknown_bundle")
})

test_that("connect_activate_bundle returns the bundle active before", {
  local_mocked_bindings(
    int_call = fake_int(items()),
    get_int_content_bundles = function(guid, client) data.frame(id = c("19", "20"))
  )
  result <- connect_activate_bundle(list(), to, 19)
  expect_equal(result$bundle_id, "19")
  expect_equal(result$previous_bundle_id, "20")
})

test_that("check_app_modes compares the manifest with the target", {
  expect_true(check_app_modes(list(metadata = list(appmode = "shiny")), list(app_mode = "shiny")))
  expect_true(check_app_modes(list(metadata = list(appmode = "shiny")), list(app_mode = NULL)))
  expect_error(
    check_app_modes(list(metadata = list(appmode = "shiny")), list(app_mode = "api")),
    class = "phsdeploy_app_mode_mismatch"
  )
})
