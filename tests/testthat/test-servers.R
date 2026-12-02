# Every test runs with no PHSDEPLOY_* variables and its own settings file.
local_servers <- function(env = character(), .env = parent.frame()) {
  old <- grep("^PHSDEPLOY_", names(Sys.getenv()), value = TRUE)
  clear <- stats::setNames(rep(NA_character_, length(old)), old)
  path <- withr::local_tempfile(fileext = ".yml", .local_envir = .env)
  withr::local_envvar(c(clear, PHSDEPLOY_SERVERS = path, env), .local_envir = .env)
  local_mocked_bindings(keyring_usable = function() FALSE, .env = .env)
  path
}

test_that("add_server saves settings and nothing secret", {
  path <- local_servers()
  add_server("live", "connect", url = "https://connect.example.org/", default = TRUE)
  add_server("uat", "connect", url = "https://uat.example.org", publishing = FALSE)
  add_server("phs", "cloud", account = "phs")
  servers <- list_servers()
  expect_equal(servers$name, c("live", "uat", "phs"))
  expect_equal(servers$url[1], "https://connect.example.org")
  expect_equal(servers$publishing, c(TRUE, FALSE, TRUE))
  expect_equal(servers$credential, c(FALSE, FALSE, FALSE))
  expect_false(any(grepl("key|secret", readLines(path), ignore.case = TRUE)))
})

test_that("add_server refuses bad names, missing values and repeats", {
  local_servers()
  expect_error(add_server("Live", "connect", url = "https://x.org"), class = "phsdeploy_bad_argument")
  expect_error(add_server("live", "connect"), class = "phsdeploy_bad_argument")
  expect_error(add_server("live", "connect", url = "x.org"), class = "phsdeploy_bad_argument")
  expect_error(add_server("phs", "cloud"), class = "phsdeploy_bad_argument")
  add_server("live", "connect", url = "https://x.org")
  expect_error(add_server("live", "connect", url = "https://y.org"), class = "phsdeploy_server_exists")
  add_server("live", "connect", url = "https://y.org", overwrite = TRUE)
  expect_equal(list_servers()$url, "https://y.org")
})

test_that("only one default per product", {
  local_servers()
  add_server("a", "connect", url = "https://a.org", default = TRUE)
  add_server("b", "connect", url = "https://b.org", default = TRUE)
  add_server("c", "cloud", account = "c", default = TRUE)
  servers <- list_servers()
  expect_equal(servers$default, c(FALSE, TRUE, TRUE))
  expect_equal(default_server_name("connect", servers_path()), "b")
})

test_that("the first environment variables are servers named int, cld and sio", {
  local_servers(c(
    PHSDEPLOY_INT_URL = "https://int.example.org", PHSDEPLOY_INT_KEY = "k",
    PHSDEPLOY_CLD_ACCOUNT = "phs", PHSDEPLOY_CLD_CLIENT_ID = "i", PHSDEPLOY_CLD_CLIENT_SECRET = "s"
  ))
  servers <- list_servers()
  expect_equal(servers$name, c("int", "cld"))
  expect_equal(servers$product, c("connect", "cloud"))
  expect_equal(servers$default, c(TRUE, TRUE))
  expect_equal(servers$source, c("environment", "environment"))
  expect_true(all(servers$credential))
  config <- server_config("int")
  expect_equal(config$int$url, "https://int.example.org")
  expect_equal(config$int$key, "k")
})

test_that("a server can be defined by environment variables alone", {
  local_servers(c(PHSDEPLOY_UAT_PRODUCT = "connect", PHSDEPLOY_UAT_URL = "https://uat.example.org", PHSDEPLOY_UAT_KEY = "u"))
  expect_equal(server_config("uat")$int$key, "u")
})

test_that("environment variables win over the file", {
  local_servers(c(PHSDEPLOY_LIVE_URL = "https://moved.example.org"))
  add_server("live", "connect", url = "https://connect.example.org")
  expect_equal(list_servers()$url, "https://moved.example.org")
})

test_that("a saved default wins over a legacy server", {
  local_servers(c(PHSDEPLOY_INT_URL = "https://int.example.org"))
  add_server("live", "connect", url = "https://live.example.org", default = TRUE)
  expect_equal(default_server_name("connect", servers_path()), "live")
})

test_that("server_config names every missing credential", {
  local_servers()
  add_server("phs", "cloud", account = "phs")
  err <- expect_error(server_config("phs"), class = "phsdeploy_config_error")
  expect_match(conditionMessage(err), "PHSDEPLOY_PHS_CLIENT_ID")
  expect_match(conditionMessage(err), "PHSDEPLOY_PHS_CLIENT_SECRET")
  expect_error(server_config("nope"), class = "phsdeploy_unknown_server")
})

test_that("set_credential writes .Renviron and the session", {
  local_servers()
  renviron <- withr::local_tempfile()
  writeLines(c("OTHER=1", "PHSDEPLOY_UAT_KEY=old"), renviron)
  add_server("uat", "connect", url = "https://uat.example.org", publishing = FALSE)
  expect_equal(set_credential("uat", key = "new", renviron = renviron), "renviron")
  expect_equal(readLines(renviron), c("OTHER=1", "PHSDEPLOY_UAT_KEY=\"new\""))
  expect_equal(Sys.getenv("PHSDEPLOY_UAT_KEY"), "new")
  expect_true(list_servers()$credential)
  expect_error(set_credential("uat", token = "x", renviron = renviron), class = "phsdeploy_bad_argument")
  expect_error(set_credential("uat", store = "keyring", key = "x"), class = "phsdeploy_no_keyring")
})

test_that("remove_server forgets a server", {
  local_servers()
  add_server("uat", "connect", url = "https://uat.example.org")
  expect_true(remove_server("uat"))
  expect_false(remove_server("uat"))
  expect_equal(nrow(list_servers()), 0L)
})

test_that("phsdeploy_config falls back to the default registered server", {
  local_servers(c(PHSDEPLOY_LIVE_KEY = "lk"))
  add_server("live", "connect", url = "https://live.example.org", default = TRUE)
  config <- phsdeploy_config("int")
  expect_equal(config$int$url, "https://live.example.org")
  expect_equal(config$int$key, "lk")
})

test_that("phsdeploy_config still reads the variables when they are set", {
  local_servers(c(PHSDEPLOY_INT_URL = "https://int.example.org", PHSDEPLOY_INT_KEY = "k", PHSDEPLOY_LIVE_KEY = "lk"))
  add_server("live", "connect", url = "https://live.example.org", default = TRUE)
  expect_equal(phsdeploy_config("int")$int$url, "https://int.example.org")
})

test_that("phsdeploy_config names the variables when nothing is set up", {
  local_servers()
  expect_error(phsdeploy_config("int"), "PHSDEPLOY_INT_URL", class = "phsdeploy_config_error")
})
