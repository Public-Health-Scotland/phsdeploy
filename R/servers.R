#' Servers and accounts
#'
#' phsdeploy works with three Posit products: Posit Connect (`"connect"`),
#' Posit Connect Cloud (`"cloud"`) and shinyapps.io (`"shinyapps"`). Each
#' server or account is registered once under a name you choose, such as
#' `"live"` or `"uat"`, so you can have several of each.
#'
#' A server's settings that aren't secret (its product, URL or account, and
#' whether it's the default or a publishing target) are kept in a YAML file.
#' Its credentials are kept apart, in environment variables or the system
#' keyring, and are found by name:
#'
#' | Product | Settings | Credentials |
#' | --- | --- | --- |
#' | connect | `url` | `key` |
#' | cloud | `account` | `client_id`, `client_secret` |
#' | shinyapps | `account` | `token`, `secret` |
#'
#' Each value can also come from an environment variable named
#' `PHSDEPLOY_<NAME>_<FIELD>`, such as `PHSDEPLOY_UAT_URL` or
#' `PHSDEPLOY_UAT_KEY`, which wins over the file and the keyring. A server can
#' be defined by environment variables alone, with `PHSDEPLOY_<NAME>_PRODUCT`.
#' The variables phsdeploy has always read fit this pattern:
#' `PHSDEPLOY_INT_*` is a Connect server named `int`, `PHSDEPLOY_CLD_*` a
#' Connect Cloud account named `cld`, and `PHSDEPLOY_SIO_*` a shinyapps.io
#' account named `sio`.
#'
#' @name servers
#' @noRd
NULL

#' The products phsdeploy works with, and the fields each needs
#'
#' @format A list, one element per product, with `settings` and `secrets`.
#' @noRd
server_products <- list(
  connect = list(settings = "url", secrets = "key"),
  cloud = list(settings = "account", secrets = c("client_id", "client_secret")),
  shinyapps = list(settings = "account", secrets = c("token", "secret"))
)

#' Server names that imply a product, from phsdeploy's first variables
#'
#' @format A named character vector.
#' @noRd
legacy_servers <- c(int = "connect", cld = "cloud", sio = "shinyapps")

#' Where the server settings file is
#'
#' `PHSDEPLOY_SERVERS` can name another file, such as one kept with a project
#' or shared by a team. It holds no secrets.
#'
#' @return A file path. The file may not exist yet.
#' @export
#' @examples
#' servers_path()
servers_path <- function() {
  path <- Sys.getenv("PHSDEPLOY_SERVERS", unset = "")
  if (nzchar(path)) path else file.path(tools::R_user_dir("phsdeploy", "config"), "servers.yml")
}

# Registering ------------------------------------------------------------------

#' Register a server or account
#'
#' Saves a Posit Connect server, Connect Cloud account or shinyapps.io account
#' under a name, so other functions can use it by that name. Nothing secret is
#' saved here: add the credential with [set_credential()].
#'
#' @param name A short name you choose: lower case letters, digits and `_`,
#'   starting with a letter, such as `"live"` or `"uat"`.
#' @param product `"connect"` (Posit Connect), `"cloud"` (Posit Connect Cloud)
#'   or `"shinyapps"` (shinyapps.io).
#' @param url For Connect, the server's address.
#' @param account For Connect Cloud and shinyapps.io, the account name.
#' @param default Whether this is the one to use for its product when no
#'   name is given. Making one the default stops any other being it.
#' @param publishing `FALSE` for a server that must never be a target for
#'   publishing, such as a user acceptance testing (UAT) server. Tools built
#'   on phsdeploy, such as the PHS Connect Hub, leave these out of release
#'   routes.
#' @param overwrite Whether to replace a server already saved with that name.
#' @param path The settings file, by default [servers_path()].
#'
#' @return The server's settings, as a list, invisibly. Otherwise an error of
#'   class `phsdeploy_bad_argument`, or `phsdeploy_server_exists`.
#' @seealso [set_credential()], [list_servers()], [check_server()].
#' @export
#' @examples
#' \dontrun{
#' add_server("live", "connect", url = "https://connect.example.org", default = TRUE)
#' add_server("uat", "connect", url = "https://connect-uat.example.org", publishing = FALSE)
#' add_server("phs", "cloud", account = "phs", default = TRUE)
#' set_credential("live")
#' }
add_server <- function(name, product = c("connect", "cloud", "shinyapps"), url = NULL,
                       account = NULL, default = FALSE, publishing = TRUE,
                       overwrite = FALSE, path = servers_path()) {
  check_server_name(name)
  product <- rlang::arg_match(product)
  check_flag(default, "default")
  check_flag(publishing, "publishing")
  check_flag(overwrite, "overwrite")
  server <- list(product = product)
  if (product == "connect") {
    url <- config_arg(url, url = TRUE)
    if (is.null(url) || !grepl("^https?://", url)) {
      cli::cli_abort(
        "{.arg url} must be the Connect server's address, starting {.val https://}.",
        class = c("phsdeploy_bad_argument", "phsdeploy_error")
      )
    }
    server$url <- url
  } else {
    account <- config_arg(account)
    if (is.null(account)) {
      cli::cli_abort(
        "{.arg account} must be the account's name.",
        class = c("phsdeploy_bad_argument", "phsdeploy_error")
      )
    }
    server$account <- account
  }
  server$default <- default
  server$publishing <- publishing

  saved <- read_servers_file(path)
  if (!is.null(saved[[name]]) && !overwrite) {
    cli::cli_abort(
      c(
        "A server named {.val {name}} is already saved.",
        "i" = "Use {.code overwrite = TRUE} to replace it, or choose another name."
      ),
      class = c("phsdeploy_server_exists", "phsdeploy_error")
    )
  }
  if (default) {
    for (other in names(saved)) {
      if (identical(saved[[other]]$product, product)) saved[[other]]$default <- FALSE
    }
  }
  saved[[name]] <- server
  write_servers_file(saved, path)
  invisible(server)
}

#' Forget a server or account
#'
#' Removes it from the settings file. Its credential is left where it is: if
#' it's in `.Renviron` or the keyring, remove it there too.
#'
#' @inheritParams add_server
#' @return `TRUE` if it was saved, `FALSE` if not, invisibly.
#' @export
#' @examples
#' \dontrun{
#' remove_server("uat")
#' }
remove_server <- function(name, path = servers_path()) {
  check_server_name(name)
  saved <- read_servers_file(path)
  if (is.null(saved[[name]])) {
    return(invisible(FALSE))
  }
  saved[[name]] <- NULL
  write_servers_file(saved, path)
  invisible(TRUE)
}

#' List the servers and accounts phsdeploy knows
#'
#' Both those saved with [add_server()] and those set by environment
#' variables. Credentials are never shown, only whether they were found.
#'
#' @inheritParams add_server
#' @return A data frame with one row per server: `name`, `product`, `url`,
#'   `account`, `default`, `publishing`, `source` (`"file"` or
#'   `"environment"`) and `credential` (`TRUE` when every credential field
#'   was found).
#' @export
#' @examples
#' list_servers()
list_servers <- function(path = servers_path()) {
  servers <- known_servers(path)
  if (!length(servers)) {
    return(data.frame(
      name = character(), product = character(), url = character(), account = character(),
      default = logical(), publishing = logical(), source = character(), credential = logical(),
      stringsAsFactors = FALSE
    ))
  }
  rows <- lapply(names(servers), function(name) {
    s <- servers[[name]]
    secrets <- server_products[[s$product]]$secrets
    found <- vapply(secrets, function(field) !is.null(credential_value(name, field)), logical(1))
    data.frame(
      name = name, product = s$product, url = s$url %||% NA_character_,
      account = s$account %||% NA_character_, default = isTRUE(s$default),
      publishing = !isFALSE(s$publishing), source = s$source, credential = all(found),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

#' Save a server's credential
#'
#' Asks for each credential field that isn't given, without showing what is
#' typed, and saves them where they will be found again:
#'
#' * `"keyring"`: the system keyring, with the keyring package. Best on a
#'   laptop. On Linux, including Workbench, there may be no keyring to use.
#' * `"renviron"`: your `.Renviron` file, as `PHSDEPLOY_<NAME>_<FIELD>` lines.
#'   Works everywhere R does, but the file is plain text, so keep it private.
#' * `"auto"`: the keyring when one can be used, otherwise `.Renviron`.
#'
#' The values are also set for the current R session, so they work at once.
#'
#' @inheritParams add_server
#' @param ... Credential fields given as values instead of asked for, such as
#'   `key = Sys.getenv("MY_KEY")`. For Connect: `key`. For Connect Cloud:
#'   `client_id` and `client_secret`. For shinyapps.io: `token` and `secret`.
#' @param store `"auto"`, `"keyring"` or `"renviron"`.
#' @param renviron The `.Renviron` file to write to, by default the one in
#'   your home folder.
#'
#' @return Where they were saved, `"keyring"` or `"renviron"`, invisibly.
#'   Otherwise an error of class `phsdeploy_unknown_server`,
#'   `phsdeploy_bad_argument`, or `phsdeploy_no_keyring`.
#' @export
#' @examples
#' \dontrun{
#' set_credential("live")
#' set_credential("ci", key = Sys.getenv("CONNECT_API_KEY"), store = "renviron")
#' }
set_credential <- function(name, ..., store = c("auto", "keyring", "renviron"),
                           renviron = file.path(Sys.getenv("HOME"), ".Renviron"),
                           path = servers_path()) {
  server <- find_server(name, path)
  store <- rlang::arg_match(store)
  fields <- server_products[[server$product]]$secrets
  given <- list(...)
  unknown <- setdiff(names(given), fields)
  if (length(unknown) || (length(given) && is.null(names(given)))) {
    cli::cli_abort(
      "A {server$product} credential has {.field {fields}}, not {.field {unknown}}.",
      class = c("phsdeploy_bad_argument", "phsdeploy_error")
    )
  }
  values <- lapply(stats::setNames(fields, fields), function(field) {
    value <- config_arg(given[[field]]) %||% ask_secret(paste0(name, " ", field, ": "))
    if (is.null(value)) {
      cli::cli_abort(
        "No {.field {field}} given for {.val {name}}.",
        class = c("phsdeploy_bad_argument", "phsdeploy_error")
      )
    }
    value
  })
  if (store == "auto") store <- if (keyring_usable()) "keyring" else "renviron"
  if (store == "keyring") {
    if (!keyring_usable()) {
      cli::cli_abort(
        c("There's no keyring to use here.", "i" = "Use {.code store = \"renviron\"} instead."),
        class = c("phsdeploy_no_keyring", "phsdeploy_error")
      )
    }
    for (field in fields) {
      keyring::key_set_with_value("phsdeploy", username = paste0(name, ":", field), password = values[[field]])
    }
  } else {
    lines <- stats::setNames(unlist(values), env_names(name, fields))
    write_renviron(lines, renviron)
  }
  do.call(Sys.setenv, as.list(stats::setNames(unlist(values), env_names(name, fields))))
  invisible(store)
}

#' Check a server or account can be reached with its credential
#'
#' Connects and asks who the credential belongs to. Read only.
#'
#' @inheritParams add_server
#' @return A list with `name`, `product` and `who` (the user or account the
#'   credential belongs to), invisibly, after a message saying so. Otherwise
#'   the error from connecting, such as `phsdeploy_config_error` for a missing
#'   credential.
#' @export
#' @examples
#' \dontrun{
#' check_server("uat")
#' }
check_server <- function(name = NULL, product = c("connect", "cloud", "shinyapps"), path = servers_path()) {
  product <- rlang::arg_match(product)
  name <- name %||% default_server_name(product, path)
  server <- find_server(name, path)
  config <- server_config(name, path)
  who <- switch(server$product,
    connect = connect_me(phs_connect_int(config))$username,
    cloud = {
      me <- cloud_me(phs_connect_cld(config))
      me$email %||% me$display_name
    },
    shinyapps = {
      sio_list_records(config$sio)
      config$sio$account
    }
  )
  cli::cli_inform(c("v" = "{.val {name}} ({server$product}) works, as {.val {who}}."))
  invisible(list(name = name, product = server$product, who = who))
}

#' A configuration for a named server or account
#'
#' Builds the configuration the connecting functions take, from a server
#' registered with [add_server()] or set by environment variables, and its
#' credential.
#'
#' @inheritParams add_server
#' @return A `phsdeploy_config`, as from [phsdeploy_int_config()],
#'   [phsdeploy_cld_config()] or [phsdeploy_sio_config()]. Otherwise an error
#'   of class `phsdeploy_unknown_server` or `phsdeploy_config_error`, naming
#'   every missing value.
#' @export
#' @examples
#' \dontrun{
#' client <- phs_connect_int(server_config("uat"))
#' cld <- phs_connect_cld(server_config("phs"))
#' }
server_config <- function(name, path = servers_path()) {
  server <- find_server(name, path)
  fields <- server_products[[server$product]]$secrets
  values <- lapply(stats::setNames(fields, fields), function(field) credential_value(name, field))
  missing <- env_names(name, fields)[vapply(values, is.null, logical(1))]
  if (length(missing)) abort_config(missing, character())
  switch(server$product,
    connect = phsdeploy_int_config(server$url, values$key),
    cloud = phsdeploy_cld_config(server$account, values$client_id, values$client_secret),
    shinyapps = phsdeploy_sio_config(server$account, values$token, values$secret)
  )
}

# Finding servers --------------------------------------------------------------

#' Every server known, from the file and the environment
#'
#' An environment variable wins over the file for any value.
#'
#' @param path The settings file.
#' @return A named list of servers, each a list with `product`, `url` or
#'   `account`, `default`, `publishing` and `source`.
#' @noRd
known_servers <- function(path) {
  saved <- read_servers_file(path)
  for (name in names(saved)) saved[[name]]$source <- "file"
  env <- Sys.getenv()
  env_named <- unique(c(
    sub("^PHSDEPLOY_(.+)_PRODUCT$", "\\1", grep("^PHSDEPLOY_.+_PRODUCT$", names(env), value = TRUE)),
    toupper(names(legacy_servers)),
    toupper(names(saved))
  ))
  for (upper in env_named) {
    name <- tolower(upper)
    if (!grepl(server_name_pattern, name)) next
    product <- config_value(paste0("PHSDEPLOY_", upper, "_PRODUCT")) %||%
      saved[[name]]$product %||% unname(legacy_servers[name])
    if (is.null(product) || !product %in% names(server_products)) next
    setting <- server_products[[product]]$settings
    value <- config_value(paste0("PHSDEPLOY_", upper, "_", toupper(setting)), url = setting == "url")
    if (is.null(value) && is.null(saved[[name]])) next
    server <- saved[[name]] %||% list(product = product, default = FALSE, publishing = TRUE, source = "environment")
    server$product <- product
    if (!is.null(value)) server[[setting]] <- value
    saved[[name]] <- server
  }
  # A legacy server is its product's default when nothing else is.
  for (name in intersect(names(legacy_servers), names(saved))) {
    product <- saved[[name]]$product
    others <- Filter(function(s) identical(s$product, product) && isTRUE(s$default), saved)
    if (!length(others)) saved[[name]]$default <- TRUE
  }
  saved
}

#' One known server, or an error
#'
#' @param name The server's name.
#' @param path The settings file.
#' @return The server's settings. Otherwise an error of class
#'   `phsdeploy_unknown_server`.
#' @noRd
find_server <- function(name, path, call = rlang::caller_env()) {
  check_server_name(name, call = call)
  server <- known_servers(path)[[name]]
  if (is.null(server)) {
    cli::cli_abort(
      c(
        "No server or account named {.val {name}}.",
        "i" = "Add it with {.fn add_server}, or see what there is with {.fn list_servers}."
      ),
      class = c("phsdeploy_unknown_server", "phsdeploy_error"),
      call = call
    )
  }
  server
}

#' The name of a product's default server
#'
#' @param product A product name.
#' @param path The settings file.
#' @return A name. Otherwise an error of class `phsdeploy_unknown_server`.
#' @noRd
default_server_name <- function(product, path, call = rlang::caller_env()) {
  servers <- known_servers(path)
  defaults <- names(Filter(function(s) identical(s$product, product) && isTRUE(s$default), servers))
  if (!length(defaults)) {
    cli::cli_abort(
      c(
        "There's no default {product} server.",
        "i" = "Give a name, or add one with {.code add_server(..., default = TRUE)}."
      ),
      class = c("phsdeploy_unknown_server", "phsdeploy_error"),
      call = call
    )
  }
  defaults[[1]]
}

#' A credential field's value
#'
#' From the environment variable first, then the keyring.
#'
#' @param name The server's name.
#' @param field The field.
#' @return The value, or `NULL`.
#' @noRd
credential_value <- function(name, field) {
  value <- config_value(env_names(name, field))
  if (!is.null(value)) {
    return(value)
  }
  if (!keyring_usable()) {
    return(NULL)
  }
  value <- tryCatch(
    keyring::key_get("phsdeploy", username = paste0(name, ":", field)),
    error = function(e) NULL
  )
  config_arg(value)
}

#' Environment variable names for a server's fields
#'
#' @param name The server's name.
#' @param fields Field names.
#' @return Names such as `PHSDEPLOY_UAT_KEY`.
#' @noRd
env_names <- function(name, fields) {
  paste0("PHSDEPLOY_", toupper(name), "_", toupper(fields))
}

#' Whether the keyring package can be used here
#'
#' @return `TRUE` or `FALSE`.
#' @noRd
keyring_usable <- function() {
  if (!requireNamespace("keyring", quietly = TRUE)) {
    return(FALSE)
  }
  isTRUE(tryCatch(keyring::has_keyring_support(), error = function(e) FALSE)) &&
    !inherits(tryCatch(keyring::default_backend(), error = function(e) NULL), "backend_env")
}

#' Ask for a secret without showing it
#'
#' @param prompt The question.
#' @return The answer, cleaned, or `NULL` when nothing was given or the
#'   session isn't interactive.
#' @noRd
ask_secret <- function(prompt) {
  if (!rlang::is_interactive()) {
    return(NULL)
  }
  value <- if (requireNamespace("askpass", quietly = TRUE)) askpass::askpass(prompt) else readline(prompt)
  config_arg(value)
}

# The settings file ------------------------------------------------------------

#' Read the server settings file
#'
#' @param path The file.
#' @return A named list of servers, empty when there is no file.
#' @noRd
read_servers_file <- function(path) {
  if (!file.exists(path)) {
    return(list())
  }
  data <- tryCatch(yaml::read_yaml(path), error = function(e) e)
  if (inherits(data, "error") || !(is.null(data) || is.list(data))) {
    cli::cli_abort(
      "The server settings file {.file {path}} can't be read as YAML.",
      class = c("phsdeploy_config_error", "phsdeploy_error")
    )
  }
  servers <- data$servers %||% list()
  servers[vapply(names(servers), function(n) grepl(server_name_pattern, n), logical(1))]
}

#' Write the server settings file
#'
#' @param servers A named list of servers.
#' @param path The file.
#' @return `path`, invisibly.
#' @noRd
write_servers_file <- function(servers, path) {
  fs::dir_create(dirname(path))
  servers <- lapply(servers, function(s) {
    s$source <- NULL
    s
  })
  yaml::write_yaml(list(servers = servers), path)
  invisible(path)
}

#' Set lines in an `.Renviron` file
#'
#' Replaces a variable's line where it's already set, otherwise adds it.
#' A new file is made readable by its owner only.
#'
#' @param values A named character vector, variable = value.
#' @param path The file.
#' @return `path`, invisibly.
#' @noRd
write_renviron <- function(values, path) {
  existed <- file.exists(path)
  lines <- if (existed) readLines(path, warn = FALSE) else character()
  for (var in names(values)) {
    line <- paste0(var, "=\"", gsub("\"", "\\\\\"", values[[var]]), "\"")
    at <- grep(paste0("^\\s*", var, "\\s*="), lines)
    if (length(at)) {
      lines[at[[1]]] <- line
      if (length(at) > 1) lines <- lines[-at[-1]]
    } else {
      lines <- c(lines, line)
    }
  }
  writeLines(lines, path)
  if (!existed) Sys.chmod(path, mode = "0600")
  invisible(path)
}

# Checks -----------------------------------------------------------------------

#' Pattern for a server's name
#'
#' @format A single regular expression string.
#' @noRd
server_name_pattern <- "^[a-z][a-z0-9_]{0,31}$"

#' Check a server's name
#'
#' @param name The value to check.
#' @param call The environment of the calling function, shown in the error.
#' @return `name`, invisibly. Otherwise an error of class
#'   `phsdeploy_bad_argument`.
#' @noRd
check_server_name <- function(name, call = rlang::caller_env()) {
  if (!rlang::is_string(name) || !grepl(server_name_pattern, name)) {
    cli::cli_abort(
      "{.arg name} must be lower case letters, digits and {.val _}, starting with a letter, up to 32 characters.",
      class = c("phsdeploy_bad_argument", "phsdeploy_error"),
      call = call
    )
  }
  invisible(name)
}

#' Check a single `TRUE` or `FALSE`
#'
#' @param x The value to check.
#' @param arg The argument's name.
#' @param call The environment of the calling function, shown in the error.
#' @return `x`, invisibly.
#' @noRd
check_flag <- function(x, arg, call = rlang::caller_env()) {
  if (!rlang::is_bool(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be {.code TRUE} or {.code FALSE}.",
      class = c("phsdeploy_bad_argument", "phsdeploy_error"),
      call = call
    )
  }
  invisible(x)
}
