#' Read the configuration from environment variables
#'
#' Reads the settings needed from environment variables (normally set in
#' `.Renviron`) and returns them as one object. Every missing or invalid
#' variable is reported in one error, so they can all be fixed at once.
#'
#' When none of a part's variables are set, its product's default server
#' from [add_server()] is used instead, with its credential from
#' [set_credential()]. See [list_servers()].
#'
#' Variables read:
#' * The PHS Connect internal server (`needs = "int"`):
#'   * `PHSDEPLOY_INT_URL`: the server URL
#'   * `PHSDEPLOY_INT_KEY`: an API key
#' * Posit Connect Cloud (`needs = "cld"`):
#'   * `PHSDEPLOY_CLD_ACCOUNT`: the Connect Cloud account name
#'   * `PHSDEPLOY_CLD_CLIENT_ID`: the client ID of a credential with access to
#'     that account
#'   * `PHSDEPLOY_CLD_CLIENT_SECRET`: that credential's client secret
#' * shinyapps.io (`needs = "sio"`), read only:
#'   * `PHSDEPLOY_SIO_ACCOUNT`: the shinyapps.io account name
#'   * `PHSDEPLOY_SIO_TOKEN`: a token for that account
#'   * `PHSDEPLOY_SIO_SECRET`: that token's secret
#'
#' Printing the result never shows a key, token or secret.
#'
#' @param needs Which settings to read: any of `"int"` (internal Connect),
#'   `"cld"` (Connect Cloud) and `"sio"` (shinyapps.io). By default `"int"`
#'   and `"cld"`.
#'
#' @return An object of class `phsdeploy_config`: a list with any of `int`
#'   (`url`, `key`), `cld` (`account`, `client_id`, `client_secret`) and `sio`
#'   (`account`, `token`, `secret`).
#'
#'   If anything is missing or invalid, an error of class
#'   `phsdeploy_config_error` is raised, with `missing` and `invalid` fields
#'   naming the variables.
#'
#' @export
#' @examples
#' \dontrun{
#' server_config <- phsdeploy_config("int")
#' server_config
#' }
phsdeploy_config <- function(needs = c("int", "cld")) {
  needs <- rlang::arg_match(needs, c("int", "cld", "sio"), multiple = TRUE)
  registered <- config_from_default_servers(needs)
  if (!is.null(registered)) {
    return(registered)
  }

  missing <- character()
  invalid <- character()
  int <- NULL
  cld <- NULL
  sio <- NULL

  if ("int" %in% needs) {
    url <- config_value("PHSDEPLOY_INT_URL", url = TRUE)
    key <- config_value("PHSDEPLOY_INT_KEY")
    if (is.null(url)) missing <- c(missing, "PHSDEPLOY_INT_URL")
    if (is.null(key)) missing <- c(missing, "PHSDEPLOY_INT_KEY")
    if (!is.null(url) && !grepl("^https?://", url)) {
      invalid <- c(invalid, "PHSDEPLOY_INT_URL")
    }
    int <- list(url = url, key = key)
  }

  if ("cld" %in% needs) {
    account <- config_value("PHSDEPLOY_CLD_ACCOUNT")
    client_id <- config_value("PHSDEPLOY_CLD_CLIENT_ID")
    client_secret <- config_value("PHSDEPLOY_CLD_CLIENT_SECRET")
    if (is.null(account)) missing <- c(missing, "PHSDEPLOY_CLD_ACCOUNT")
    if (is.null(client_id)) missing <- c(missing, "PHSDEPLOY_CLD_CLIENT_ID")
    if (is.null(client_secret)) missing <- c(missing, "PHSDEPLOY_CLD_CLIENT_SECRET")
    cld <- list(account = account, client_id = client_id, client_secret = client_secret)
  }

  if ("sio" %in% needs) {
    account <- config_value("PHSDEPLOY_SIO_ACCOUNT")
    token <- config_value("PHSDEPLOY_SIO_TOKEN")
    secret <- config_value("PHSDEPLOY_SIO_SECRET")
    if (is.null(account)) missing <- c(missing, "PHSDEPLOY_SIO_ACCOUNT")
    if (is.null(token)) missing <- c(missing, "PHSDEPLOY_SIO_TOKEN")
    if (is.null(secret)) missing <- c(missing, "PHSDEPLOY_SIO_SECRET")
    sio <- list(account = account, token = token, secret = secret)
  }

  if (length(missing) || length(invalid)) {
    abort_config(missing, invalid)
  }

  new_phsdeploy_config(int = int, cld = cld, sio = sio)
}

#' A configuration from each part's default server
#'
#' Used when none of a part's environment variables (`PHSDEPLOY_INT_*`,
#' `PHSDEPLOY_CLD_*`, `PHSDEPLOY_SIO_*`) are set and a default server of that
#' product has been registered with [add_server()]. If any part has neither,
#' the variables are read as before, so the error names them.
#'
#' @param needs The parts needed.
#' @return A `phsdeploy_config`, or `NULL`.
#' @noRd
config_from_default_servers <- function(needs) {
  products <- c(int = "connect", cld = "cloud", sio = "shinyapps")
  path <- servers_path()
  parts <- list()
  for (part in needs) {
    env <- Sys.getenv()
    set <- env[grepl(paste0("^PHSDEPLOY_", toupper(part), "_"), names(env))]
    if (any(nzchar(set))) {
      return(NULL)
    }
    name <- tryCatch(default_server_name(products[[part]], path), phsdeploy_unknown_server = function(e) NULL)
    if (is.null(name)) {
      return(NULL)
    }
    parts[[part]] <- server_config(name, path)[[part]]
  }
  new_phsdeploy_config(int = parts$int, cld = parts$cld, sio = parts$sio)
}

#' Build a configuration from values
#'
#' The same settings as [phsdeploy_config()], given as values instead of read
#' from environment variables. Use these when a credential comes from
#' somewhere else, such as an app's own store of each user's credential.
#' Values are cleaned in the same way: surrounding spaces and quotes are
#' removed, and a trailing `/` from the URL.
#'
#' Printing the result never shows the key or the client secret.
#'
#' @param url The internal Connect server's URL.
#' @param key An API key for that server.
#' @param account The Connect Cloud account name, or for
#'   `phsdeploy_sio_config()` the shinyapps.io account name.
#' @param client_id,client_secret A Connect Cloud credential with access to
#'   that account.
#' @param token,secret A shinyapps.io token for that account, and its secret.
#'
#' @return An object of class `phsdeploy_config`, with an `int` part from
#'   `phsdeploy_int_config()`, a `cld` part from `phsdeploy_cld_config()` or
#'   an `sio` part from `phsdeploy_sio_config()`.
#'
#'   If a value is missing or invalid, an error of class
#'   `phsdeploy_config_error`, with `missing` and `invalid` fields naming the
#'   arguments.
#'
#' @export
#' @examples
#' \dontrun{
#' config <- phsdeploy_cld_config("phs", client_id, client_secret)
#' cld <- phs_connect_cld(config)
#' }
phsdeploy_cld_config <- function(account, client_id, client_secret) {
  values <- list(
    account = config_arg(account),
    client_id = config_arg(client_id),
    client_secret = config_arg(client_secret)
  )
  missing <- names(values)[vapply(values, is.null, logical(1))]
  if (length(missing)) abort_config_args(missing, character())
  new_phsdeploy_config(cld = values)
}

#' @rdname phsdeploy_cld_config
#' @export
phsdeploy_int_config <- function(url, key) {
  values <- list(url = config_arg(url, url = TRUE), key = config_arg(key))
  missing <- names(values)[vapply(values, is.null, logical(1))]
  invalid <- if (!is.null(values$url) && !grepl("^https?://", values$url)) "url" else character()
  if (length(missing) || length(invalid)) abort_config_args(missing, invalid)
  new_phsdeploy_config(int = values)
}

#' @rdname phsdeploy_cld_config
#' @export
phsdeploy_sio_config <- function(account, token, secret) {
  values <- list(account = config_arg(account), token = config_arg(token), secret = config_arg(secret))
  missing <- names(values)[vapply(values, is.null, logical(1))]
  if (length(missing)) abort_config_args(missing, character())
  new_phsdeploy_config(sio = values)
}

#' Clean a config value given as an argument
#'
#' @param x The value.
#' @param url `TRUE` if the value is a URL.
#' @return The cleaned value, or `NULL` if it isn't one non-empty string.
#' @noRd
config_arg <- function(x, url = FALSE) {
  if (!rlang::is_string(x)) {
    return(NULL)
  }
  value <- clean_value(x, url)
  if (nzchar(value)) value
}

#' Raise a config error for values given as arguments
#'
#' @param missing Names of the missing arguments.
#' @param invalid Names of the invalid arguments.
#' @param call The environment of the calling function, shown in the error.
#' @return Does not return, raises an error of class `phsdeploy_config_error`.
#' @noRd
abort_config_args <- function(missing, invalid, call = rlang::caller_env()) {
  cli::cli_abort(
    c(
      "The phsdeploy configuration is incomplete.",
      if (length(missing)) c("x" = "Missing or empty: {.arg {missing}}."),
      if (length(invalid)) c("x" = "{.arg {invalid}} must start with {.code http://} or {.code https://}.")
    ),
    class = c("phsdeploy_config_error", "phsdeploy_error"),
    missing = missing,
    invalid = invalid,
    call = call
  )
}

#' Internal constructor for `phsdeploy_config` objects
#'
#' A `phsdeploy_config` is a plain list with a class attribute. Only the parts
#' that are supplied are present.
#'
#' @param int `NULL` or `list(url, key)`.
#' @param cld `NULL` or `list(account, client_id, client_secret)`.
#' @param sio `NULL` or `list(account, token, secret)`.
#' @return An object of class `phsdeploy_config`.
#' @noRd
new_phsdeploy_config <- function(int = NULL, cld = NULL, sio = NULL) {
  structure(
    c(
      if (!is.null(int)) list(int = int),
      if (!is.null(cld)) list(cld = cld),
      if (!is.null(sio)) list(sio = sio)
    ),
    class = "phsdeploy_config"
  )
}

#' Check a configuration has the part a connection needs
#'
#' @param config The value to check.
#' @param part `"int"`, `"cld"` or `"sio"`.
#' @param call The environment of the calling function, shown in the error.
#' @return `config`, invisibly. Otherwise an error of class
#'   `phsdeploy_config_error`.
#' @noRd
check_config_part <- function(config, part, call = rlang::caller_env()) {
  if (!inherits(config, "phsdeploy_config") || is.null(config[[part]])) {
    cli::cli_abort(
      "{.arg config} must be a {.cls phsdeploy_config} with a {.field {part}} part.",
      class = c("phsdeploy_config_error", "phsdeploy_error"),
      call = call
    )
  }
  invisible(config)
}

#' Read an environment variable as a config value
#'
#' @param name The environment variable's name.
#' @param url `TRUE` if the value is a URL, so a trailing `/` is removed.
#' @return The cleaned value, or `NULL` if the variable is unset or empty.
#' @noRd
config_value <- function(name, url = FALSE) {
  value <- clean_value(Sys.getenv(name, unset = ""), url)
  if (nzchar(value)) value
}

#' Clean a config value
#'
#' Trims whitespace and strips one pair of surrounding quotes, which are easy
#' to add by mistake in `.Renviron`. A trailing `/` is only stripped from URLs
#' (`url = TRUE`), never from keys or secrets, where it could be part of the
#' value.
#'
#' @param x The text to clean.
#' @param url `TRUE` if the value is a URL.
#' @return The cleaned text.
#' @noRd
clean_value <- function(x, url = FALSE) {
  x <- trimws(x)
  x <- sub("^([\"'])(.*)\\1$", "\\2", x)
  x <- trimws(x)
  if (url) x <- sub("/+$", "", x)
  x
}

#' Raise a config error
#'
#' Lists every missing and invalid variable in one message.
#'
#' @param missing Names of the missing variables.
#' @param invalid Names of the URL variables that don't start with `http://` or
#'   `https://`.
#' @return Does not return, raises an error of class `phsdeploy_config_error`.
#' @noRd
abort_config <- function(missing, invalid) {
  bullets <- c(
    if (length(missing)) {
      c("x" = "Missing environment variable{?s}: {.envvar {missing}}.")
    },
    if (length(invalid)) {
      c("x" = "{.envvar {invalid}} must start with {.code http://} or {.code https://}.")
    },
    "i" = "Set them in your {.file .Renviron} and restart R."
  )
  cli::cli_abort(
    c("The phsdeploy configuration is incomplete.", bullets),
    class = c("phsdeploy_config_error", "phsdeploy_error"),
    missing = missing,
    invalid = invalid
  )
}

#' Format a configuration for printing
#'
#' Shows which settings are present, redacting any key, token and secret,
#' ensuring a printed configuration is safe to share.
#'
#' @param x A `phsdeploy_config`.
#' @param ... Not used.
#' @return A character vector, one element per line.
#' @noRd
#' @export
format.phsdeploy_config <- function(x, ...) {
  c(
    "<phsdeploy_config>",
    if (!is.null(x$int)) {
      c("  int:", paste0("    url: ", x$int$url), "    key: <hidden>")
    },
    if (!is.null(x$cld)) {
      c(
        "  cld:",
        paste0("    account: ", x$cld$account),
        paste0("    client_id: ", x$cld$client_id),
        "    client_secret: <hidden>"
      )
    },
    if (!is.null(x$sio)) {
      c("  sio:", paste0("    account: ", x$sio$account), "    token: <hidden>", "    secret: <hidden>")
    }
  )
}

#' Print a configuration
#'
#' @param x A `phsdeploy_config`.
#' @param ... Passed to `format()`.
#' @return `x`, invisibly.
#' @noRd
#' @export
print.phsdeploy_config <- function(x, ...) {
  cat(format(x, ...), sep = "\n")
  invisible(x)
}
