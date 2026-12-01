#' List the apps on the shinyapps.io account
#'
#' Read only. shinyapps.io is closing, and its apps are moving to Connect
#' Cloud, so phsdeploy only lists them, to help decide what moves and what is
#' archived. Nothing on shinyapps.io is ever changed.
#'
#' shinyapps.io signs each request with the token's secret, which rsconnect
#' does for registered accounts. So, like [deploy_bundle()], this registers
#' the account with rsconnect in a temporary folder that is removed when it
#' returns, and nothing lasting is written. That changes environment
#' variables for the whole R process while it runs.
#'
#' @param config A `phsdeploy_config` with an `sio` part, by default read from
#'   the environment with `phsdeploy_config("sio")`, or built with
#'   [phsdeploy_sio_config()].
#'
#' @return A data frame with one row per app: `id`, `name`, `url`, `status`
#'   (such as `"running"`, `"sleeping"` or `"archived"`), `created` and
#'   `updated` (both `POSIXct`, in UTC).
#'
#'   Otherwise an error of class `phsdeploy_sio_error`, also of class
#'   `phsdeploy_sio_unreachable` when the network failed twice rather than
#'   the token being refused.
#' @export
#' @examples
#' \dontrun{
#' apps <- sio_list_apps()
#' apps[apps$status != "archived", ]
#' }
sio_list_apps <- function(config = phsdeploy_config("sio")) {
  check_config_part(config, "sio")
  sio <- config$sio
  local_rsconnect_config()
  check_rsconnect_config_temporary()
  local_rsconnect_http()

  apps <- sio_attempt(sio)
  if (is_network_failure(apps)) {
    Sys.sleep(2)
    apps <- sio_attempt(sio)
  }
  if (inherits(apps, "error")) {
    network <- is_network_failure(apps)
    cli::cli_abort(
      c(
        if (network) {
          "Could not reach shinyapps.io, even after a retry."
        } else {
          "shinyapps.io refused the request."
        },
        "x" = "{squish_scrub(conditionMessage(apps), c(sio$token, sio$secret))}",
        "i" = if (!network) "Check the shinyapps.io account, token and secret."
      ),
      class = c(if (network) "phsdeploy_sio_unreachable", "phsdeploy_sio_error", "phsdeploy_error")
    )
  }
  sio_apps_frame(apps)
}

#' Register the shinyapps.io account and list its apps, once
#'
#' Expects rsconnect's folders to be temporary already.
#'
#' @param sio The `sio` part of a `phsdeploy_config`.
#' @return The data frame from `rsconnect::applications()`, or the error
#'   rsconnect raised.
#' @noRd
sio_attempt <- function(sio) {
  tryCatch(
    {
      suppressMessages(rsconnect::setAccountInfo(
        name = sio$account, token = sio$token, secret = sio$secret, server = "shinyapps.io"
      ))
      rsconnect::applications(account = sio$account, server = "shinyapps.io")
    },
    error = function(e) e
  )
}

#' Tidy rsconnect's list of shinyapps.io apps
#'
#' @param apps The data frame from `rsconnect::applications()`.
#' @return A data frame with `id`, `name`, `url`, `status`, `created` and
#'   `updated`.
#' @noRd
sio_apps_frame <- function(apps) {
  as_time <- function(x) {
    as.POSIXct(substr(as.character(x), 1, 19), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
  }
  column <- function(name) if (name %in% names(apps)) apps[[name]] else rep(NA, nrow(apps))
  data.frame(
    id = as.character(column("id")),
    name = as.character(column("name")),
    url = as.character(column("url")),
    status = as.character(column("status")),
    created = as_time(column("created_time")),
    updated = as_time(column("updated_time")),
    stringsAsFactors = FALSE
  )
}

# Sizes ------------------------------------------------------------------------

#' Size shinyapps.io apps, for `app_sizes()`
#'
#' shinyapps.io doesn't report sizes, but it gives a short-lived download link
#' for each app's active bundle. This asks each link for only the last 4
#' bytes. The reply states the file's total size, which is the compressed
#' size, and those 4 bytes are where gzip records the size of what it
#' compressed, which is the unpacked size. Nothing else is downloaded.
#'
#' @param config A `phsdeploy_config` with an `sio` part.
#' @param apps App ids or names, or `NULL` for every app.
#' @param max_active How many requests to run at once.
#' @param call The environment to report a bad `apps` from.
#' @return A list with `sizes`, a frame from `new_size_frame()`, and
#'   `on_server`, the number of apps on the account.
#' @noRd
sio_sizes <- function(config, apps, max_active, call) {
  check_config_part(config, "sio")
  sio <- config$sio
  records <- sio_list_records(sio)
  field <- function(name) vapply(records, function(x) flat_chr(x[[name]]), character(1))
  on_server <- length(records)
  records <- records[match_apps(apps, field("id"), field("name"), call)]
  sizes <- new_size_frame("sio", field("id"), field("name"), field("status"))
  deployment <- field("deployment_id")
  sizes$problem[is.na(deployment)] <- "Never deployed."
  cli::cli_progress_step("Finding the active bundles of {sum(!is.na(deployment))} app{?s}")

  # The active bundle of each deployed app.
  rows <- which(!is.na(deployment))
  resps <- sio_perform(sio, paste0("/v1/deployments/", deployment[rows], recycle0 = TRUE), max_active)
  for (i in seq_along(rows)) {
    record <- sio_resp_json(resps[[i]])
    bundle <- record$image$bundle_id
    if (is.null(bundle)) {
      sizes$problem[rows[i]] <- sio_resp_problem(resps[[i]], "The deployment has no bundle.")
      next
    }
    sizes$bundle_id[rows[i]] <- flat_chr(bundle)
    sizes$bundle_created[rows[i]] <- parse_api_time(flat_chr(record$image$bundle$created_time))
  }

  # Each bundle's download link, then its last 4 bytes.
  cli::cli_progress_step("Measuring {sum(!is.na(sizes$bundle_id))} bundle{?s}")
  rows <- which(!is.na(sizes$bundle_id))
  resps <- sio_perform(sio, paste0("/v1/bundles/", sizes$bundle_id[rows], "/download", recycle0 = TRUE), max_active)
  links <- vapply(resps, function(resp) {
    if (!inherits(resp, "httr2_response") || httr2::resp_status(resp) != 302L) return(NA_character_)
    httr2::resp_header(resp, "location") %||% NA_character_
  }, character(1))
  for (i in which(is.na(links))) {
    sizes$problem[rows[i]] <- sio_resp_problem(resps[[i]], "shinyapps.io gave no download link.")
  }
  rows <- rows[!is.na(links)]
  reqs <- lapply(links[!is.na(links)], function(link) {
    httr2::request(link) |>
      httr2::req_headers(Range = "bytes=-4") |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_retry(max_tries = 3L)
  })
  resps <- if (length(reqs)) {
    httr2::req_perform_parallel(reqs, on_error = "continue", progress = FALSE, max_active = max_active)
  } else {
    list()
  }
  for (i in seq_along(rows)) {
    tail <- read_gzip_tail(resps[[i]])
    sizes$size[rows[i]] <- tail$size
    sizes$size_unpacked[rows[i]] <- tail$unpacked
    if (is.na(tail$size)) sizes$problem[rows[i]] <- sio_resp_problem(resps[[i]], "The bundle's storage gave no size.")
  }
  cli::cli_progress_done()
  list(sizes = sizes, on_server = on_server)
}

#' List the account's apps, with their deployment ids
#'
#' shinyapps.io pages the list, so this asks for pages of 100 until it has
#' them all. Retries once when the network fails.
#'
#' @param sio The `sio` part of a `phsdeploy_config`.
#' @return A list of app records, as parsed from JSON.
#' @noRd
sio_list_records <- function(sio) {
  attempt <- function() {
    tryCatch(
      {
        accounts <- sio_get(sio, "/v1/accounts/")$accounts
        account <- Filter(function(x) identical(flat_chr(x$name), sio$account), accounts)
        if (length(account) == 0L) stop("The token has no account named ", sio$account, ".")
        apps <- list()
        repeat {
          page <- sio_get(sio, "/v1/applications/", list(
            account_id = flat_chr(account[[1]]$id), count = 100L, offset = length(apps)
          ))
          apps <- c(apps, page$applications)
          if (length(page$applications) == 0L || length(apps) >= page$total) break
        }
        apps
      },
      error = function(e) e
    )
  }
  apps <- attempt()
  if (is_network_failure(apps)) {
    Sys.sleep(2)
    apps <- attempt()
  }
  if (inherits(apps, "error")) {
    network <- is_network_failure(apps)
    cli::cli_abort(
      c(
        if (network) "Could not reach shinyapps.io, even after a retry." else "shinyapps.io refused the request.",
        "x" = "{squish_scrub(conditionMessage(apps), c(sio$token, sio$secret))}",
        "i" = if (!network) "Check the shinyapps.io account, token and secret."
      ),
      class = c(if (network) "phsdeploy_sio_unreachable", "phsdeploy_sio_error", "phsdeploy_error")
    )
  }
  apps
}

#' Build a signed shinyapps.io API request
#'
#' shinyapps.io expects each request to carry the token, the date, and an
#' HMAC-SHA256 signature over the method, path, date and the MD5 of the body,
#' keyed with the decoded secret, sent as base64 of the hex digest, as
#' rsconnect does. These requests have no body, so the MD5 is
#' of an empty string. The signature covers the path without its query.
#' Redirects aren't followed, and no status is treated as an error, so
#' callers read the response themselves.
#'
#' @param sio The `sio` part of a `phsdeploy_config`.
#' @param path The API path, starting `/v1/`.
#' @param query A named list of query parameters.
#' @return An httr2 request.
#' @noRd
sio_request <- function(sio, path, query = list()) {
  date <- withr::with_locale(
    c(LC_TIME = "C"),
    format(Sys.time(), "%a, %d %b %Y %H:%M:%S GMT", tz = "GMT")
  )
  md5 <- as.character(openssl::md5(""))
  canonical <- paste("GET", path, date, md5, sep = "\n")
  hmac <- as.character(openssl::sha256(canonical, key = openssl::base64_decode(sio$secret)))
  httr2::request("https://api.shinyapps.io") |>
    httr2::req_url_path(path) |>
    httr2::req_url_query(!!!query) |>
    httr2::req_headers(
      Date = date,
      `X-Auth-Token` = sio$token,
      `X-Auth-Signature` = paste0(openssl::base64_encode(hmac), "; version=1"),
      `X-Content-Checksum` = md5,
      .redact = c("X-Auth-Token", "X-Auth-Signature")
    ) |>
    httr2::req_options(followlocation = 0L, connecttimeout = 60L) |>
    httr2::req_error(is_error = function(resp) FALSE) |>
    httr2::req_retry(max_tries = 3L)
}

#' Make one signed GET request and parse its JSON
#'
#' @inheritParams sio_request
#' @return The body as a list. Otherwise an error naming the status.
#' @noRd
sio_get <- function(sio, path, query = list()) {
  resp <- httr2::req_perform(sio_request(sio, path, query))
  if (httr2::resp_status(resp) >= 400L) {
    stop("shinyapps.io answered ", path, " with status ", httr2::resp_status(resp), ".", call. = FALSE)
  }
  httr2::resp_body_json(resp, simplifyVector = FALSE)
}

#' Make signed GET requests, several at once
#'
#' Each request is signed as it is built, and they all run within seconds,
#' well inside the time shinyapps.io allows a signature's date.
#'
#' @inheritParams sio_request
#' @param paths API paths, starting `/v1/`.
#' @param max_active How many requests to run at once.
#' @return A list of httr2 responses, or conditions where the network failed.
#' @noRd
sio_perform <- function(sio, paths, max_active) {
  if (length(paths) == 0L) return(list())
  reqs <- lapply(paths, function(path) sio_request(sio, path))
  httr2::req_perform_parallel(reqs, on_error = "continue", progress = FALSE, max_active = max_active)
}

#' Parse a response's JSON, if it succeeded
#'
#' @param resp An httr2 response, or a condition.
#' @return The body as a list, or an empty list.
#' @noRd
sio_resp_json <- function(resp) {
  if (!inherits(resp, "httr2_response") || httr2::resp_status(resp) >= 400L) return(list())
  tryCatch(httr2::resp_body_json(resp, simplifyVector = FALSE), error = function(e) list())
}

#' Describe why a response gave no answer
#'
#' @param resp An httr2 response, or a condition.
#' @param otherwise The text to use when the response succeeded but lacked
#'   what was needed.
#' @return A single string.
#' @noRd
sio_resp_problem <- function(resp, otherwise) {
  if (inherits(resp, "httr2_response")) {
    status <- httr2::resp_status(resp)
    if (status >= 400L) return(paste0("shinyapps.io answered with status ", status, "."))
    return(otherwise)
  }
  paste("The request failed:", squish_scrub(conditionMessage(resp), character()))
}
