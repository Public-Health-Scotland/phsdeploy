#' Find the size of apps on a server
#'
#' Read only. Finds how much space each app's active bundle, the archive of
#' its files uploaded at its last deploy, takes up, to size the storage
#' needed to archive or move the apps. Each server needs its own way of
#' finding this, and `server` chooses it, so the same call works for any
#' server phsdeploy can size.
#'
#' * `"sio"`, shinyapps.io: it doesn't report sizes, but it gives a
#'   short-lived download link for each bundle. Asking that link for only the
#'   bundle's last 4 bytes returns both sizes, and nothing else is
#'   downloaded. A few hundred apps take a minute or two.
#' * `"int"`, internal Connect: it reports each bundle's size. The unpacked
#'   size is read from the bundle's last 4 bytes, as for shinyapps.io, where
#'   the server allows that. Only the content the key can see is included,
#'   which is everything for an administrator's key.
#' * `"cld"`, Connect Cloud: its API doesn't report sizes or offer bundle
#'   downloads yet, so this gives an error of class
#'   `phsdeploy_not_supported`.
#'
#' Only the active bundle is counted. Earlier bundles aren't all kept, and
#' anything an app writes while running isn't part of its bundle.
#'
#' @param apps App ids or names, one or several, or `NULL` for every app on
#'   the server. On internal Connect an id is the content's GUID.
#' @param server Which server: `"sio"` (shinyapps.io), `"int"` (internal
#'   Connect) or `"cld"` (Connect Cloud).
#' @param config A `phsdeploy_config` with the part `server` needs, by default
#'   read from the environment with `phsdeploy_config(server)`.
#' @param summary Whether to print a summary to the console, with
#'   [app_sizes_summary()]. By default only in an interactive session.
#' @param max_active How many requests to run at once.
#'
#' @return A data frame of class `phsdeploy_app_sizes`, one row per app:
#'   `server`, `id`, `name`, `status`, `bundle_id`, `bundle_created`
#'   (`POSIXct`, in UTC), `size` (compressed, in bytes, a double),
#'   `size_unpacked` (in bytes, `NA` where it couldn't be read) and `problem`,
#'   `NA` unless the size couldn't be found, as for an app never deployed.
#'   Its `on_server` attribute is the number of apps on the server. Returned
#'   invisibly when the summary is printed.
#'
#'   Otherwise an error of class `phsdeploy_bad_argument` for an app that
#'   isn't on the server, `phsdeploy_not_supported` for a server that can't
#'   be sized, or the server's own error when its apps can't be listed.
#' @seealso [app_sizes_summary()] to summarise the result again, with other
#'   limits.
#' @export
#' @examples
#' \dontrun{
#' app_sizes("my-app")
#' sizes <- app_sizes(summary = FALSE)
#' sum(sizes$size_unpacked, na.rm = TRUE) / 1024^3
#' app_sizes(sizes$id[1:20], server = "int")
#' }
app_sizes <- function(apps = NULL, server = c("sio", "int", "cld"), config = NULL,
                      summary = rlang::is_interactive(), max_active = 8L) {
  server <- rlang::arg_match(server)
  if (!is.null(apps)) {
    if (!(is.character(apps) || is.numeric(apps)) || anyNA(apps) || length(apps) == 0L) {
      cli::cli_abort(
        "{.arg apps} must be app ids or names, or {.code NULL}.",
        class = c("phsdeploy_bad_argument", "phsdeploy_error")
      )
    }
    apps <- unique(format_app_ids(apps))
  }
  method <- size_methods[[server]]
  if (is.null(method$sizes)) {
    cli::cli_abort(
      c("phsdeploy can't size apps on {method$label} yet.", "i" = method$why),
      class = c("phsdeploy_not_supported", "phsdeploy_error")
    )
  }
  config <- config %||% phsdeploy_config(server)
  found <- method$sizes(config, apps, max_active, call = rlang::current_env())
  sizes <- structure(found$sizes, class = c("phsdeploy_app_sizes", "data.frame"), on_server = found$on_server)
  if (isTRUE(summary)) {
    app_sizes_summary(sizes)
    return(invisible(sizes))
  }
  sizes
}

#' How each server is sized
#'
#' One entry per server `app_sizes()` accepts, with its name for messages
#' and the function that sizes its apps. That function takes `config`,
#' `apps`, `max_active` and `call`, and returns a list with `sizes`, from
#' `new_size_frame()`, and `on_server`. A server that can't be sized has
#' `sizes = NULL` and says `why`. Adding a server means adding an entry here,
#' so `app_sizes()` itself doesn't change.
#'
#' @format A named list.
#' @noRd
size_methods <- list(
  sio = list(label = "shinyapps.io", sizes = function(...) sio_sizes(...)),
  int = list(label = "internal Connect", sizes = function(...) int_sizes(...)),
  cld = list(
    label = "Connect Cloud",
    sizes = NULL,
    why = "Its API doesn't report bundle sizes or offer bundle downloads."
  )
)

#' Summarise app sizes
#'
#' Prints how many apps were sized, out of how many on the server, the total
#' and average sizes, how many are small or large, and the largest. Sizes are
#' given compressed, as stored, and unpacked, as the files would be once
#' extracted. Sizes are in units of 1024 bytes.
#'
#' @param sizes A data frame from [app_sizes()].
#' @param small,large Sizes in bytes, compressed. Apps under `small` and over
#'   `large` are counted.
#' @param top How many of the largest apps to list.
#'
#' @return A list, invisibly, with `apps`, `sized`, `on_server`, `total`,
#'   `total_unpacked`, `mean`, `median`, `small`, `large`, `large_total` and
#'   `top`, a data frame of the largest apps.
#' @export
#' @examples
#' \dontrun{
#' sizes <- app_sizes(summary = FALSE)
#' app_sizes_summary(sizes, large = 500 * 1024^2, top = 20)
#' }
app_sizes_summary <- function(sizes, small = 10 * 1024^2, large = 100 * 1024^2, top = 10L) {
  if (!inherits(sizes, "data.frame") || !all(c("name", "size", "size_unpacked", "problem") %in% names(sizes))) {
    cli::cli_abort(
      "{.arg sizes} must be a data frame from {.fn app_sizes}.",
      class = c("phsdeploy_bad_argument", "phsdeploy_error")
    )
  }
  sized <- sizes[!is.na(sizes$size), , drop = FALSE]
  on_server <- attr(sizes, "on_server") %||% nrow(sizes)
  server <- unique(sizes$server)
  label <- if (length(server) == 1L && server %in% names(size_methods)) size_methods[[server]]$label else "the server"
  largest <- sized[order(sized$size, decreasing = TRUE), c("name", "size", "size_unpacked"), drop = FALSE]
  out <- list(
    apps = nrow(sizes),
    sized = nrow(sized),
    on_server = on_server,
    total = sum(sized$size),
    total_unpacked = sum(sized$size_unpacked, na.rm = TRUE),
    mean = if (nrow(sized)) mean(sized$size) else NA_real_,
    median = if (nrow(sized)) stats::median(sized$size) else NA_real_,
    small = sum(sized$size < small),
    large = sum(sized$size > large),
    large_total = sum(sized$size[sized$size > large]),
    top = utils::head(largest, top)
  )
  unpacked_known <- sum(!is.na(sized$size_unpacked))
  problems <- table(sizes$problem)
  unpacked_text <- if (unpacked_known == 0L) {
    "unpacked size unknown"
  } else if (unpacked_known < out$sized) {
    paste0(format_bytes(out$total_unpacked), " unpacked (", unpacked_known, " of ", out$sized, " known)")
  } else {
    paste(format_bytes(out$total_unpacked), "unpacked")
  }

  cli::cli_h2("App sizes on {label}")
  cli::cli_bullets(c(
    "*" = "{out$apps} of {out$on_server} app{?s} on the server included, {out$sized} sized.",
    if (length(problems)) {
      c(" " = "Not sized: {paste0(sub('[.]$', '', names(problems)), ' (', problems, ')', collapse = ', ')}.")
    },
    "*" = "Total: {format_bytes(out$total)} compressed, {unpacked_text}.",
    "*" = "Per app: mean {format_bytes(out$mean)}, median {format_bytes(out$median)}.",
    "*" = "Under {format_bytes(small)}: {out$small}. Over {format_bytes(large)}: {out$large}, {format_bytes(out$large_total)} between them."
  ))
  if (nrow(out$top)) {
    cli::cli_text("Largest {nrow(out$top)}, compressed and unpacked:")
    width <- max(nchar(out$top$name))
    lines <- sprintf(
      "%2d. %s  %10s  %10s", seq_len(nrow(out$top)), formatC(out$top$name, width = -width),
      format_bytes(out$top$size), format_bytes(out$top$size_unpacked)
    )
    cli::cli_verbatim(lines)
  }
  invisible(out)
}

#' Print app sizes
#'
#' @param x A data frame from [app_sizes()].
#' @param ... Passed on to the data frame print method.
#' @return `x`, invisibly.
#' @export
#' @noRd
print.phsdeploy_app_sizes <- function(x, ...) {
  print(structure(x, class = "data.frame", on_server = NULL), ...)
  invisible(x)
}

#' Size internal Connect content, for `app_sizes()`
#'
#' Connect reports each bundle's size. For the unpacked size, this asks for
#' the first bundle's last 4 bytes. If Connect answers with only those, it
#' does the same for the rest. If it would send the whole bundle, the
#' connection is closed before the body is read and unpacked sizes are left
#' out, so no bundle is downloaded.
#'
#' @param config A `phsdeploy_config` with an `int` part.
#' @inheritParams sio_sizes
#' @return A list with `sizes`, a frame from `new_size_frame()`, and
#'   `on_server`, the number of items the key can see.
#' @noRd
int_sizes <- function(config, apps, max_active, call) {
  client <- phs_connect_int(config)
  records <- int_call(client, "GET", "v1/content")
  field <- function(name) vapply(records, function(x) flat_chr(x[[name]]), character(1))
  on_server <- length(records)
  records <- records[match_apps(apps, field("guid"), field("name"), call)]
  sizes <- new_size_frame("int", field("guid"), field("name"), field("app_mode"))
  sizes$bundle_id <- field("bundle_id")
  sizes$problem[is.na(sizes$bundle_id)] <- "Never deployed."
  rows <- which(!is.na(sizes$bundle_id))
  measuring <- length(rows)
  cli::cli_progress_step("Measuring {measuring} bundle{?s}")

  base <- sub("/+$", "", client$server)
  request <- function(path) {
    httr2::request(base) |>
      httr2::req_url_path_append("__api__", path) |>
      httr2::req_headers(Authorization = paste("Key", client$api_key), .redact = "Authorization") |>
      httr2::req_user_agent(cloud_user_agent) |>
      httr2::req_timeout(60) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_retry(max_tries = 3L)
  }
  bundle_path <- function(row) paste0("v1/content/", sizes$id[row], "/bundles/", sizes$bundle_id[row])
  resps <- if (length(rows)) {
    httr2::req_perform_parallel(lapply(rows, function(row) request(bundle_path(row))), on_error = "continue", progress = FALSE, max_active = max_active)
  } else {
    list()
  }
  for (i in seq_along(rows)) {
    resp <- resps[[i]]
    if (!inherits(resp, "httr2_response") || httr2::resp_status(resp) >= 400L) {
      sizes$problem[rows[i]] <- if (inherits(resp, "httr2_response")) {
        paste0("Connect answered with status ", httr2::resp_status(resp), ".")
      } else {
        paste("The request failed:", squish_scrub(conditionMessage(resp), client$api_key))
      }
      next
    }
    record <- httr2::resp_body_json(resp, simplifyVector = FALSE)
    sizes$size[rows[i]] <- as.numeric(record$size %||% NA_real_)
    sizes$bundle_created[rows[i]] <- parse_api_time(flat_chr(record$created_time))
  }

  # Unpacked sizes, only if Connect sends just the bytes asked for.
  rows <- rows[!is.na(sizes$size[rows])]
  if (length(rows)) {
    tail_req <- function(row) {
      request(paste0(bundle_path(row), "/download")) |>
        httr2::req_headers(Range = "bytes=-4")
    }
    if (int_honours_range(tail_req(rows[1]))) {
      resps <- httr2::req_perform_parallel(lapply(rows, tail_req), on_error = "continue", progress = FALSE, max_active = max_active)
      for (i in seq_along(rows)) sizes$size_unpacked[rows[i]] <- read_gzip_tail(resps[[i]])$unpacked
    } else {
      cli::cli_alert_info("Connect sends whole bundles only, so unpacked sizes are left out.")
    }
  }
  cli::cli_progress_done()
  list(sizes = sizes, on_server = on_server)
}

#' Check that a server sends only the bytes asked for
#'
#' Opens the request without reading its body, and closes it straight away,
#' so a server that ignores the range doesn't send the whole bundle.
#'
#' @param req An httr2 request with a `Range` header.
#' @return `TRUE` when the server answers 206 with a `Content-Range`.
#' @noRd
int_honours_range <- function(req) {
  conn <- tryCatch(httr2::req_perform_connection(req), error = function(e) NULL)
  if (is.null(conn)) return(FALSE)
  on.exit(close(conn), add = TRUE)
  httr2::resp_status(conn) == 206L && !is.null(httr2::resp_header(conn, "content-range"))
}

# Helpers ----------------------------------------------------------------------

#' Start a frame of app sizes
#'
#' @param server The server's code, such as `"sio"`.
#' @param id,name,status Character vectors, one value per app.
#' @return A data frame with the columns `app_sizes()` documents, the sizes
#'   and bundles all `NA`.
#' @noRd
new_size_frame <- function(server, id, name, status) {
  data.frame(
    server = rep(server, length(id)),
    id = id,
    name = name,
    status = status,
    bundle_id = rep(NA_character_, length(id)),
    bundle_created = as.POSIXct(rep(NA_character_, length(id)), tz = "UTC"),
    size = rep(NA_real_, length(id)),
    size_unpacked = rep(NA_real_, length(id)),
    problem = rep(NA_character_, length(id)),
    stringsAsFactors = FALSE
  )
}

#' Format app ids or names as text
#'
#' Numbers are written out in full (`12000000`, never `1.2e+07`), as ids read
#' from a spreadsheet are numbers. Each is formatted on its own, so they
#' don't pad each other.
#'
#' @param apps A character or numeric vector.
#' @return A character vector.
#' @noRd
format_app_ids <- function(apps) {
  if (!is.numeric(apps)) return(as.character(apps))
  vapply(apps, function(x) format(x, scientific = FALSE, trim = TRUE, digits = 15), character(1))
}

#' Choose apps by id or name
#'
#' Each of `apps` is matched to an id first, then to a name.
#'
#' @param apps App ids or names, or `NULL` for all.
#' @param ids,names The server's apps' ids and names.
#' @param call The environment to report errors from.
#' @return The positions of the chosen apps, in the server's order.
#' @noRd
match_apps <- function(apps, ids, names, call = rlang::caller_env()) {
  if (is.null(apps)) return(seq_along(ids))
  at <- match(apps, ids)
  at[is.na(at)] <- match(apps[is.na(at)], names)
  if (anyNA(at)) {
    cli::cli_abort(
      "No app on the server has the id or name {.val {apps[is.na(at)]}}.",
      class = c("phsdeploy_bad_argument", "phsdeploy_error"),
      call = call
    )
  }
  sort(unique(at))
}

#' Read sizes from the last 4 bytes of a gzip file
#'
#' The reply to a request for a file's last 4 bytes states the file's total
#' size in its `Content-Range` header. In a gzip file those last 4 bytes are
#' the size of what was compressed, little-endian. gzip keeps only the
#' remainder after dividing by 4 GiB, so an unpacked size of 4 GiB or more
#' would come out too small, which bundles of this size don't reach.
#'
#' @param resp An httr2 response, or a condition.
#' @return A list with `size` and `unpacked`, either `NA` when unknown.
#' @noRd
read_gzip_tail <- function(resp) {
  out <- list(size = NA_real_, unpacked = NA_real_)
  if (!inherits(resp, "httr2_response") || httr2::resp_status(resp) != 206L) return(out)
  range <- httr2::resp_header(resp, "content-range") %||% ""
  out$size <- suppressWarnings(as.numeric(sub("^.*/", "", range)))
  body <- httr2::resp_body_raw(resp)
  if (length(body) == 4L) out$unpacked <- sum(as.numeric(body) * 256^(0:3))
  out
}

#' Parse a time from a server's API
#'
#' @param x A string such as `"2026-10-23T16:01:41"`, or `NA`.
#' @return A `POSIXct` in UTC.
#' @noRd
parse_api_time <- function(x) {
  as.POSIXct(substr(x, 1, 19), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
}

#' Format a size in bytes
#'
#' @param x Sizes in bytes.
#' @return Strings such as `"1.75 MB"` or `"10 MB"`, in units of 1024
#'   bytes.
#' @noRd
format_bytes <- function(x) {
  units <- c("B", "KB", "MB", "GB", "TB")
  vapply(x, function(b) {
    if (is.na(b)) return("NA")
    power <- max(0L, min(length(units) - 1L, floor(log(max(b, 1), 1024))))
    number <- formatC(b / 1024^power, format = "f", digits = if (power == 0L) 0L else 2L)
    paste(sub("[.]00$", "", number), units[power + 1L])
  }, character(1))
}
