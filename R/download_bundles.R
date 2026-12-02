#' Download many apps' bundles from a server
#'
#' Read only on the server. Downloads the active bundle of each app, several
#' at once, and records every attempt in a log that can be joined to another
#' source by `server` and `app_id`. Bundles are written straight to disk, so
#' memory use doesn't grow with their size.
#'
#' The same call works for each server, and `server` chooses how:
#'
#' * `"sio"`, shinyapps.io: the bundle as stored, `.tar.gz`.
#' * `"int"`, internal Connect: the bundle as stored, `.tar.gz`. The key needs
#'   to be the owner's or a collaborator's for each item.
#' * `"cld"`, Connect Cloud, **experimental**: a snapshot of the current
#'   revision's source, `.zip`, which may not match the uploaded bundle byte
#'   for byte. Cloud's API has no download, so this uses the address behind
#'   the website's Download Source button, which is undocumented and could
#'   change. The credential needs edit permission on each item.
#'
#' Each file is checked before it is kept: that it is complete, that its
#' archive can be read, and its SHA-256 is recorded. It is written as a
#' `.part` file and renamed only once checked, so a file without that ending
#' is always complete. Failures likely to pass are tried again, up to
#' `max_tries` times.
#'
#' Files go straight into `dir`, named `<app name>-<bundle id>`, or revision id
#' on Connect Cloud, with the format's ending. Characters that aren't safe in
#' a file name become `-`. No other folders are made.
#'
#' If `dir` runs out of space, the downloads wait for it, up to `space_wait`
#' seconds, which suits storage that grows only once it is needed. While
#' waiting, a file of the size needed is written and removed, as that is what
#' makes such storage grow. Waiting doesn't use up a try.
#'
#' Running it again with the same `dir` and `log` resumes. The log is read
#' first and added to, or created if there isn't one. An app whose active bundle is
#' already saved, with the checksum in the log, isn't downloaded again. An
#' app deployed since gets a new file next to the old one, and nothing is ever
#' overwritten. Run only one download into a `dir` at a time.
#'
#' @param dir Folder to download into, created if it doesn't exist.
#' @param apps App ids or names, one or several. `NULL`, the default, downloads
#'   **every** app on the server. Ids are safest. On internal Connect an id is the content's
#'   GUID, and on Connect Cloud a name is the item's title.
#' @param bundle_ids Internal Connect only: the bundle to save for each of
#'   `apps`, in the same order, such as the bundle approved for release.
#'   `NULL`, the default, saves each app's active bundle. `NA` for an app
#'   also saves its active bundle.
#' @param server Which server: `"sio"` (shinyapps.io), `"int"` (internal
#'   Connect) or `"cld"` (Connect Cloud).
#' @param config A `phsdeploy_config` with the part `server` needs, by default
#'   read from the environment with `phsdeploy_config(server)`.
#' @param max_active How many downloads to run at once.
#' @param max_tries How many times to try each download.
#' @param log The log's path, a CSV file that is added to. Each row is written
#'   as soon as its attempt ends, so it can be read to follow progress.
#' @param quiet Whether to leave out the line shown for each app.
#' @param space_wait How many seconds to wait for disk space without any
#'   download finishing. What is left is then recorded as `"failed"`.
#'
#' @return A data frame, invisibly, with one row per app, the result of this
#'   run. It has the log's columns, all character except `attempt` and
#'   `size_bytes`:
#'   `run_id`, `server`, `app_id`, `app_name`, `bundle_id`, `revision_id`
#'   (Connect Cloud only), `format` (`"tar.gz"` or `"zip"`), `bundle_created`,
#'   `attempt`, `status`, `problem`, `size_bytes`, `sha256`, `path`
#'   (within `dir`), `started` and `finished` (UTC).
#'
#'   `server` is `"shinyapps.io"`, `"connect internal"` or `"connect cloud"`.
#'
#'   `status` is `"downloaded"`, `"already_saved"`, `"never_deployed"`,
#'   `"no_source"` (Cloud stored none), `"no_access"`, `"not_found"`,
#'   `"retrying"` or `"waiting_for_space"` (both in the log only) or `"failed"`. One app's failure doesn't
#'   stop the others, so check it.
#' @seealso [bundle_changes()] to find apps deployed since.
#' @export
#' @examples
#' \dontrun{
#' saved <- download_bundles("archive", apps = register$`App ID`, server = "sio")
#' table(saved$status)
#' }
download_bundles <- function(dir, apps = NULL, server = c("sio", "int", "cld"), config = NULL,
                             bundle_ids = NULL,
                             max_active = 8L, max_tries = 3L,
                             log = file.path(dir, "bundles.csv"), quiet = FALSE,
                             space_wait = 1800) {
  server <- rlang::arg_match(server)
  check_string_arg(dir, "dir")
  check_string_arg(log, "log")
  check_count(max_active, "max_active")
  check_count(max_tries, "max_tries")
  check_count(space_wait, "space_wait")
  bundle_ids <- check_bundle_ids_arg(bundle_ids, apps, server)
  apps <- check_apps_arg(apps)
  config <- config %||% phsdeploy_config(server)
  found <- bundle_methods[[server]]$find(config, apps, max_active)
  if (!is.null(bundle_ids)) found <- pick_bundles(found, names(bundle_ids), bundle_ids)

  fs::dir_create(dir)
  fs::dir_create(dirname(log))
  previous <- read_bundle_log(log)
  end_torn_line(log)
  run <- list2env(list(
    dir = dir, log = log, quiet = quiet, server = server,
    id = new_run_id(), space_wait = space_wait,
    request = bundle_methods[[server]]$request, context = found$context,
    total = nrow(found$apps), finished = 0L, results = list()
  ))

  # Apps with nothing to download, or nothing new, are recorded first.
  queue <- integer()
  for (i in seq_len(nrow(found$apps))) {
    target <- found$apps[i, ]
    saved <- saved_bundle(target, previous, dir)
    if (target$status != "ready") {
      bundle_finish(run, target, target$status, target$problem)
    } else if (!is.null(saved)) {
      bundle_finish(run, target, "already_saved", size = saved$size_bytes, sha256 = saved$sha256, path = saved$path)
    } else {
      queue <- c(queue, i)
    }
  }
  attempt <- 1L
  again <- integer()
  waited <- 0
  while (length(queue) > 0L) {
    round <- bundle_round(run, found$apps, queue, attempt, attempt == max_tries, max_active)
    again <- c(again, round$again)
    if (length(round$blocked) > 0L) {
      # Out of space. These go again without using up a try.
      # If not one fitted, fewer at once may, where space comes in small steps.
      if (round$saved > 0L) waited <- 0 else max_active <- max(1L, max_active %/% 2L)
      queue <- c(round$blocked, round$waiting)
      waited <- waited + wait_for_space(run, round$needs, space_wait - waited)
      if (waited < space_wait) next
      for (row in unique(c(queue, again))) {
        bundle_finish(run, found$apps[row, ], "failed", no_space_problem, attempt = attempt)
      }
      break
    }
    queue <- again
    again <- integer()
    attempt <- attempt + 1L
    if (length(queue) > 0L) Sys.sleep(min(2^attempt, 30))
  }
  results <- do.call(rbind, c(list(empty_bundle_log()), run$results))
  rownames(results) <- NULL
  invisible(results)
}

#' Find apps deployed since their bundles were saved
#'
#' Read only, and downloads nothing. Compares each app's live bundle with the
#' last one saved, by its id. An app's last updated time isn't used, as it
#' can change without a deploy.
#'
#' @param log A log from [download_bundles()]: its path, or a data frame of
#'   its rows.
#' @param apps App ids to check as well as those in the log, so apps
#'   marked since are included. Needs `server`.
#' @param server The server `apps` are on. With no `apps`, limits the check to
#'   that server.
#' @param config A `phsdeploy_config` with a part for each server checked, by
#'   default read from the environment.
#' @param max_active How many requests to run at once.
#'
#' @return A data frame with one row per app: `server`, `app_id`, `app_name`,
#'   `saved_version` and `live_version` (bundle ids, or revision ids for
#'   Connect Cloud), `saved_path`, `live_created`, `problem` and `change`:
#'   * `"unchanged"`: the live bundle is the one saved.
#'   * `"changed"`: deployed since, so download it again.
#'   * `"not_saved"`: has a bundle, but none has been saved.
#'   * `"nothing_to_save"`: never deployed, or no source stored.
#'   * `"gone"`: no longer on the server.
#'   * `"unknown"`: the server couldn't say, with the reason in `problem`.
#'
#'   Files aren't checked. Running [download_bundles()] again does that.
#' @export
#' @examples
#' \dontrun{
#' changes <- bundle_changes("archive/bundles.csv")
#' changes[changes$change == "changed", ]
#' }
bundle_changes <- function(log, apps = NULL, server = NULL, config = NULL, max_active = 8L) {
  if (rlang::is_string(log)) {
    if (!file.exists(log)) {
      cli::cli_abort("There is no log at {.path {log}}.", class = c("phsdeploy_bad_argument", "phsdeploy_error"))
    }
    log <- read_bundle_log(log)
  }
  if (!is.data.frame(log) || !all(names(empty_bundle_log()) %in% names(log))) {
    cli::cli_abort(
      "{.arg log} must be a log from {.fn download_bundles}, or its path.",
      class = c("phsdeploy_bad_argument", "phsdeploy_error")
    )
  }
  check_count(max_active, "max_active")
  apps <- check_apps_arg(apps)
  if (!is.null(server)) server <- rlang::arg_match(server, names(bundle_methods))
  if (!is.null(apps) && is.null(server)) {
    cli::cli_abort("{.arg apps} needs {.arg server}.", class = c("phsdeploy_bad_argument", "phsdeploy_error"))
  }
  # A row left part-written by a stopped run can lack a server or a status.
  log <- log[log$server %in% bundle_servers & !is.na(log$app_id) & !is.na(log$status), , drop = FALSE]
  servers <- server %||% names(bundle_servers)[match(unique(log$server), bundle_servers)]
  if (length(servers) == 0L) {
    cli::cli_abort("{.arg log} has no apps to check.", class = c("phsdeploy_bad_argument", "phsdeploy_error"))
  }
  config <- config %||% phsdeploy_config(servers)
  out <- lapply(servers, function(one) {
    logged <- log[log$server == bundle_servers[[one]], , drop = FALSE]
    ids <- unique(c(logged$app_id, apps))
    if (length(ids) == 0L) return(NULL)
    live <- bundle_methods[[one]]$find(config, ids, max_active)$apps
    saved <- logged[logged$status %in% c("downloaded", "already_saved"), , drop = FALSE]
    saved <- saved[!duplicated(saved$app_id, fromLast = TRUE), , drop = FALSE]
    at <- match(live$app_id, saved$app_id)
    before <- bundle_version(saved)[at]
    now <- bundle_version(live)
    same <- !is.na(before) & !is.na(now) & before == now
    change <- ifelse(is.na(before), "not_saved", ifelse(same, "unchanged", "changed"))
    change[is.na(now) | live$status == "failed"] <- "unknown"
    change[is.na(now) & live$status == "never_deployed"] <- "nothing_to_save"
    change[live$status == "no_source" & !same] <- "nothing_to_save"
    change[live$status == "not_found"] <- "gone"
    names_known <- logged$app_name[match(live$app_id, logged$app_id)]
    data.frame(
      server = live$server, app_id = live$app_id,
      app_name = ifelse(is.na(live$app_name), names_known, live$app_name),
      saved_version = before, live_version = now, saved_path = saved$path[at],
      live_created = live$bundle_created, change = change, problem = live$problem,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

#' Make an id for a run
#'
#' Ends in random characters, so two runs in the same second differ. They
#' come from openssl, so the session's random seed isn't changed.
#'
#' @return A string that sorts by time and is safe in a file name.
#' @noRd
new_run_id <- function() {
  random <- paste(format(openssl::rand_bytes(3)), collapse = "")
  paste0(format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"), "-", random)
}

# Servers ----------------------------------------------------------------------

#' What each server is called in the log and results
#'
#' @format A character vector, named by the codes `server` takes.
#' @noRd
bundle_servers <- c(sio = "shinyapps.io", int = "connect internal", cld = "connect cloud")

#' How bundles are found and requested on each server
#'
#' `find` takes `config`, `apps` (`NULL` for all) and `max_active`, and
#' returns a list with `apps`, from `new_bundle_targets()`, and `context`,
#' which is passed on to `request`. `request` takes `context` and one target,
#' and returns what `bundle_handle()` needs: `url`, `headers` and `secrets`.
#' Adding a server means adding an entry here
#' and in `bundle_servers`.
#'
#' @format A named list.
#' @noRd
bundle_methods <- list(
  sio = list(
    find = function(...) sio_find_bundles(...),
    request = function(...) sio_bundle_request(...)
  ),
  int = list(
    find = function(...) int_find_bundles(...),
    request = function(...) int_bundle_request(...)
  ),
  cld = list(
    find = function(...) cld_find_bundles(...),
    request = function(...) cld_bundle_request(...)
  )
)

#' Find shinyapps.io apps' active bundles
#'
#' @param config A `phsdeploy_config` with an `sio` part.
#' @param apps App ids or names, or `NULL` for every app.
#' @param max_active How many requests to run at once.
#' @return A list with `apps` and `context`.
#' @noRd
sio_find_bundles <- function(config, apps, max_active) {
  check_config_part(config, "sio")
  sio <- config$sio
  records <- sio_list_records(sio)
  field <- function(name) vapply(records, function(x) flat_chr(x[[name]]), character(1))
  picked <- pick_apps(apps, field("id"), field("name"))
  records <- records[picked$at]
  found <- new_bundle_targets("sio", field("id"), field("name"), "tar.gz")
  deployment <- field("deployment_id")
  found$status[is.na(deployment)] <- "never_deployed"
  rows <- which(!is.na(deployment))
  resps <- sio_perform(sio, paste0("/v1/deployments/", deployment[rows], recycle0 = TRUE), max_active)
  for (i in seq_along(rows)) {
    record <- sio_resp_json(resps[[i]])
    bundle <- flat_chr(record$image$bundle_id)
    if (is.na(bundle)) {
      found$status[rows[i]] <- "failed"
      found$problem[rows[i]] <- sio_resp_problem(resps[[i]], "The deployment has no bundle.")
    } else {
      found$bundle_id[rows[i]] <- bundle
      found$bundle_created[rows[i]] <- flat_chr(record$image$bundle$created_time)
    }
  }
  list(apps = add_missing_apps(found, picked$missing, "sio"), context = sio)
}

#' Get a shinyapps.io bundle's download link
#'
#' The link is short-lived, so it is asked for just before it is used. It
#' needs no credentials, so none are sent to the storage it points to.
#'
#' @param context The `sio` part of a `phsdeploy_config`.
#' @param target One row of targets.
#' @return A list with `url`, `headers` and `secrets`. Otherwise an error.
#' @noRd
sio_bundle_request <- function(context, target) {
  resp <- httr2::req_perform(
    sio_request(context, paste0("/v1/bundles/", target$bundle_id, "/download")),
    verbosity = 0L
  )
  link <- httr2::resp_header(resp, "location")
  if (httr2::resp_status(resp) != 302L || is.null(link) || !grepl("^https://", link)) {
    stop(sio_resp_problem(resp, "shinyapps.io gave no download link."), call. = FALSE)
  }
  list(url = link, headers = character(), secrets = c(context$token, context$secret))
}

#' Find internal Connect items' active bundles
#'
#' @inheritParams sio_find_bundles
#' @return A list with `apps` and `context`.
#' @noRd
int_find_bundles <- function(config, apps, max_active) {
  client <- phs_connect_int(config)
  records <- int_call(client, "GET", "v1/content")
  field <- function(name) vapply(records, function(x) flat_chr(x[[name]]), character(1))
  picked <- pick_apps(apps, field("guid"), field("name"))
  records <- records[picked$at]
  found <- new_bundle_targets("int", field("guid"), field("name"), "tar.gz")
  found$bundle_id <- field("bundle_id")
  found$bundle_created <- field("last_deployed_time")
  found$status[is.na(found$bundle_id)] <- "never_deployed"
  list(apps = add_missing_apps(found, picked$missing, "int"), context = client)
}

#' Request an internal Connect bundle
#'
#' @param context A connectapi client.
#' @inheritParams sio_bundle_request
#' @return A list with `url`, `headers` and `secrets`.
#' @noRd
int_bundle_request <- function(context, target) {
  list(
    url = paste0(
      sub("/+$", "", context$server), "/__api__/v1/content/", target$app_id,
      "/bundles/", target$bundle_id, "/download"
    ),
    headers = c(Authorization = paste("Key", context$api_key)),
    secrets = context$api_key
  )
}

#' The website Connect Cloud source is downloaded from
#'
#' Not the API, which has no download.
#'
#' @format A single string.
#' @noRd
cloud_site <- "https://connect.posit.cloud"

#' Find Connect Cloud items' current revisions
#'
#' An item's permissions say whether it can be downloaded, and its revision's
#' `checkpoint_snapshotted_time` whether there is source to download. If the
#' listing leaves either out, the item is read on its own.
#'
#' @inheritParams sio_find_bundles
#' @return A list with `apps` and `context`.
#' @noRd
cld_find_bundles <- function(config, apps, max_active) {
  cld <- phs_connect_cld(config)
  records <- cloud_get_pages(cld, "/contents", query = list(account_id = cloud_account_of(cld)))
  records <- Filter(function(x) !identical(flat_chr(x$state), "deleted"), records)
  field <- function(name) vapply(records, function(x) flat_chr(x[[name]]), character(1))
  picked <- pick_apps(apps, field("id"), field("title"))
  records <- records[picked$at]
  found <- new_bundle_targets("cld", field("id"), field("title"), "zip")
  for (i in seq_along(records)) {
    item <- records[[i]]
    if (is.null(item$permissions) || is.null(item$current_revision$checkpoint_snapshotted_time)) {
      item <- tryCatch(cloud_get_content(cld, found$app_id[i]), error = function(e) e)
      if (inherits(item, "error")) {
        found$status[i] <- "failed"
        found$problem[i] <- squish_scrub(conditionMessage(item), cloud_secrets(cld))
        next
      }
    }
    revision <- item$current_revision
    found$revision_id[i] <- flat_chr(revision$id)
    found$bundle_id[i] <- flat_chr(revision$source_bundle_id)
    found$bundle_created[i] <- flat_chr(revision$created_time)
    found$status[i] <- if (is.null(item)) {
      "not_found"
    } else if (is.na(found$revision_id[i])) {
      "never_deployed"
    } else if (!"content:update" %in% unlist(item$permissions)) {
      "no_access"
    } else if (is.null(revision$checkpoint_snapshotted_time)) {
      "no_source"
    } else {
      "ready"
    }
  }
  list(apps = add_missing_apps(found, picked$missing, "cld"), context = cld)
}

#' Request a Connect Cloud revision's source
#'
#' The website takes the access token in a cookie, and refuses without it.
#'
#' @param context A `phsdeploy_cld` connection.
#' @inheritParams sio_bundle_request
#' @return A list with `url`, `headers` and `secrets`.
#' @noRd
cld_bundle_request <- function(context, target) {
  token <- cloud_token(context)
  list(
    url = paste0(cloud_site, "/content/", target$app_id, "/source/", target$revision_id, ".zip?filename=source.zip"),
    headers = c(Cookie = paste0("CONNECT_CLOUD_JWT=", token)),
    secrets = c(cloud_secrets(context), token)
  )
}

# Finding apps -----------------------------------------------------------------

#' Start a frame of bundles to download
#'
#' @param server The server's code.
#' @param id,name Character vectors, one value per app.
#' @param format The files' format.
#' @return A data frame, with every status `"ready"`.
#' @noRd
new_bundle_targets <- function(server, id, name, format) {
  n <- length(id)
  data.frame(
    server = rep(bundle_servers[[server]], n), app_id = id, app_name = name,
    bundle_id = rep(NA_character_, n), revision_id = rep(NA_character_, n),
    format = rep(format, n), bundle_created = rep(NA_character_, n),
    status = rep("ready", n), problem = rep(NA_character_, n),
    stringsAsFactors = FALSE
  )
}

#' Choose apps by id or name, noting those not found
#'
#' Unlike `match_apps()`, an app that isn't there isn't an error, as one
#' missing app shouldn't stop a batch.
#'
#' @param apps App ids or names, or `NULL` for all.
#' @param ids,names The server's apps' ids and names.
#' @return A list with `at`, positions, and `missing`, those not found.
#' @noRd
pick_apps <- function(apps, ids, names) {
  if (is.null(apps)) return(list(at = seq_along(ids), missing = character()))
  at <- match(apps, ids)
  at[is.na(at)] <- match(apps[is.na(at)], names)
  list(at = unique(at[!is.na(at)]), missing = apps[is.na(at)])
}

#' Add rows for apps not on the server
#'
#' @param found A frame from `new_bundle_targets()`.
#' @param missing What was asked for and not found.
#' @param server The server's code.
#' @return `found`, with any missing apps added.
#' @noRd
add_missing_apps <- function(found, missing, server) {
  none <- rep(NA_character_, length(missing))
  gone <- new_bundle_targets(server, missing, none, "tar.gz")
  gone$format <- none
  gone$status <- rep("not_found", length(missing))
  rbind(found, gone)
}

#' Check a `bundle_ids` argument
#'
#' @param bundle_ids The value to check.
#' @param apps The `apps` argument, before it is tidied.
#' @param server The server's code.
#' @param call The environment to report errors from.
#' @return `NULL`, or a named character vector: bundle ids named by app,
#'   without `NA`s.
#' @noRd
check_bundle_ids_arg <- function(bundle_ids, apps, server, call = rlang::caller_env()) {
  if (is.null(bundle_ids)) return(NULL)
  if (!identical(server, "int")) {
    cli::cli_abort(
      "{.arg bundle_ids} works only for internal Connect ({.code server = \"int\"}).",
      class = c("phsdeploy_bad_argument", "phsdeploy_error"),
      call = call
    )
  }
  if (is.null(apps) || length(bundle_ids) != length(apps) || anyDuplicated(apps)) {
    cli::cli_abort(
      "{.arg bundle_ids} needs one bundle id for each of {.arg apps}, with no app twice.",
      class = c("phsdeploy_bad_argument", "phsdeploy_error"),
      call = call
    )
  }
  ids <- vapply(bundle_ids, function(id) {
    if (is.na(id)) NA_character_ else check_int_id(id, "bundle_ids", call = call)
  }, character(1), USE.NAMES = FALSE)
  names(ids) <- format_app_ids(apps)
  ids[!is.na(ids)]
}

#' Point apps at chosen bundles instead of their active ones
#'
#' The bundle's created time isn't in the listing, so it is left empty.
#' Whether the bundle exists is found out when it is downloaded. An app
#' never deployed has no bundles, so it is left as it is.
#'
#' @param found A frame from a `find` method.
#' @param apps App ids or names.
#' @param bundle_ids Their bundle ids.
#' @return `found`, with those apps' `bundle_id` changed.
#' @noRd
pick_bundles <- function(found, apps, bundle_ids) {
  for (i in seq_along(apps)) {
    row <- which(found$app_id %in% apps[[i]] | found$app_name %in% apps[[i]])
    row <- row[found$status[row] %in% "ready"]
    if (!length(row)) next
    found$bundle_id[row] <- bundle_ids[[i]]
    found$bundle_created[row] <- NA_character_
    found$status[row] <- "ready"
  }
  found
}

#' Check and tidy an `apps` argument
#'
#' @param apps The value to check.
#' @param call The environment to report errors from.
#' @return `NULL`, or a character vector without repeats.
#' @noRd
check_apps_arg <- function(apps, call = rlang::caller_env()) {
  if (is.null(apps)) return(NULL)
  if (!(is.character(apps) || is.numeric(apps)) || anyNA(apps) || length(apps) == 0L) {
    cli::cli_abort(
      "{.arg apps} must be app ids or names, or {.code NULL}.",
      class = c("phsdeploy_bad_argument", "phsdeploy_error"),
      call = call
    )
  }
  unique(format_app_ids(apps))
}

#' Check an argument is a positive whole number
#'
#' @param x The value to check.
#' @param arg The argument's name.
#' @param call The environment to report errors from.
#' @return `x`, invisibly.
#' @noRd
check_count <- function(x, arg, call = rlang::caller_env()) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || x < 1 || x != round(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a whole number, 1 or more.",
      class = c("phsdeploy_bad_argument", "phsdeploy_error"),
      call = call
    )
  }
  invisible(x)
}

#' What identifies the version deployed
#'
#' @param x A data frame with `bundle_id` and `revision_id`.
#' @return The revision id where there is one, otherwise the bundle id.
#' @noRd
bundle_version <- function(x) {
  ifelse(is.na(x$revision_id), x$bundle_id, x$revision_id)
}

# Downloading ------------------------------------------------------------------

#' Download a round of bundles, several at once
#'
#' Uses a curl pool in one R process, as the work is waiting on the network.
#' Each finished download starts the next, so a large bundle doesn't hold up
#' the rest, and each is requested only when it is about to start.
#'
#' @param run The run's state, an environment.
#' @param apps A frame from `new_bundle_targets()`.
#' @param queue The rows of `apps` to download.
#' @param attempt Which attempt this is.
#' @param last Whether it's the last.
#' @param max_active How many to run at once.
#' @return A list of rows of `apps`: `again`, to try again, `blocked`, stopped
#'   by a lack of space, and `waiting`, not started because of it. Also
#'   `saved`, how many were downloaded, and `needs`, the bytes the largest blocked needs.
#' @noRd
bundle_round <- function(run, apps, queue, attempt, last, max_active) {
  # With multiplexing on, curl waits for the first download to finish before
  # opening other connections to a server that can't share one.
  pool <- curl::new_pool(total_con = max_active, host_con = max_active, multiplex = FALSE)
  again <- integer()
  blocked <- integer()
  needs <- 0
  saved <- 0L
  broken <- NULL
  waiting <- queue
  settle <- function(row, outcome, started) {
    if (isTRUE(outcome$no_space)) {
      blocked <<- c(blocked, row)
      needs <<- max(needs, outcome$needs)
      bundle_finish(run, apps[row, ], "waiting_for_space", outcome$problem, attempt = attempt, started = started)
      return(invisible())
    }
    if (outcome$status == "downloaded") saved <<- saved + 1L
    retry <- isTRUE(outcome$retry) && !last
    if (retry) again <<- c(again, row)
    bundle_finish(
      run, apps[row, ], if (retry) "retrying" else outcome$status, outcome$problem,
      size = outcome$size, sha256 = outcome$sha256, path = outcome$path,
      attempt = attempt, started = started
    )
  }
  # curl drops errors raised in a callback's caller, so the first is kept and
  # raised once the pool stops. It means the log or disk can't be written to.
  guard <- function(expr) tryCatch(expr, error = function(e) broken <<- broken %||% e)
  # Starts the next download, passing over any that can't be requested.
  start_next <- function() {
    while (length(waiting) && is.null(broken) && !length(blocked)) {
      row <- waiting[[1]]
      waiting <<- waiting[-1]
      if (start(row)) return(invisible())
    }
  }
  start <- function(row) {
    started <- Sys.time()
    target <- apps[row, ]
    request <- tryCatch(
      {
        check_path_ids(target)
        run$request(run$context, target)
      },
      error = function(e) e
    )
    if (inherits(request, "error")) {
      text <- squish_scrub(conditionMessage(request), run_secrets(run))
      settle(row, list(status = "failed", problem = text, retry = TRUE), started)
      return(FALSE)
    }
    place <- bundle_place(run, target)
    # A full disk or quota can stop a file being created at all.
    if (!suppressWarnings(file.create(place$part))) {
      settle(row, no_space_outcome(1024^2), started)
      return(FALSE)
    }
    end <- function(resp) {
      guard(settle(row, bundle_outcome(run, target, place, resp, request$secrets), started))
      guard(start_next())
    }
    fail <- function(message) end(simpleError(message))
    curl::multi_add(bundle_handle(request), done = end, fail = fail, data = place$part, pool = pool)
    TRUE
  }
  for (i in seq_len(min(max_active, length(queue)))) start_next()
  if (is.null(broken)) curl::multi_run(pool = pool)
  if (!is.null(broken)) {
    for (handle in curl::multi_list(pool)) curl::multi_cancel(handle)
    stop(broken)
  }
  list(again = again, blocked = blocked, waiting = waiting, saved = saved, needs = needs)
}

#' What to say when a file couldn't be written
#'
#' @format A single string.
#' @noRd
no_space_problem <- "The file couldn't be written. The disk may be full."

#' How long to leave between tries at writing to a full disk
#'
#' @format A number of seconds.
#' @noRd
space_pause <- 15

#' The outcome of a download there wasn't room for
#'
#' @param needs The bytes it needs.
#' @return A list, as `bundle_outcome()` returns.
#' @noRd
no_space_outcome <- function(needs) {
  list(status = "failed", problem = no_space_problem, no_space = TRUE, needs = needs)
}

#' Wait until there is room for a number of bytes
#'
#' Storage that grows when needed may report less space than it can give, so
#' the space is asked for by writing rather than by reading what is free.
#' Always waits once, so a disk that keeps filling isn't tried without end.
#'
#' @param run The run's state.
#' @param needs The bytes needed.
#' @param limit The longest to wait, in seconds.
#' @return The seconds waited, `limit` or more if there still isn't room.
#' @noRd
wait_for_space <- function(run, needs, limit) {
  if (!run$quiet) cli::cli_text("Waiting for disk space in {.path {run$dir}}, for up to {round(limit)} seconds.")
  start <- proc.time()[["elapsed"]]
  repeat {
    Sys.sleep(space_pause)
    room <- can_write(run$dir, needs)
    waited <- proc.time()[["elapsed"]] - start
    if (room && waited < limit) return(waited)
    if (waited >= limit) return(waited)
  }
}

#' Whether a number of bytes can be written to a folder
#'
#' Writes them and removes them. They are random, as storage may compress
#' zeros away and not grow. Each write is checked by the file's size, as a
#' failed one isn't always reported.
#'
#' @param dir The folder.
#' @param bytes How many.
#' @return `TRUE` or `FALSE`.
#' @noRd
can_write <- function(dir, bytes) {
  path <- file.path(dir, "space-check.part")
  on.exit(unlink(path))
  if (!suppressWarnings(file.create(path))) return(FALSE)
  block <- 8 * 1024^2
  done <- 0
  while (done < bytes) {
    n <- min(block, bytes - done)
    con <- suppressWarnings(tryCatch(file(path, "ab"), error = function(e) NULL))
    if (is.null(con)) return(FALSE)
    suppressWarnings(tryCatch(writeBin(openssl::rand_bytes(n), con), error = function(e) NULL))
    suppressWarnings(tryCatch(close(con), error = function(e) NULL))
    done <- done + n
    if (!isTRUE(file.size(path) == done)) return(FALSE)
  }
  TRUE
}

#' Secrets to redact when a request couldn't be built
#'
#' @param run The run's state.
#' @return A character vector.
#' @noRd
run_secrets <- function(run) {
  context <- run$context
  secrets <- c(context$token, context$secret, context$api_key)
  if (inherits(context, "phsdeploy_cld")) cloud_secrets(context) else as.character(secrets)
}

#' Build the curl handle for a bundle
#'
#' Redirects aren't followed, so credentials can't reach another host. The
#' body is kept exactly as sent, as decoding it would change the file. There
#' is no overall time limit, only one for a download that has stalled.
#'
#' @param request A list with `url` and `headers`.
#' @return A curl handle.
#' @noRd
bundle_handle <- function(request) {
  handle <- curl::new_handle(
    url = request$url, followlocation = FALSE, http_content_decoding = FALSE,
    pipewait = 0L, connecttimeout = 60L, low_speed_limit = 1L, low_speed_time = 120L,
    useragent = cloud_user_agent
  )
  curl::handle_setheaders(handle, .list = c(list(`Accept-Encoding` = "identity"), as.list(request$headers)))
}

#' Where a bundle goes
#'
#' A file already there is one the log doesn't vouch for, so it is kept and
#' the new one gets the run's id in its name.
#'
#' @param run The run's state.
#' @param target One row of targets.
#' @return A list with `path`, within `run$dir`, `full` and `part`.
#' @noRd
bundle_place <- function(run, target) {
  name <- if (is.na(target$app_name)) target$app_id else target$app_name
  name <- sub("^[.-]+", "", gsub("[^A-Za-z0-9._-]+", "-", name))
  stem <- paste(c(if (nzchar(name)) substr(name, 1, 150), bundle_version(target)), collapse = "-")
  path <- paste0(stem, ".", target$format)
  if (file.exists(file.path(run$dir, path))) path <- paste0(stem, "-", run$id, ".", target$format)
  full <- file.path(run$dir, path)
  list(path = path, full = full, part = paste0(full, ".part"))
}

#' Check ids are safe to use in a file name or an address
#'
#' @param target One row of targets.
#' @return `TRUE`, invisibly, or an error.
#' @noRd
check_path_ids <- function(target) {
  if (!all(grepl("^[A-Za-z0-9_-]+$", c(target$app_id, bundle_version(target))))) {
    stop("The server gave an id that isn't safe to use in a file name.", call. = FALSE)
  }
  invisible(TRUE)
}

#' Decide what a finished download came to
#'
#' Keeps the file if it is sound, and otherwise removes it. An error page is
#' written to the same place a bundle would be, so the status, the format and
#' the archive itself are all checked.
#'
#' @param run The run's state.
#' @param target One row of targets.
#' @param place Where it goes, from `bundle_place()`.
#' @param resp A curl response, or an error.
#' @param secrets Strings to redact.
#' @return A list with `status`, and `problem`, `retry`, `size`, `sha256`,
#'   `path`, `no_space` and `needs` where they apply.
#' @noRd
bundle_outcome <- function(run, target, place, resp, secrets) {
  on.exit(unlink(place$part))
  bad <- function(problem, retry = TRUE, status = "failed") {
    list(status = status, problem = problem, retry = retry)
  }
  if (inherits(resp, "error")) {
    return(bad(paste("The download failed:", squish_scrub(conditionMessage(resp), secrets))))
  }
  code <- resp$status_code
  if (code == 401L && run$server == "cld") cloud_token_cache_clear(run$context)
  if (code != 200L) {
    problem <- paste0("The server answered with status ", code, if (code %in% 300:399) ", a redirect, not followed", ".")
    # A storage link that has expired gives 403, and a new one may work.
    if (code == 403L && run$server != "sio") return(bad(problem, FALSE, "no_access"))
    return(bad(problem, retry = code >= 500L || code %in% c(401L, 403L, 408L, 429L)))
  }
  # curl gives an error if it wasn't sent everything, but not if it couldn't
  # write it, so a file shorter than was sent means the disk.
  sent <- suppressWarnings(as.numeric(curl::parse_headers_list(resp$headers)[["content-length"]]))
  held <- file.size(place$part)
  if (length(sent) == 1L && !is.na(sent) && (is.na(held) || held < sent)) return(no_space_outcome(sent))
  problem <- archive_problem(place$part, target$format)
  if (!is.null(problem)) return(bad(problem))
  sha256 <- file_sha256(place$part)
  size <- file.size(place$part)
  if (file.exists(place$full) || !file.rename(place$part, place$full)) {
    return(bad("The file couldn't be moved into place.", FALSE))
  }
  list(status = "downloaded", size = size, sha256 = sha256, path = place$path)
}

#' Find what is wrong with an archive
#'
#' Reads the whole archive, so damage anywhere in it is found. Nothing is
#' extracted.
#'
#' @param path The file.
#' @param format `"tar.gz"` or `"zip"`.
#' @return `NULL` if it is sound, otherwise what is wrong.
#' @noRd
archive_problem <- function(path, format) {
  starts <- list(tar.gz = as.raw(c(0x1f, 0x8b)), zip = as.raw(c(0x50, 0x4b, 0x03, 0x04)))[[format]]
  if (!file.exists(path) || !identical(readBin(path, "raw", length(starts)), starts)) {
    return(paste0("What was sent isn't a ", format, " file."))
  }
  check <- if (format == "tar.gz") {
    list(system_tar(), c("-tzf", shQuote(path)))
  } else {
    list(unname(Sys.which("unzip")), c("-tqq", shQuote(path)))
  }
  if (!nzchar(check[[1]])) {
    names <- tryCatch(utils::unzip(path, list = TRUE), error = function(e) NULL, warning = function(w) NULL)
    return(if (is.null(names)) "The archive can't be read.")
  }
  code <- suppressWarnings(system2(check[[1]], check[[2]], stdout = FALSE, stderr = FALSE))
  if (code != 0L) "The archive is damaged or incomplete."
}

# Log --------------------------------------------------------------------------

#' Record the end of an attempt
#'
#' @param run The run's state.
#' @param target One row of targets.
#' @param status,problem,size,sha256,path,attempt,started The row's values.
#' @return `NULL`, invisibly.
#' @noRd
bundle_finish <- function(run, target, status, problem = NULL, size = NULL, sha256 = NULL,
                          path = NULL, attempt = 0L, started = Sys.time()) {
  stamp <- function(x) format(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  row <- data.frame(
    run_id = run$id,
    target[c("server", "app_id", "app_name", "bundle_id", "revision_id", "format", "bundle_created")],
    attempt = as.integer(attempt), status = status, problem = problem %||% NA_character_,
    size_bytes = as.numeric(size %||% NA_real_), sha256 = sha256 %||% NA_character_,
    path = path %||% NA_character_, started = stamp(started), finished = stamp(Sys.time()),
    stringsAsFactors = FALSE
  )
  append_bundle_log(run$log, row, run$space_wait)
  if (!status %in% c("retrying", "waiting_for_space")) {
    run$finished <- run$finished + 1L
    run$results <- c(run$results, list(row))
  }
  if (!run$quiet) {
    name <- if (is.na(row$app_name)) row$app_id else row$app_name
    note <- if (is.na(row$problem)) "" else paste0(": ", row$problem)
    bytes <- if (is.na(row$size_bytes)) "" else paste0(", ", format_bytes(row$size_bytes))
    cli::cli_text("[{run$finished}/{run$total}] {name} {status}{bytes}{note}")
  }
  invisible()
}

#' The log's columns, with no rows
#'
#' @return A data frame.
#' @noRd
empty_bundle_log <- function() {
  text <- character()
  data.frame(
    run_id = text, server = text, app_id = text, app_name = text, bundle_id = text,
    revision_id = text, format = text, bundle_created = text, attempt = integer(),
    status = text, problem = text, size_bytes = numeric(), sha256 = text, path = text,
    started = text, finished = text, stringsAsFactors = FALSE
  )
}

#' Add a row to the log
#'
#' Line breaks are taken out of values, so each row is one line. R only warns
#' when a disk is too full to write to, so the file's size is checked, and a
#' row that isn't all there is taken off and written again once there is room.
#'
#' @param log The log's path.
#' @param row A one-row data frame.
#' @param space_wait The longest to wait for room, in seconds.
#' @return `NULL`, invisibly, or an error if the row couldn't be written.
#' @noRd
append_bundle_log <- function(log, row, space_wait = 0) {
  text <- vapply(row, is.character, logical(1))
  row[text] <- lapply(row[text], function(x) enc2utf8(gsub("[\r\n]+", " ", x)))
  row$size_bytes <- if (is.na(row$size_bytes)) NA_character_ else format(row$size_bytes, scientific = FALSE, trim = TRUE)
  before <- if (file.exists(log)) file.size(log) else 0
  quote <- function(x) ifelse(is.na(x), "", paste0("\"", gsub("\"", "\"\"", x, fixed = TRUE), "\""))
  lines <- c(if (before == 0) paste(quote(names(row)), collapse = ","), paste(quote(unlist(row)), collapse = ","))
  bytes <- charToRaw(paste0(lines, "\n", collapse = ""))
  start <- proc.time()[["elapsed"]]
  repeat {
    problem <- write_at_end(log, bytes)
    if (isTRUE(file.size(log) == before + length(bytes))) return(invisible())
    if (file.exists(log) && file.size(log) > before) truncate_file(log, before)
    if (proc.time()[["elapsed"]] - start >= space_wait) {
      cli::cli_abort(
        c("{.path {log}} couldn't be written to.", "x" = problem),
        class = c("phsdeploy_log_error", "phsdeploy_error")
      )
    }
    Sys.sleep(space_pause)
  }
}

#' Write bytes to the end of a file
#'
#' @param path The file's path.
#' @param bytes A raw vector.
#' @return `NULL`, or a string if R reported a problem. Not every problem is.
#' @noRd
write_at_end <- function(path, bytes) {
  problem <- NULL
  note <- function(cnd) problem <<- gsub("[{}]", "", conditionMessage(cnd))
  tryCatch(
    withCallingHandlers(
      {
        con <- file(path, "ab")
        tryCatch(writeBin(bytes, con), finally = close(con))
      },
      warning = function(w) {
        note(w)
        invokeRestart("muffleWarning")
      }
    ),
    error = note
  )
  problem
}

#' Cut a file down to a size
#'
#' @param path The file's path.
#' @param size The bytes to keep.
#' @return `NULL`, invisibly.
#' @noRd
truncate_file <- function(path, size) {
  con <- file(path, "r+b")
  on.exit(close(con))
  seek(con, size, rw = "write")
  truncate(con)
  invisible()
}

#' Read a log
#'
#' Every column is read as text first, so ids aren't turned into numbers.
#'
#' @param log The log's path.
#' @return A data frame, empty if there is no log.
#' @noRd
read_bundle_log <- function(log) {
  if (!file.exists(log) || file.size(log) == 0) return(empty_bundle_log())
  rows <- utils::read.csv(
    log, colClasses = "character", na.strings = "", encoding = "UTF-8", fill = TRUE, check.names = FALSE
  )
  if (!identical(names(rows), names(empty_bundle_log()))) {
    cli::cli_abort(
      "{.path {log}} isn't a log from {.fn download_bundles}.",
      class = c("phsdeploy_bad_log", "phsdeploy_error")
    )
  }
  rows$attempt <- suppressWarnings(as.integer(rows$attempt))
  rows$size_bytes <- suppressWarnings(as.numeric(rows$size_bytes))
  rows
}

#' End a log's last line, if a run was stopped part-way through it
#'
#' @param log The log's path.
#' @return `NULL`, invisibly.
#' @noRd
end_torn_line <- function(log) {
  if (!file.exists(log) || file.size(log) == 0) return(invisible())
  con <- file(log, "rb")
  on.exit(close(con))
  seek(con, file.size(log) - 1)
  if (!identical(readBin(con, "raw", 1), as.raw(0x0a))) cat("\n", file = log, append = TRUE)
  invisible()
}

#' Find an app's active bundle among those already saved
#'
#' The file is checked against the log's checksum, so a damaged or missing
#' file is downloaded again.
#'
#' @param target One row of targets.
#' @param previous The log's rows from before this run.
#' @param dir The download folder.
#' @return A row of the log, or `NULL`.
#' @noRd
saved_bundle <- function(target, previous, dir) {
  rows <- previous[
    previous$status %in% c("downloaded", "already_saved") & previous$server == target$server &
      previous$app_id == target$app_id & bundle_version(previous) %in% bundle_version(target) &
      !is.na(previous$path) & !is.na(previous$sha256), ,
    drop = FALSE
  ]
  for (i in rev(seq_len(nrow(rows)))) {
    full <- file.path(dir, rows$path[i])
    if (file.exists(full) && identical(file_sha256(full), rows$sha256[i])) return(rows[i, ])
  }
  NULL
}
