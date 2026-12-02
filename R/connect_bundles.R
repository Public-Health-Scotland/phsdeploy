#' Posit Connect: uploading, activating and moving bundles
#'
#' These go to the Posit Connect API directly with httr2, as the functions
#' in `int_access.R` do, so any connectapi client works, including one made
#' from a visitor's session token. Every call acts with that key's
#' permissions, and Connect refuses anything the key's owner couldn't do
#' themselves.
#'
#' @name connect_bundles
#' @noRd
NULL

# Activating -------------------------------------------------------------------

#' Make an earlier bundle of a Connect item active
#'
#' Asks Connect to deploy one of the item's bundles again, which makes it the
#' active bundle, as when rolling back to an earlier version. Connect builds
#' it in the background, and this waits for that to finish. Only the item's
#' owner, a collaborator or a Connect administrator can do it, and anyone
#' else is refused with status 403.
#'
#' If the build fails, Connect keeps the bundle that was active before, so
#' the item carries on running the earlier version.
#'
#' @inheritParams list_int_content
#' @param guid The content's GUID.
#' @param bundle_id The bundle to make active, from
#'   [get_int_content_bundles()]. It must belong to `guid`.
#' @param wait How many seconds to wait for Connect to finish, at most.
#'
#' @return A list with `task_id`, `bundle_id`, `previous_bundle_id` (the
#'   bundle active before, `NA` if none) and `output`, the build's last lines
#'   of log.
#'
#'   Otherwise an error of class `phsdeploy_bad_argument` for a bad
#'   `bundle_id`, `phsdeploy_unknown_bundle` for a bundle that isn't the
#'   item's, `phsdeploy_int_http_error`, with `status`,
#'   `phsdeploy_connect_deploy_failed` when Connect couldn't build the bundle, or
#'   `phsdeploy_connect_deploy_timeout`, with `task_id`, when `wait` ran out
#'   before Connect finished. After a timeout the build carries on, and
#'   [get_int_content()] shows whether it worked.
#' @seealso [get_int_content_bundles()] to list the item's bundles, and
#'   [connect_deploy_bundle()] to move a bundle from one item to another.
#' @export
#' @examples
#' \dontrun{
#' bundles <- get_int_content_bundles(guid)
#' connect_activate_bundle(guid = guid, bundle_id = bundles$id[2])
#' }
connect_activate_bundle <- function(client = phs_connect_int(), guid, bundle_id, wait = 300) {
  check_guid(guid)
  bundle_id <- check_int_id(bundle_id, "bundle_id")
  check_wait(wait)
  item <- int_call(client, "GET", paste0("v1/content/", guid))
  known <- get_int_content_bundles(guid, client)$id
  if (!bundle_id %in% known) {
    cli::cli_abort(
      c(
        "Bundle {.val {bundle_id}} does not belong to content {.val {guid}}.",
        "i" = "It may have been removed under the server's bundle retention limit."
      ),
      class = c("phsdeploy_unknown_bundle", "phsdeploy_error")
    )
  }
  task <- int_call(client, "POST", paste0("v1/content/", guid, "/deploy"), body = list(bundle_id = bundle_id))
  task_id <- flat_chr(task$task_id)
  output <- connect_follow_task(client, task_id, wait, bundle_id)
  list(
    task_id = task_id,
    bundle_id = bundle_id,
    previous_bundle_id = flat_chr(item$bundle_id),
    output = output
  )
}

#' Follow a Connect task until it finishes
#'
#' @param client A connectapi client.
#' @param task_id The task's id.
#' @param wait How many seconds to wait, at most.
#' @param bundle_id The bundle being built, for messages.
#' @return The task's last 20 lines of output. Otherwise an error of class
#'   `phsdeploy_connect_deploy_failed` or `phsdeploy_connect_deploy_timeout`.
#' @noRd
connect_follow_task <- function(client, task_id, wait, bundle_id) {
  output <- character()
  first <- 0L
  until <- Sys.time() + wait
  repeat {
    status <- int_call(client, "GET", paste0("v1/tasks/", task_id), query = list(first = first, wait = 5))
    lines <- vapply(status$output %||% list(), flat_chr, character(1))
    output <- utils::tail(c(output, lines), 20)
    first <- as.integer(status$last %||% (first + length(lines)))
    if (isTRUE(status$finished) || Sys.time() > until) break
  }
  if (!isTRUE(status$finished)) {
    cli::cli_abort(
      c(
        "Connect is still building bundle {.val {bundle_id}} after {wait} second{?s}.",
        "i" = "The build carries on. Check the item later, or wait longer with {.arg wait}."
      ),
      class = c("phsdeploy_connect_deploy_timeout", "phsdeploy_error"),
      task_id = task_id
    )
  }
  if (!identical(as.integer(status$code %||% 0L), 0L)) {
    cli::cli_abort(
      c(
        "Connect couldn't build bundle {.val {bundle_id}}.",
        "x" = "{scrub_text(flat_chr(status$error), client$api_key)}",
        "i" = "The bundle that was active before is still active."
      ),
      class = c("phsdeploy_connect_deploy_failed", "phsdeploy_error"),
      task_id = task_id,
      output = output
    )
  }
  output
}

# Uploading --------------------------------------------------------------------

#' Upload a bundle to a Connect item, without activating it
#'
#' Adds a bundle to an existing item on Posit Connect. The item keeps
#' running its active bundle until [connect_activate_bundle()] is called with the
#' new bundle's id. The file is checked first: it must be a `.tar.gz` that
#' unpacks safely and has a `manifest.json`.
#'
#' The file is streamed rather than read into memory. The upload isn't
#' retried, as an upload that half worked could leave a second copy.
#'
#' @inheritParams connect_activate_bundle
#' @param path The bundle file, a `.tar.gz`, such as from
#'   [download_bundles()].
#'
#' @return A data frame with one row, shaped like [get_int_content_bundles()]:
#'   `id`, `active` (`FALSE`), `size` and `created_time`.
#'
#'   Otherwise an error of class `phsdeploy_no_bundle_file`,
#'   `phsdeploy_unsafe_bundle`, `phsdeploy_no_manifest` or
#'   `phsdeploy_int_http_error`, with `status` (403 when the key can't deploy
#'   to the item).
#' @export
#' @examples
#' \dontrun{
#' uploaded <- connect_upload_bundle(guid = live_guid, path = "bundle-1234.tar.gz")
#' connect_activate_bundle(guid = live_guid, bundle_id = uploaded$id)
#' }
connect_upload_bundle <- function(client = phs_connect_int(), guid, path) {
  check_guid(guid)
  check_string_arg(path, "path")
  read_bundle_manifest(path)
  record <- int_call(client, "POST", paste0("v1/content/", guid, "/bundles"), body_path = path)
  data.frame(
    id = flat_chr(record$id),
    active = isTRUE(record$active),
    size = as.numeric(record$size %||% NA_real_),
    created_time = flat_chr(record$created_time),
    stringsAsFactors = FALSE
  )
}

#' Read the manifest inside a bundle file
#'
#' Unpacks the bundle safely into a temporary folder, removed afterwards.
#'
#' @param path The bundle file.
#' @return The manifest, as from `read_manifest()`. Otherwise an error from
#'   `unpack_bundle()`.
#' @noRd
read_bundle_manifest <- function(path) {
  if (!file.exists(path)) {
    cli::cli_abort(
      "Bundle file {.file {path}} does not exist.",
      class = c("phsdeploy_no_bundle_file", "phsdeploy_error")
    )
  }
  dir <- withr::local_tempdir(pattern = "phsdeploy-manifest-")
  app_dir <- file.path(dir, "app")
  unpack_bundle(path, app_dir)
  read_manifest(file.path(app_dir, "manifest.json"))
}

# Moving -----------------------------------------------------------------------

#' Deploy a bundle from one Connect item to another
#'
#' Moves a release along a Connect server, such as from a test item to the
#' live item: downloads `from`'s bundle, uploads it to `to`, and makes it
#' active there. `to` keeps its own title, address, access list, environment
#' variables and runtime settings. Only the code and data in the bundle
#' change. Nothing is rewritten, as both items are on the same server.
#'
#' Before anything is uploaded, this checks that:
#' * `from` and `to` are different items.
#' * Your key can download from `from` and deploy to `to` (owner,
#'   collaborator or administrator on each), and `to` isn't locked.
#' * The bundle's content type (`appmode` in its manifest) matches `to`'s, so
#'   a Shiny app can't replace a Quarto document. An item never deployed
#'   takes any type.
#'
#' It also compares the names of the items' environment variables (never
#' their values). A name `from` has and `to` lacks gives a warning of class
#' `phsdeploy_env_mismatch`, not an error, as a live item may rightly differ.
#'
#' Each step is announced with a message of class `phsdeploy_progress`, as
#' [deploy_bundle()] does, with `step` one of `"check"`, `"download"`,
#' `"upload"`, `"activate"`, `"verify"` or `"done"`.
#'
#' @inheritParams list_int_content
#' @param from The GUID of the item to take the bundle from.
#' @param to The GUID of the item to deploy it to. It must already exist.
#' @param bundle_id The bundle of `from` to deploy, or `NULL` for its active
#'   bundle.
#' @param wait How many seconds to wait for Connect to build the bundle on
#'   `to`, at most.
#'
#' @return A list describing the deploy: `from` (a list with `server`,
#'   `guid`, `bundle_id` and `sha256`), `to` (a list with `server` and
#'   `guid`), `bundle_id` (the new bundle on `to`), `previous_bundle_id`
#'   (what `to` ran before, for rolling back with [connect_activate_bundle()]),
#'   `env_missing` (variable names `to` lacks), `content_url`, `task_id`,
#'   `started` and `finished` (UTC, ISO 8601).
#'
#'   Otherwise an error of class `phsdeploy_error`, more exactly:
#'   `phsdeploy_bad_argument` (the same item twice), `phsdeploy_forbidden`
#'   (with `end`, `"from"` or `"to"`), `phsdeploy_locked`,
#'   `phsdeploy_app_mode_mismatch`, `phsdeploy_no_bundle`,
#'   `phsdeploy_unknown_bundle`, `phsdeploy_int_http_error`,
#'   `phsdeploy_connect_deploy_failed` or `phsdeploy_connect_deploy_timeout`. After
#'   a failed build `to` still runs its previous bundle, and the uploaded
#'   bundle stays on `to`, unused.
#' @seealso [connect_permissions()] to find out beforehand what your key can do.
#' @export
#' @examples
#' \dontrun{
#' moved <- connect_deploy_bundle(from = test_guid, to = live_guid)
#' moved$previous_bundle_id # to roll back if needed
#' }
connect_deploy_bundle <- function(client = phs_connect_int(), from, to, bundle_id = NULL, wait = 300) {
  check_guid(from)
  check_guid(to)
  check_wait(wait)
  if (identical(tolower(from), tolower(to))) {
    cli::cli_abort(
      "{.arg from} and {.arg to} are the same item.",
      class = c("phsdeploy_bad_argument", "phsdeploy_error")
    )
  }
  if (!is.null(bundle_id)) bundle_id <- check_int_id(bundle_id, "bundle_id")
  started <- utc_now()

  deploy_progress("check", "Checking your access to both items.")
  me <- connect_me(client)
  source <- int_call(client, "GET", paste0("v1/content/", from))
  target <- int_call(client, "GET", paste0("v1/content/", to))
  check_connect_can(me, source, "download", "from")
  check_connect_can(me, target, "deploy", "to")

  work <- withr::local_tempdir(pattern = "phsdeploy-int-deploy-")
  deploy_progress("download", paste("Downloading the bundle of", from))
  bundle <- download_bundle(from, dir = work, bundle_id = bundle_id, client = client)
  manifest <- read_bundle_manifest(bundle$path)
  check_app_modes(manifest, target)

  env_missing <- setdiff(connect_env_names(client, from), connect_env_names(client, to))
  if (length(env_missing)) {
    cli::cli_warn(
      c(
        "{.val {to}} lacks environment variable{?s} that {.val {from}} has: {.val {env_missing}}.",
        "i" = "Add any the app needs to the target's environment variables."
      ),
      class = "phsdeploy_env_mismatch",
      env_missing = env_missing
    )
  }

  deploy_progress("upload", paste("Uploading bundle", bundle$bundle_id, "to", to))
  uploaded <- connect_upload_bundle(client, to, bundle$path)
  deploy_progress("activate", paste("Building bundle", uploaded$id, "on", to))
  activated <- connect_activate_bundle(client, to, uploaded$id, wait = wait)

  deploy_progress("verify", "Checking the new bundle is active.")
  after <- int_call(client, "GET", paste0("v1/content/", to))
  if (!identical(flat_chr(after$bundle_id), uploaded$id)) {
    cli::cli_abort(
      "Bundle {.val {uploaded$id}} was built, but {.val {to}} has {.val {flat_chr(after$bundle_id)}} active.",
      class = c("phsdeploy_connect_deploy_failed", "phsdeploy_error"),
      task_id = activated$task_id
    )
  }
  deploy_progress("done", paste("Deployed bundle", bundle$bundle_id, "of", from, "to", to, "as bundle", uploaded$id))

  list(
    from = list(server = "int", guid = from, bundle_id = bundle$bundle_id, sha256 = bundle$sha256),
    to = list(server = "int", guid = to),
    bundle_id = uploaded$id,
    previous_bundle_id = flat_chr(target$bundle_id),
    env_missing = env_missing,
    content_url = flat_chr(after$content_url),
    task_id = activated$task_id,
    started = started,
    finished = utc_now()
  )
}

#' Check two items' content types match
#'
#' @param manifest The bundle's manifest.
#' @param target The target item's record.
#' @return `TRUE`, invisibly. Otherwise an error of class
#'   `phsdeploy_app_mode_mismatch`.
#' @noRd
check_app_modes <- function(manifest, target) {
  bundle_mode <- flat_chr(manifest$metadata$appmode)
  target_mode <- flat_chr(target$app_mode)
  if (is.na(target_mode) || target_mode %in% c("unknown", "")) {
    return(invisible(TRUE))
  }
  if (!identical(bundle_mode, target_mode)) {
    cli::cli_abort(
      c(
        "The bundle is {.val {bundle_mode}} content, but the target is {.val {target_mode}}.",
        "i" = "Deploy it to an item of the same type."
      ),
      class = c("phsdeploy_app_mode_mismatch", "phsdeploy_error")
    )
  }
  invisible(TRUE)
}

#' The names of a Connect item's environment variables
#'
#' Connect lists names only, never values.
#'
#' @param client A connectapi client.
#' @param guid The item's GUID.
#' @return A character vector.
#' @noRd
connect_env_names <- function(client, guid) {
  names <- int_call(client, "GET", paste0("v1/content/", guid, "/environment"))
  as.character(unlist(names %||% list()))
}

#' Check a wait in seconds
#'
#' @param wait The value to check.
#' @param call The environment of the calling function, shown in the error.
#' @return `wait`, invisibly. Otherwise an error of class
#'   `phsdeploy_bad_argument`.
#' @noRd
check_wait <- function(wait, call = rlang::caller_env()) {
  if (!is.numeric(wait) || length(wait) != 1L || is.na(wait) || wait < 0) {
    cli::cli_abort(
      "{.arg wait} must be a number of seconds, 0 or more.",
      class = c("phsdeploy_bad_argument", "phsdeploy_error"),
      call = call
    )
  }
  invisible(wait)
}

#' The time now, in UTC, as ISO 8601 text
#'
#' @return A string such as `"2026-12-01T21:00:00Z"`.
#' @noRd
utc_now <- function() {
  format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}
