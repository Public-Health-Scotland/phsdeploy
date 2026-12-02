#' What a credential can do
#'
#' phsdeploy always acts with the credential it is given, so these say what
#' the person behind that credential could do on the server themselves. An
#' app built on phsdeploy, such as the PHS Connect Hub, can use them to offer
#' only the actions that will work, and to explain why the others won't.
#'
#' They are a courtesy, not a guard: the server checks every request again,
#' and a role can change between asking and acting.
#'
#' @name permissions
#' @noRd
NULL

#' The actions permissions are reported for, in order
#'
#' * `view`: see the item and its settings.
#' * `download`: download its bundles.
#' * `deploy`: upload and activate a bundle.
#' * `set_access`: change who can see it.
#' * `delete`: delete it.
#'
#' @format A character vector.
#' @noRd
permission_actions <- c("view", "download", "deploy", "set_access", "delete")

# Posit Connect ----------------------------------------------------------------

#' Who the key belongs to on Posit Connect
#'
#' @inheritParams list_int_content
#' @return A list with `guid`, `username`, `email`, `user_role` (`viewer`,
#'   `publisher` or `administrator`) and `locked` (logical). Otherwise an
#'   error of class `phsdeploy_int_http_error`.
#' @export
#' @examples
#' \dontrun{
#' connect_me()$user_role
#' }
connect_me <- function(client = phs_connect_int()) {
  me <- int_call(client, "GET", "v1/user")
  list(
    guid = flat_chr(me$guid),
    username = flat_chr(me$username),
    email = flat_chr(me$email),
    user_role = flat_chr(me$user_role),
    locked = isTRUE(me$locked)
  )
}

#' What your key can do to a Connect item
#'
#' Worked out from your role on the server and your relationship to the item,
#' with the same rules Connect applies:
#'
#' | Action | Who |
#' | --- | --- |
#' | `view` | anyone the item is shared with, and administrators |
#' | `download`, `deploy` | the owner, collaborators and administrators |
#' | `set_access` | the owner, collaborators and administrators |
#' | `delete` | the owner and administrators |
#'
#' A locked item refuses `deploy`, `set_access` and `delete` for everyone.
#'
#' @inheritParams connect_activate_bundle
#' @param me Who the key belongs to, from [connect_me()]. Pass it when checking
#'   many items, to save asking each time.
#'
#' @return A data frame with one row per action: `action`, `allowed`
#'   (logical) and `reason` (empty when allowed, otherwise a sentence for the
#'   person, saying why not).
#'
#'   Otherwise an error of class `phsdeploy_int_http_error` (404 when the key
#'   can't see the item at all).
#' @seealso [connect_permissions_frame()] for every item in a listing at once.
#' @export
#' @examples
#' \dontrun{
#' perms <- connect_permissions(guid = guid)
#' perms$allowed[perms$action == "deploy"]
#' }
connect_permissions <- function(client = phs_connect_int(), guid, me = connect_me(client)) {
  check_guid(guid)
  item <- int_call(client, "GET", paste0("v1/content/", guid))
  connect_rules(me$user_role, flat_chr(item$app_role), isTRUE(item$locked))
}

#' What your key can do to every item in a listing
#'
#' Adds one logical column per action to a listing from [list_int_content()],
#' worked out from the listing alone, so a page of hundreds of items needs no
#' further requests. The listing has no `locked` field, so a locked item shows
#' as changeable here; [connect_permissions()] reads it.
#'
#' @param items A data frame from [list_int_content()].
#' @param me Who the key belongs to, from [connect_me()].
#' @return `items`, with `can_view`, `can_download`, `can_deploy`,
#'   `can_set_access` and `can_delete` added.
#' @export
#' @examples
#' \dontrun{
#' client <- phs_connect_int()
#' items <- connect_permissions_frame(list_int_content(client), connect_me(client))
#' items[items$can_deploy, "title"]
#' }
connect_permissions_frame <- function(items, me) {
  if (!is.data.frame(items) || !"app_role" %in% names(items)) {
    cli::cli_abort(
      "{.arg items} must be a data frame from {.fn list_int_content}.",
      class = c("phsdeploy_bad_argument", "phsdeploy_error")
    )
  }
  for (action in permission_actions) {
    items[[paste0("can_", action)]] <- vapply(items$app_role, function(role) {
      rules <- connect_rules(me$user_role, role, locked = FALSE)
      rules$allowed[rules$action == action]
    }, logical(1), USE.NAMES = FALSE)
  }
  items
}

#' Connect's permission rules
#'
#' @param user_role The key's role on the server.
#' @param app_role The key's relationship to the item: `owner`, `editor`,
#'   `viewer` or `none`.
#' @param locked Whether the item is locked.
#' @return A data frame of `action`, `allowed` and `reason`.
#' @noRd
connect_rules <- function(user_role, app_role, locked) {
  admin <- identical(user_role, "administrator")
  owner <- identical(app_role, "owner")
  editor <- owner || identical(app_role, "editor")
  viewer <- editor || identical(app_role, "viewer")
  allowed <- c(
    view = admin || viewer,
    download = admin || editor,
    deploy = (admin || editor) && !locked,
    set_access = (admin || editor) && !locked,
    delete = (admin || owner) && !locked
  )
  relation <- switch(app_role %||% "none",
    owner = "You own this item",
    editor = "You're a collaborator on this item",
    viewer = "You can only view this item",
    "You have no access to this item"
  )
  reason <- ifelse(
    allowed, "",
    ifelse(
      locked & names(allowed) %in% c("deploy", "set_access", "delete"),
      "The item is locked on Connect, so it can't be changed until it's unlocked.",
      paste0(relation, ". ", c(
        view = "Ask its owner to share it with you.",
        download = "Downloading needs its owner or a collaborator.",
        deploy = "Deploying needs its owner or a collaborator.",
        set_access = "Changing access needs its owner or a collaborator.",
        delete = "Deleting needs its owner."
      )[names(allowed)])
    )
  )
  data.frame(action = names(allowed), allowed = unname(allowed), reason = unname(reason), stringsAsFactors = FALSE)
}

#' Stop unless the key can do an action to a Connect item
#'
#' @param me Who the key belongs to, from `connect_me()`.
#' @param item The item's record from the API.
#' @param action A name from `permission_actions`.
#' @param end Which end of a move this is, `"from"` or `"to"`.
#' @return `TRUE`, invisibly. Otherwise an error of class
#'   `phsdeploy_forbidden` or `phsdeploy_locked`, with `end`.
#' @noRd
check_connect_can <- function(me, item, action, end) {
  rules <- connect_rules(me$user_role, flat_chr(item$app_role), isTRUE(item$locked))
  rule <- rules[rules$action == action, , drop = FALSE]
  if (!rule$allowed) {
    locked <- isTRUE(item$locked) && action %in% c("deploy", "set_access", "delete")
    cli::cli_abort(
      c("You can't {action} {.val {flat_chr(item$guid)}} ({.arg {end}}).", "x" = "{rule$reason}"),
      class = c(if (locked) "phsdeploy_locked" else "phsdeploy_forbidden", "phsdeploy_error"),
      end = end
    )
  }
  invisible(TRUE)
}

# Connect Cloud ----------------------------------------------------------------

#' The Connect Cloud permission each action needs
#'
#' Only `content:update` is confirmed so far, as phsdeploy already relies on
#' it for downloads. An action mapped to `NA` is reported as unknown until
#' check 17 has shown the permission's name.
#'
#' @format A named character vector.
#' @noRd
cloud_action_permissions <- c(
  view = NA_character_,
  download = "content:update",
  deploy = "content:update",
  set_access = NA_character_,
  delete = NA_character_
)

#' What your credential can do to a Connect Cloud item
#'
#' Read from the permissions Connect Cloud lists on the item for the
#' credential. `view` is allowed whenever the item can be read at all.
#'
#' Connect Cloud's names for some permissions aren't confirmed yet. For
#' those actions `allowed` is `NA`, and `permissions` in the result lists the
#' names Cloud gave, so they can be mapped.
#'
#' @param cld A Connect Cloud connection from [phs_connect_cld()].
#' @param cloud_id The Cloud item's id.
#' @return A data frame with one row per action: `action`, `allowed`
#'   (logical, `NA` when not yet known) and `reason`, with an attribute
#'   `permissions`, the names Cloud listed.
#'
#'   Otherwise an error of class `phsdeploy_missing_item` when the item can't
#'   be found, or `phsdeploy_cloud_http_error`.
#' @export
#' @examples
#' \dontrun{
#' cloud_permissions(phs_connect_cld(), cloud_id)
#' }
cloud_permissions <- function(cld, cloud_id) {
  check_cld(cld)
  check_content_id(cloud_id)
  item <- cloud_get_content(cld, cloud_id)
  if (is.null(item)) abort_missing_item(cloud_id)
  granted <- as.character(unlist(item$permissions %||% list()))
  allowed <- vapply(names(cloud_action_permissions), function(action) {
    if (action == "view") return(TRUE)
    needed <- cloud_action_permissions[[action]]
    if (is.na(needed)) NA else needed %in% granted
  }, logical(1))
  reason <- ifelse(
    is.na(allowed), "Not known yet: Connect Cloud's name for this permission hasn't been confirmed.",
    ifelse(allowed, "", "Your Connect Cloud credential isn't a collaborator on this item.")
  )
  out <- data.frame(action = names(allowed), allowed = unname(allowed), reason = unname(reason), stringsAsFactors = FALSE)
  attr(out, "permissions") <- granted
  out
}
