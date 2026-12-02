# Check 17: what your credentials can do.
#
# Lists your role on internal Connect, your permissions on the basic test
# app, and the permissions across your whole listing. On Connect Cloud, it
# prints the permission names Cloud gives for the basic app's Cloud item, so
# the actions phsdeploy can't yet map (`NA` in `allowed`) can be added to
# `cloud_action_permissions`.
#
# Run it once with a publisher's credentials and once with a viewer's, if you
# can, to see refusals and their reasons.
#
# Needs: 02-publish-internal.R, and for Cloud an item recorded by
# 06-deploy-private.R.
#
# Changes: nothing.

source("checks/_helpers.R")

client <- phs_connect_int()
guid <- check_need("int_basic_guid", "02-publish-internal.R")

check_step("Who you are on internal Connect")
me <- connect_me(client)
check_ok("{.val {me$username}}, with role {.val {me$user_role}}.")

check_step("Your permissions on the basic test app")
perms <- connect_permissions(client, guid, me = me)
print(perms)
if (!all(perms$allowed[perms$action %in% c("view", "download", "deploy")])) stop("You published it, so you should be able to view, download and deploy it.")
check_ok("View, download and deploy are allowed, as its publisher.")

check_step("Permissions across your listing")
items <- connect_permissions_frame(list_int_content(client), me)
check_ok("You can deploy to {sum(items$can_deploy)} of {nrow(items)} item{?s} you can see.")

cloud_id <- check_state()[["cloud_basic_id"]]
if (!is.null(cloud_id)) {
  check_step("Your permissions on the Cloud item")
  cld <- phs_connect_cld()
  cloud_perms <- cloud_permissions(cld, cloud_id)
  print(cloud_perms)
  cli::cli_inform("Cloud listed: {.val {attr(cloud_perms, 'permissions')}}")
  check_ok("Read. Map any names above to actions still showing NA.")
}

check_done(17)
