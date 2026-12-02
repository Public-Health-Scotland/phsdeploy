# Check 16: deploy a bundle from one internal item to another, then roll back.
#
# Publishes a second copy of the basic test app (data version 1) as the
# "live" item, publishes data version 2 to the basic app from check 2 as the
# "test" item, then moves test's bundle to live with connect_deploy_bundle(). It
# checks live now runs the new bundle, keeps its own title, and that rolling
# back with connect_activate_bundle() makes the old bundle active again.
#
# Needs: 02-publish-internal.R.
#
# Changes: creates one item on internal Connect (recorded as
# `int_live_guid`, removed by 14-delete.R once that check lists it) and adds
# bundles to the basic test app.

source("checks/_helpers.R")

client <- phs_connect_int()
test_guid <- check_need("int_basic_guid", "02-publish-internal.R")
live_title <- paste(check_title_prefix, "live", check_stamp())

check_confirm(paste("publish", live_title, "and deploy the basic test app's bundle to it"))

check_step("Publish the live item, and a new version of the test item")
live_guid <- check_quietly(
  "Publish the live item",
  check_publish_internal(client, "basic-shiny", live_title, data_version = 1, save_as = "int_live_guid")
)
check_quietly(
  "Publish data version 2 to the test item",
  check_publish_internal(client, "basic-shiny", "unused", data_version = 2, guid = test_guid)
)
before <- get_int_content(live_guid, client)
check_ok("Live is {.val {live_guid}}, running bundle {before$bundle_id}.")

check_step("Deploy test's active bundle to live")
moved <- check_quietly("Deploy test to live", connect_deploy_bundle(client, from = test_guid, to = live_guid))
after <- get_int_content(live_guid, client)
if (!identical(after$bundle_id, moved$bundle_id)) stop("Live isn't running the new bundle.")
if (!identical(moved$previous_bundle_id, before$bundle_id)) stop("The previous bundle isn't the one live ran before.")
if (!identical(after$title, live_title)) stop("Live's title changed.")
check_ok("Live runs bundle {moved$bundle_id} (from test's {moved$from$bundle_id}). Its title is unchanged.")

check_step("Refuse to deploy an item to itself")
refused <- tryCatch(connect_deploy_bundle(client, from = live_guid, to = live_guid), phsdeploy_bad_argument = function(e) TRUE)
if (!isTRUE(refused)) stop("Deploying an item to itself wasn't refused.")
check_ok("Refused.")

check_step("Roll live back")
check_quietly("Roll back", connect_activate_bundle(client, live_guid, moved$previous_bundle_id))
back <- get_int_content(live_guid, client)
if (!identical(back$bundle_id, before$bundle_id)) stop("Live isn't running its earlier bundle.")
check_ok("Live runs bundle {back$bundle_id} again.")

check_done(16)
