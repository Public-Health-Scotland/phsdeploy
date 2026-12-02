# phsdeploy (development version)

* New `connect_deploy_bundle()` deploys a bundle from one Posit Connect item to another on the same server, such as from test to live. It checks your access to both items, that the content types match and that the target isn't locked before uploading anything, warns when the target lacks an environment variable the source has, and returns the bundle the target ran before, for rolling back.
* New `connect_upload_bundle()` adds a bundle to a Connect item without making it active.
* New `connect_activate_bundle()` makes an earlier bundle of a Connect item active, to roll back. It checks the bundle is the item's first, returns the bundle active before, and raises `phsdeploy_connect_deploy_timeout` if Connect is still building when `wait` runs out.
* New `connect_me()`, `connect_permissions()`, `connect_permissions_frame()` and `cloud_permissions()` say what a credential can do to an item, with a reason for each refusal, so an app can offer only the actions that will work.
* `download_bundles()` gains `bundle_ids`, to save a chosen bundle of each internal app rather than its active one.
* New `add_server()`, `set_credential()`, `list_servers()`, `check_server()`, `remove_server()` and `server_config()` set up named Posit Connect servers and Connect Cloud and shinyapps.io accounts, so you can use several of each, such as a live and a UAT Connect server. Settings go in a YAML file (`servers_path()`), credentials in the keyring or `.Renviron`. A server marked `publishing = FALSE` is one tools should never publish to. The `PHSDEPLOY_INT_*`, `PHSDEPLOY_CLD_*` and `PHSDEPLOY_SIO_*` variables keep working, as servers named `int`, `cld` and `sio`, and `phsdeploy_config()` uses each product's default server when they aren't set.
* New checks: `16-connect-to-connect.R`, `17-permissions.R` and `18-servers.R`.
* New `download_bundles()` saves the active bundles of one app, several or every app on a server, several at once, checking each file and logging every attempt to a CSV file that can be joined to another source. Running it again resumes, and never overwrites. It waits for disk space on storage that grows only once it is needed. It works for shinyapps.io and internal Connect, and, as an experiment, for Connect Cloud, where it saves the source snapshot behind the website's Download Source button.
* New `bundle_changes()` finds the apps deployed since their bundles were saved, without downloading anything.
* `app_sizes()` no longer follows redirects with internal Connect's key.
* New `app_sizes()` finds the size of apps on a server, read only, to size the storage for archiving or moving them. It takes one app or several, by id or name, or sizes every app, and gives each app's size compressed, as stored, and unpacked. It works for shinyapps.io and internal Connect, choosing the right way for each, and says so plainly for Connect Cloud, whose API doesn't report sizes yet. In an interactive session it prints a summary, which `app_sizes_summary()` also gives.
* New `sio_list_apps()` lists the apps on the shinyapps.io account, read only, while they move to Connect Cloud. It reads `PHSDEPLOY_SIO_ACCOUNT`, `PHSDEPLOY_SIO_TOKEN` and `PHSDEPLOY_SIO_SECRET`, through `phsdeploy_config("sio")`, or takes values from `phsdeploy_sio_config()`.
* New `int_list_people()` lists an internal item's owner and access list, with each user's and group's name.
* New `int_list_users()` lists every internal Connect user, for choosing people by name or email. Check 12 lists them too.
* New check: `15-shinyapps.R`.

# phsdeploy 0.1.0

* Connecting to Connect Cloud no longer uses rsconnect. `phs_connect_cld()` only checks the credential and looks up the account through the API, so a connection is safe to use in a Shiny app serving several people. `deploy_bundle()` registers with rsconnect itself, in a temporary folder, and deleting uses the API.
* `phsdeploy_int_config()` and `phsdeploy_cld_config()` build a configuration from values instead of environment variables.
* New functions for internal Connect: `list_int_content()`, access lists (`int_list_access()`, `int_add_group_access()`, `int_remove_access()`), groups (`int_find_group()`, `int_group_members()`) and tags (`int_list_tags()`, `int_content_tags()`, `int_add_tag()`, `int_remove_tag()`). `get_int_content()` gains `app_role`.
* New functions for Connect Cloud users and collaborators: `cloud_me()`, `cloud_list_users()`, `cloud_list_collaborators()`, `cloud_add_collaborator()`, `cloud_remove_collaborator()`, `cloud_sync_collaborators()` and `match_cloud_users()`.
* The Cloud item functions are exported: `cloud_list_content()`, `cloud_get_content()`, `cloud_set_access()`, `cloud_private_link()`, `cloud_set_private_link()`, `cloud_rename_address()`, `cloud_delete_content()`, `cloud_list_domains()` and `cloud_public_url()`. New `cloud_set_details()` changes a title or description. `cloud_delete_content()` now refuses unless `confirm = TRUE`.
* `deploy_bundle()` gains `collaborators`, and announces each step with a `phsdeploy_progress` message.
* New checks: `12-internal-handover.R` and `13-cloud-collaborators.R`. The delete check is now `14-delete.R`.
