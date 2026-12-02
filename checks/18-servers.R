# Check 18: the servers and accounts phsdeploy knows, and that each works.
#
# Lists every server set up with add_server() or by environment variables,
# then connects to each one that has a credential and says who it is as.
#
# Needs: at least one server, from the PHSDEPLOY_* variables or add_server().
#
# Changes: nothing.

source("checks/_helpers.R")

check_step("Servers and accounts")
servers <- list_servers()
if (!nrow(servers)) stop("No servers set up. Use add_server() and set_credential(), or the PHSDEPLOY_* variables.")
print(servers)
check_ok("{nrow(servers)} known, {sum(servers$credential)} with a credential.")

for (name in servers$name[servers$credential]) {
  check_step(paste("Connect to", name))
  found <- check_server(name)
  check_ok("Connected as {.val {found$who}}.")
}

check_done(18)
