# Refresh the connector sources: rebuild every connector in connectors/ whose input changed since its last build.
#
# The running app also checks the connectors every 30 s and rebuilds changed ones itself, so this script is needed
# only to refresh while the app is closed, to force a rebuild, or to refresh large or remote sources on a schedule
# (cron or launchd) outside the app.
#
#   Rscript scripts/refresh_sources.R            # changed sources only
#   Rscript scripts/refresh_sources.R --force    # every source
#   Rscript scripts/refresh_sources.R --watch 60 # keep running, checking every 60 s
#
# Output: app/data/sources/<id>.rds per connector. See README.md, Section 7.

source("R/connectors.R")
source("R/region.R")
# The grid and time axis: app/data/env.rds when the environmental build has been run, else config/region.yml.
AG <- app_grid(".")
out_dir <- file.path("app", "data", "sources")
args <- commandArgs(trailingOnly = TRUE)
force <- "--force" %in% args
watch <- if ("--watch" %in% args) as.numeric(args[which(args == "--watch") + 1] %||% 60) else NA

run <- function(force) {
  r <- refresh_sources("connectors", AG$grid, AG$months, out_dir, force = force)
  stamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  if (!nrow(r)) message(stamp, "  no connectors in connectors/")
  for (i in seq_len(nrow(r))) if (r$action[i] != "unchanged" || is.na(watch))
    message(sprintf("%s  %-28s %-9s %s", stamp, r$id[i], r$action[i], r$message[i]))
}
run(force)
if (!is.na(watch)) repeat { Sys.sleep(watch); run(FALSE) }
