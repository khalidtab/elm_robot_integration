# One health check of the robot Mac (bridge, picker, eLabFTW, robot,
# backup, disk). The LaunchAgent org.elmflex.health runs this every minute
# from ~/Library/Application Support/elmflex, the bridge's folder. It
# writes health.json and menubar.txt there (read by the menu-bar icon) and
# shows a banner in eLabFTW while the bridge is down.
# Settings come from ~/.Renviron, like the bridge.
suppressPackageStartupMessages(library(elmflex))
stale <- as.numeric(Sys.getenv("ELMFLEX_STALE_AFTER", "300"))
res <- elmflex_health(stale_after = stale)
if (interactive() || nzchar(Sys.getenv("ELMFLEX_HEALTH_VERBOSE"))) print(res$checks, row.names = FALSE)
