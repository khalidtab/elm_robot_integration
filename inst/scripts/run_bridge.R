# Start the bridge on the computer the Flex is plugged into.
#   Rscript -e 'source(system.file("scripts/run_bridge.R", package = "elmflex"))'
# The macOS background service (inst/macos) runs this file.
# Settings come from ~/.Renviron (ELABFTW_URL, ELABFTW_API_KEY, FLEX_HOST).
# FLEX_HOST=simulator runs in practice mode with a simulated robot.
library(elmflex)
# Keep the service log from growing without end: trim it to its last 5000
# lines when it passes 5 MB (launchd appends, so trimming in place is safe).
log <- path.expand("~/Library/Logs/elmflex/bridge.log")
if (isTRUE(file.size(log) > 5e6)) writeLines(utils::tail(readLines(log, warn = FALSE), 5000), log)
cfg <- bridge_config()
every <- as.numeric(Sys.getenv("ELMFLEX_EVERY", if (is_simulated(cfg)) "5" else "15"))
message(format(Sys.time()), " starting elmflex ", utils::packageVersion("elmflex"))
bridge_run(cfg, every = every)
