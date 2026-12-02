# Start the bridge on the computer the Flex is plugged into.
#   Rscript -e 'source(system.file("scripts/run_bridge.R", package = "elmflex"))'
# Settings come from ~/.Renviron (ELABFTW_URL, ELABFTW_API_KEY, FLEX_HOST).
library(elmflex)
bridge_run(bridge_config(), every = 15)
