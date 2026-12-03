# Run the sample picker as a service on the robot computer, so students
# open it in a browser at http://localhost:3838 (eLabFTW's Flex templates
# link to it). The macOS background service (inst/macos) runs this file.
# Settings come from ~/.Renviron, like the bridge. ELMFLEX_PICKER_PORT
# changes the port. It listens on this computer only (127.0.0.1).
library(elmflex)
log <- path.expand("~/Library/Logs/elmflex/picker.log")
if (isTRUE(file.size(log) > 5e6)) writeLines(utils::tail(readLines(log, warn = FALSE), 5000), log)
port <- as.integer(Sys.getenv("ELMFLEX_PICKER_PORT", "3838"))
message(format(Sys.time()), " starting the elmflex sample picker ", utils::packageVersion("elmflex"),
        " on http://localhost:", port)
run_picker(host = "127.0.0.1", port = port, launch.browser = FALSE)
