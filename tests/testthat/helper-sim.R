# The simulated Flex answers the bridge's robot calls; eLabFTW is the fake.

sim_world <- function(...) {
  w <- fake_world()
  w$experiments[["100"]]$items_links <- list(list(entityid = 10), list(entityid = 11), list(entityid = 12))
  sim <- flex_simulator(play_after = 10, step_seconds = 1, ...)
  t <- 1e6
  sim$clock <- function() t
  fake <- fake_handler(w)
  httr2::local_mocked_responses(function(req) sim$handler(req) %||% fake(req), env = parent.frame())
  list(w = w, sim = sim, at = function(x) t <<- 1e6 + x)
}
