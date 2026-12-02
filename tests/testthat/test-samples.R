test_that("extra fields are read from eLabFTW metadata", {
  md <- '{"extra_fields":{"Well":{"type":"text","value":"B3"},"Volume (uL)":{"type":"number","value":"20"}}}'
  expect_equal(extra_fields(md), list(Well = "B3", `Volume (uL)` = "20"))
  expect_equal(extra_fields(NULL), list())
  expect_equal(extra_fields(""), list())
})

test_that("samples without a well get the next free one, in column order", {
  items <- list(
    list(id = 1, title = "a", metadata = NULL),
    list(id = 2, title = "b", metadata = '{"extra_fields":{"Well":{"value":"A1"}}}'),
    list(id = 3, title = "c", metadata = NULL)
  )
  df <- samples_table(items)
  expect_equal(df$Well, c("B1", "A1", "C1"))
  expect_equal(df$elab_id, 1:3)
})

test_that("two samples in one well is an error", {
  items <- list(
    list(id = 1, title = "a", metadata = '{"extra_fields":{"Well":{"value":"A1"}}}'),
    list(id = 2, title = "b", metadata = '{"extra_fields":{"Well":{"value":"A1"}}}')
  )
  expect_error(samples_table(items), "share a well")
})

test_that("experiment needs exactly one protocol item", {
  w <- fake_world()
  httr2::local_mocked_responses(fake_handler(w))
  cfg <- test_cfg()
  exp <- w$experiments[["100"]]
  exp$items_links <- list(list(entityid = 11))
  expect_error(experiment_samples(cfg, exp), "exactly one linked 'Flex protocol'")
})
