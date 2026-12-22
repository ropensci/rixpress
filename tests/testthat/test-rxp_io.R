test_that(".rxp_prefetch_url_hash validates url", {
  expect_error(
    .rxp_prefetch_url_hash(character(0)),
    "non-empty character scalar"
  )
  expect_error(
    .rxp_prefetch_url_hash(c("a", "b")),
    "non-empty character scalar"
  )
  expect_error(
    .rxp_prefetch_url_hash(""),
    "non-empty character scalar"
  )
  expect_error(
    .rxp_prefetch_url_hash(1),
    "non-empty character scalar"
  )
})
