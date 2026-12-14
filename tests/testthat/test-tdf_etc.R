test_that("as_tdf_long works", {
  dat <- readRDS(test_path("testdata", "gdp_headline_split.rds"))

  chk <- tdf_conformity_with_headline_split(dat)

  expect_true(chk$check)
  expect_equal(chk$from_layer, "early_industry")
  expect_equal(chk$indicator_name, "GVA")

  tdl <- as_tdf_long(dat)

  # Basic conversion check
  expect_equal(
    tdl$meta.disaggregation_group |> unique() |> sort(),
    c("early_industry", "indicator")
  )

})
