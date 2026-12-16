test_that("default Level 1 plot results match the reviewed pre-patch implementation", {
  expected <- readRDS(test_path("fixtures", "level-1-default-contract.rds"))
  f <- level1_legacy_fixture()
  expect_identical(expected$revision, "040c777bf1bf32861ddbe98a74d585a8acc96a1f")
  expect_identical(names(f$points), expected$survey_years)
  expect_identical(f$sections, expected$sections)
  expect_identical(vapply(f$points, nrow, integer(1)), expected$flowline_rows)
  expect_identical(vapply(f$stations, nrow, integer(1)), expected$station_rows)
  # Existing positional arguments and their defaults must retain their order;
  # new presentation arguments may only be appended after that prefix.
  for (name in names(expected$formals)) {
    old <- expected$formals[[name]]
    current <- formals(get(name, asNamespace("fluvgeo")))
    expect_identical(as.list(current)[seq_along(old)], as.list(old), info = name)
  }
  current <- suppressMessages(suppressWarnings(level1_default_contract(f, asNamespace("fluvgeo"))))
  for (part in names(expected$contract))
    expect_equal(current[[part]], expected$contract[[part]], tolerance = 1e-12, info = part)
})
