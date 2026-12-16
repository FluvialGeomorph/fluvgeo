test_that("Level 1 b preserves its Word default with real legacy inputs offline", {
  level1_legacy_fixture()
  root <- tempfile("level 1 b report "); dir.create(root)
  withr::defer(unlink(root, recursive = TRUE))
  expect_no_error(level1_render_legacy_in_child("level_1_report_b", root))
  output <- file.path(root, "Cole_Creek_R1_level_1_report_b.docx")
  expect_true(file.exists(output))
  expect_gt(file.info(output)$size, 0)
  entries <- utils::unzip(output, list = TRUE)$Name
  expect_true("word/document.xml" %in% entries)
  expect_gte(sum(grepl("^word/media/", entries)), 6L)
})
