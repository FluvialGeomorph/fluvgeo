test_that("the standard Level 1 Word report renders real legacy inputs offline", {
  level1_legacy_fixture()
  root <- tempfile("level 1 report "); dir.create(root)
  withr::defer(unlink(root, recursive = TRUE))
  # Elevation settings intentionally omitted: this is an existing default call.
  expect_no_error(level1_render_legacy_in_child("level_1_report", root))
  output <- file.path(root, "Cole_Creek_R1_level_1_report.docx")
  expect_true(file.exists(output))
  expect_gt(file.info(output)$size, 0)
  entries <- utils::unzip(output, list = TRUE)$Name
  expect_true("word/document.xml" %in% entries)
  expect_gte(sum(grepl("^word/media/", entries)), 9L)
})
