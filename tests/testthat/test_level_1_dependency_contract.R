test_that("namespace imports are required dependencies rather than stale optional imports", {
  metadata <- utils::packageDescription("fluvgeo")
  declared <- paste(c(metadata$Imports, metadata$Depends), collapse = ",")
  declared <- trimws(strsplit(gsub("\\([^)]*\\)", "", declared), ",")[[1]])
  # Inspect the declared namespace, excluding pkgload's development-only shims.
  namespace <- parse(system.file("NAMESPACE", package = "fluvgeo"))
  imported <- unique(unlist(lapply(namespace, function(x) {
    if (!is.call(x)) return(character())
    if (identical(x[[1]], as.name("importFrom"))) return(as.character(x[[2]]))
    if (identical(x[[1]], as.name("import"))) return(as.character(x[-1]))
    character()
  })))
  missing <- setdiff(imported, c("base", declared))
  expect_identical(missing, character(), info = paste(missing, collapse = ", "))
})
