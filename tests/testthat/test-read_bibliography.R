test_that("read_bibliography handles RIS references longer than 200 lines", {
  tmp <- tempfile(fileext = ".ris")
  on.exit(unlink(tmp), add = TRUE)

  lines <- c(
    "TY  - JOUR",
    "TI  - Long EMBASE reference",
    paste0("KW  - keyword_", seq_len(205)),
    "PY  - 2020",
    "ER  - ",
    "TY  - JOUR",
    "TI  - Second reference",
    "PY  - 2021",
    "ER  - "
  )
  writeLines(lines, tmp)

  result <- read_bibliography(tmp)
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 2)
  expect_equal(result$title, c("Long EMBASE reference", "Second reference"))
  expect_equal(result$year, c("2020", "2021"))
})

test_that("read_bibliography detects endrow delimiter when blank line precedes line 200", {
  tmp <- tempfile(fileext = ".ris")
  on.exit(unlink(tmp), add = TRUE)

  lines <- c(
    "TY  - JOUR",
    "TI  - Long reference with blank line",
    "AB  - First paragraph",
    "",
    "AB  - Second paragraph",
    paste0("KW  - keyword_", seq_len(205)),
    "PY  - 2020",
    "ER  - "
  )
  writeLines(lines, tmp)

  result <- read_bibliography(tmp)
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 1)
  expect_equal(result$title, "Long reference with blank line")
})

test_that("read_bibliography still imports BibTeX and space-delimited Medline files", {
  bib_file <- tempfile(fileext = ".bib")
  nbib_file <- tempfile(fileext = ".nbib")
  on.exit(unlink(c(bib_file, nbib_file)), add = TRUE)

  writeLines(c(
    "@ARTICLE{smith2020,",
    "  author = {Smith, Jane},",
    "  title = {Sample BibTeX Title},",
    "  year = {2020}",
    "}"
  ), bib_file)

  bib_res <- read_bibliography(bib_file)
  expect_s3_class(bib_res, "data.frame")
  expect_equal(nrow(bib_res), 1)
  expect_equal(bib_res$title, "Sample BibTeX Title")

  writeLines(c(
    "PMID- 12345678",
    "TI  - First Medline Title",
    "DP  - 2020 Jan",
    "",
    "PMID- 87654321",
    "TI  - Second Medline Title",
    "DP  - 2021 Feb"
  ), nbib_file)

  nbib_res <- read_bibliography(nbib_file)
  expect_s3_class(nbib_res, "data.frame")
  expect_equal(nrow(nbib_res), 2)
  expect_equal(nbib_res$title, c("First Medline Title", "Second Medline Title"))
})
