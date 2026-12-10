test_that("getFilingInfo reads the .rds master index", {
  local_edgar_dir()
  by_cik <- getFilingInfo(1, 2021, useragent = "a b@c.com")
  expect_equal(nrow(by_cik), 2)
  expect_s3_class(by_cik$date.filed, "Date")

  by_name <- getFilingInfo("old text", 2021, form.type = "10-K405", useragent = "a b@c.com")
  expect_equal(by_name$cik, "2")

  expect_equal(nrow(getFilingInfo(1, 2021, quarter = 2, useragent = "a b@c.com")), 1)
})

test_that("filing_index filters CIKs, form types and quarters", {
  local_edgar_dir()
  idx <- edgar:::filing_index(c(1, 2), "ALL", 2021, 1, "a b@c.com")
  expect_equal(idx$cik, c("1", "2"))
  expect_equal(idx$accession.number, c("0000000001-21-000001", "0000000002-97-000001"))
  expect_equal(nrow(edgar:::filing_index("ALL", "10-K", 2021, 1:4, "a b@c.com")), 2)
  expect_error(edgar:::filing_index(99, "ALL", 2021, 1:4, "a b@c.com"), "No filing information")
})

test_that("getFilings does not download filings that exist", {
  local_edgar_dir(raw = TRUE)
  out <- getFilings(cik.no = 1, form.type = "10-K", filing.year = 2021, downl.permit = "y",
                    useragent = "a b@c.com")
  expect_equal(out$status, "Already exists")
})

test_that("getFilingsText extracts, skips existing text and deletes raw files on request", {
  local_edgar_dir(raw = TRUE)
  out <- getFilingsText(cik.no = c(1, 2, 3), form.type = c("10-K", "10-K405"), filing.year = 2021,
                        downl.permit = "y", useragent = "a b@c.com", delete.raw = TRUE)
  expect_equal(out$text.status, c("Text extracted", "Text extracted", "No document in filing"))
  expect_true(all(file.exists(out$text.file)))
  expect_false(any(file.exists(out$destfile)))
  expect_equal(readLines(out$text.file[1])[1], "Item 1. Business")

  # a rerun needs neither the raw files nor a download
  again <- getFilingsText(cik.no = c(1, 2, 3), form.type = c("10-K", "10-K405"), filing.year = 2021,
                          downl.permit = "n", useragent = "a b@c.com")
  expect_equal(again$text.status, rep("Text exists", 3))
  expect_equal(again$status, rep("Not needed", 3))
})
