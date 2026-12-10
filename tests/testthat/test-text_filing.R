test_that("HTML 10-K: main document only, without script, title and ix:header", {
  txt <- extractFilingText(fixture("html_10k.txt"))
  expect_equal(attr(txt, "kind"), "html")
  expect_equal(as.vector(txt), c("Item 1. Business", "We make circular products.", "Caf\u00e9 & more"))
})

test_that("plain-text 10-K: main document chosen by submission type, SGML tags removed", {
  txt <- extractFilingText(fixture("text_10k.txt"))
  expect_equal(attr(txt, "kind"), "text")
  expect_true("ITEM 1. BUSINESS" %in% txt)
  expect_true("The Company recycles materials." %in% txt)
  expect_false(any(grepl("<|CASH|ARTICLE", txt)))   # no tags, no EX-27 exhibit
  expect_true("Revenue 100" %in% txt)
})

test_that("header-only filings give no text", {
  txt <- extractFilingText(fixture("header_only.txt"))
  expect_equal(attr(txt, "kind"), "no document")
  expect_length(txt, 0)
})

test_that("main document without text is 'empty'", {
  res <- edgar:::filing_text(c("<DOCUMENT>", "<TYPE>10-K", "<TEXT>",
                               "<html><body><img src='a.jpg'></body></html>", "</TEXT>", "</DOCUMENT>"))
  expect_equal(res$kind, "empty")
})

test_that("Windows-1252 bytes are read, not dropped", {
  f <- withr::local_tempfile(fileext = ".txt")
  writeBin(c(charToRaw("<html><body><p>Smith"), as.raw(0x92), charToRaw("s fund</p></body></html>\n")), f)
  expect_equal(as.vector(extractFilingText(f)), "Smith\u2019s fund")
})

test_that("unparseable HTML falls back to stripping tags", {
  expect_equal(edgar:::strip_html_tags(c("<p>A &amp; B</p><script>x</script>", "<b>C&#8217;s</b>")),
               c("A & B", "C\u2019s"))
})

test_that("dest.filename gets the text with \\n line endings", {
  dest <- file.path(withr::local_tempdir(), "out", "a.txt")
  extractFilingText(fixture("html_10k.txt"), dest)
  raw <- readBin(dest, "raw", file.size(dest))
  expect_false(any(raw == as.raw(0x0d)))
  expect_equal(readLines(dest, encoding = "UTF-8")[1], "Item 1. Business")
})
