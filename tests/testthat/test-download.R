test_that("useragent is required and wrapped", {
  expect_error(edgar:::sec_user_agent(NULL), "useragent")
  expect_error(edgar:::sec_user_agent(""), "useragent")
  expect_equal(edgar:::sec_user_agent("Jane Doe jane@example.com"),
               "Mozilla/5.0 (Jane Doe jane@example.com)")
})

test_that("proxy settings must be complete", {
  expect_error(edgar:::check_proxy_args(TRUE, "http://proxy", NULL, "pw"), "proxy_user")
  expect_true(edgar:::check_proxy_args(FALSE, NULL, NULL, NULL))
  expect_true(edgar:::check_proxy_args(TRUE, "http://proxy", "u", "p"))
})

test_that("SEC block pages are recognised", {
  expect_true(edgar:::is_sec_block_page(c("<html>", "Your Request Originates from an Undeclared Automated Tool")))
  expect_true(edgar:::is_sec_block_page("Request Rate Threshold Exceeded"))
  expect_false(edgar:::is_sec_block_page(c("<SEC-DOCUMENT>", "ACCESSION NUMBER: 1")))
})

test_that("requests carry the SEC user agent and the proxy", {
  req <- edgar:::sec_request("https://www.sec.gov/x", "Mozilla/5.0 (a b@c.com)")
  expect_equal(req$headers$`User-Agent`, "Mozilla/5.0 (a b@c.com)")
  expect_null(req$options$proxy)
  req <- edgar:::sec_request("https://www.sec.gov/x", "UA", TRUE, "http://proxy:8080", "u", "p")
  expect_equal(req$options$proxy, "http://proxy:8080")
})

test_that("filing paths drop '/' from form types", {
  expect_equal(edgar:::filing_path("1", "10-K/A", "2021-03-01", "0001-21-1"),
               file.path("edgar_Filings", "Form 10-KA", "1", "1_10-KA_2021-03-01_0001-21-1.txt"))
  expect_equal(dirname(dirname(dirname(edgar:::filing_path("1", "10-K", "d", "a", root = "edgar_FilingsText")))),
               "edgar_FilingsText")
})
