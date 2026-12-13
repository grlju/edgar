test_that("EDGAR codes are validated: US, Canadian and other codes kept, others dropped", {
  expect_equal(edgar:::valid_state_code(c("de", " A6 ", "D0", "XX", "E6", "zz", NA)),
               c("DE", "A6", "D0", NA, NA, NA, NA))
  expect_equal(edgar:::state_country(c("DE", "A6", "D0", "X1", NA)),
               c("UNITED STATES", "CANADA", "BERMUDA", "UNITED STATES", NA))
})

test_that("XBRL values are read as codes or names, US names first", {
  expect_equal(edgar:::state_code_from_value(c("Delaware", "CAYMAN ISLANDS", "E9", "British Columbia",
                                               "Korea, Republic of", "Georgia", "England", "nowhere")),
               c("DE", "E9", "E9", "A1", "M5", "GA", "X0", NA))
})

test_that("extractState finds US states first, then provinces and countries", {
  mk <- c("state or other jur", "state of inco", "incorporated under", "incorporated in",
          "organized under the laws of", "incorporation", "jurisdiction")
  expect_equal(extractState("Delaware (State or other jurisdiction of incorporation)", mk), "DE")
  expect_equal(extractState("New Jersey (State or other jurisdiction of incorporation)", mk), "NJ")
  expect_equal(extractState("Cayman Islands (State or other jurisdiction of incorporation)", mk), "E9")
  expect_equal(extractState("Maple Corp is a British Columbia corporation.", mk), "A1")
  expect_equal(extractState("Organized under the laws of Bermuda", mk), "D0")
  # cover-page marker wins over a later "an Illinois corporation" (a subsidiary)
  expect_equal(extractState(c("Tellabs, Inc. Delaware 36-3831568 (State or other jurisdiction of incorporation)",
                              "4951 Indiana Avenue, Lisle, Illinois", strrep("x ", 300),
                              "Tellabs Operations, an Illinois corporation"), mk), "DE")
  # a foreign name before the marker is not overruled by the US address after it
  expect_equal(extractState("Cayman Islands (State or other jurisdiction of incorporation) 1 Main St, Houston, Texas", mk), "E9")
  # the SEC's address on the cover page is not the state of incorporation
  expect_true(is.na(extractState("SECURITIES AND EXCHANGE COMMISSION Washington, D.C. 20549 (State of incorporation)", mk)))
})

test_that("getFilingHeader keeps foreign states, adds countries and reads the mail address", {
  fixtures <- normalizePath(test_path("fixtures"))
  withr::local_dir(withr::local_tempdir())
  dir.create("edgar_MasterIndex")
  saveRDS(data.frame(cik = "4", company.name = "MAPLE MINING CORP", form.type = "10-K",
                     date.filed = "2020-03-01", edgar.link = "edgar/data/4/0000000004-20-000001.txt",
                     quarter = 1, stringsAsFactors = FALSE),
          file.path("edgar_MasterIndex", "2020master.rds"))
  dest <- edgar:::filing_path("4", "10-K", "2020-03-01", "0000000004-20-000001")
  dir.create(dirname(dest), recursive = TRUE)
  file.copy(file.path(fixtures, "foreign_10k.txt"), dest)

  h <- getFilingHeader(4, "10-K", 2020, useragent = "a b@c.com")
  expect_equal(h$state.of.incorp, "A1")
  expect_equal(h$state.of.incorp.country, "CANADA")
  expect_equal(h$business.state, "A6")
  expect_equal(h$business.city, "TORONTO")
  expect_equal(h$mail.state, "NY")
  expect_equal(h$mail.city, "BUFFALO")
  expect_equal(h$mail.state.country, "UNITED STATES")
  expect_equal(match("business.state.country", names(h)), match("business.state", names(h)) + 1)
})

test_that("cover-page labels win over prose markers later in the text", {
  mk <- c("state or other jur", "incorporated in", "organized under the laws of", "incorporation")
  expect_equal(extractState(c("Time Warner Inc. ---------------- Delaware 13-1388520 (State or other jurisdiction of",
                              "(I.R.S. Employer incorporation or organization)", strrep("x ", 100),
                              "Itochu, a corporation organized under the laws of Japan"), mk), "DE")
  expect_equal(extractState(c("AMP Incorporated, a Pennsylvania corporation ------------------------------",
                              "(Exact name of registrant as specified in its charter, and state of incorporation)",
                              "Employer Identification No. 23-0332575 Harrisburg, Pennsylvania 17105", strrep("x ", 100),
                              "The company was incorporated in 1941 as a New Jersey corporation"),
                            c("state of inco", "incorporated in")), "PA")
})

test_that("HTML markup does not separate the state from its label", {
  html <- c('<TR><TD WIDTH="58%" VALIGN="TOP"><B><P ALIGN="CENTER">NEVADA</B></TD>',
            '<TD WIDTH="42%" VALIGN="TOP"><B><P ALIGN="CENTER">N/A </B></TD></TR>',
            '<TR><TD WIDTH="58%" VALIGN="TOP"><P ALIGN="CENTER">(State or other jurisdiction of incorporation or organization)</TD>',
            '<P align=center><b>No. 14 East Hushan Road, Taian City, Shandong People&#146;s Republic of China</b>')
  expect_equal(extractState(html, c("state or other jur", "incorporation")), "NV")
})

test_that("a name after the cover-page label is used only if none comes before it", {
  mk <- c("state or other jur", "incorporation")
  expect_equal(extractState(c("PRIME MOTOR INNS LIMITED PARTNERSHIP (Exact name of registrant as specified in its charter)",
                              "(State or other jurisdiction of incorporation or organization) Delaware",
                              "(I.R.S. Employer Identification No.) 22-2754689 Cincinnati, Ohio 45242"), mk), "DE")
})
