## Builds data/EdgarStateCodes.rda from the SEC's list of EDGAR state and country
## codes, https://www.sec.gov/submit-filings/filer-support-resources/edgar-state-country-codes
## (page dated Aug. 31, 2021; last reviewed June 5, 2024), copied to
## data-raw/edgar_state_codes.csv on 2026-12-13. Z4 (Canada, federal level) is
## listed twice on the page and kept once. Run from the package root.

codes <- read.csv("data-raw/edgar_state_codes.csv", stringsAsFactors = FALSE,
                  na.strings = character(0))
codes <- codes[!duplicated(codes$code), ]
codes$country <- ifelse(codes$group == "US", "UNITED STATES",
                        ifelse(codes$group == "Canada", "CANADA", codes$description))
codes$country[codes$code == "XX"] <- NA_character_
EdgarStateCodes <- codes[, c("code", "description", "country", "group")]
rownames(EdgarStateCodes) <- NULL
save(EdgarStateCodes, file = "data/EdgarStateCodes.rda", compress = "bzip2")
