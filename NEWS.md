# edgar (development version)

* `getFilingHeader()` keeps states outside the US. States are validated against the SEC's EDGAR state and country codes (new dataset `EdgarStateCodes`), so Canadian provinces (e.g. "A6" Ontario) and countries (e.g. "D0" Bermuda) are no longer set to NA. US values are unchanged. New columns `state.of.incorp.country`, `business.state.country` and `mail.state.country` give the country of each code.
* `getFilingHeader()` reads the mail address again (it was always NA).
* `extractState()` also finds Canadian provinces and countries and returns EDGAR codes. It reads the text more reliably: HTML tags, entities and lines of dashes are removed first; labels in parentheses on the cover page ("(State or other jurisdiction of incorporation)") take precedence over prose such as "incorporated in" (often about a subsidiary or the company's history); and the SEC's own address ("Washington, D.C. 20549") is no longer read as a state. It is also much faster, as it searches only near the markers.

# edgar 2.2.0

## New features

* `getFilingsText()` downloads filings (by default 10-K) and extracts the plain text of their main document, without exhibits, HTML markup or SGML tags, into `edgar_FilingsText/`. Filings whose text exists are skipped, also when their raw files were removed with `delete.raw = TRUE`.
* `extractFilingText()` extracts the text of one downloaded filing. An optional fallback (`fallback = "justext"`) uses the Python package justext through reticulate.

## Bug fixes

* `getFilingInfo()` reads the `.rds` master indexes written by `getMasterIndex()` (it looked for `.Rda` files), and `form.type = "ALL"` now covers every year, not only the first.
* README and help pages use the current directory names (`edgar_Filings`, `edgar_MasterIndex`, ...).

* Functions no longer switch off warnings for the whole R session (`options(warn = -1)`).

## Internal

* One shared download helper (`R/download.R`) replaces three copies.
* Offline test suite (testthat) with fixture filings.
