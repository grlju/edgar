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
