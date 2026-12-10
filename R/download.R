## Internal helpers for talking to the SEC EDGAR server. Used by getMasterIndex,
## getDailyMaster and getFilings.

# Validate the user's useragent and build the User-Agent header sent to the SEC.
sec_user_agent <- function(useragent) {
  if (is.null(useragent) || !nzchar(useragent)) {
    stop(
      "You must provide a valid 'useragent' in the form of 'Your Name Contact@domain.com'.\n",
      "Visit https://www.sec.gov/os/accessing-edgar-data for more information",
      call. = FALSE
    )
  }
  paste0("Mozilla/5.0 (", useragent, ")")
}

check_proxy_args <- function(use_proxy, proxy_url, proxy_user, proxy_pass) {
  if (isTRUE(use_proxy) &&
      (is.null(proxy_url) || is.null(proxy_user) || is.null(proxy_pass))) {
    stop("When 'use_proxy = TRUE', 'proxy_url', 'proxy_user', and 'proxy_pass' must all be provided.",
         call. = FALSE)
  }
  invisible(TRUE)
}

# TRUE if text is the SEC's page for blocked or rate-limited clients. The SEC
# can send it with status 200, so the status code alone does not show it.
is_sec_block_page <- function(text) {
  any(grepl("Undeclared Automated Tool|Request Rate Threshold", text, ignore.case = TRUE))
}

# Build the httr2 request for one EDGAR file: SEC User-Agent, throttling to the
# SEC limit of 10 requests a second, and retries with backoff on 429/500/503 and
# on block pages.
sec_request <- function(link, UA, use_proxy = FALSE, proxy_url = NULL,
                        proxy_user = NULL, proxy_pass = NULL, max_tries = 20) {
  is_transient <- function(resp) {
    status <- httr2::resp_status(resp)
    if (status %in% c(429, 500, 503)) return(TRUE)
    if (status == 200) {
      content <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
      return(is_sec_block_page(content))
    }
    FALSE
  }

  req <- httr2::request(link) |>
    httr2::req_headers(`User-Agent` = UA, Connection = "keep-alive") |>
    httr2::req_timeout(seconds = 30) |>
    httr2::req_throttle(capacity = 10, fill_time_s = 1) |>
    httr2::req_retry(
      max_tries = max_tries,
      retry_on_failure = TRUE,
      is_transient = is_transient,
      backoff = function(attempt) min(60, 2 ^ attempt),
      failure_threshold = 10
    )

  if (isTRUE(use_proxy)) {
    req <- httr2::req_proxy(req, url = proxy_url, username = proxy_user, password = proxy_pass)
  }
  req
}

# Download one EDGAR file to dfile. Returns TRUE on success and FALSE if the
# download failed, was empty, or was an SEC block page (deleted in that case).
download_sec_file <- function(link, dfile, UA, use_proxy = FALSE, proxy_url = NULL,
                              proxy_user = NULL, proxy_pass = NULL) {
  req <- sec_request(link, UA, use_proxy, proxy_url, proxy_user, proxy_pass)

  ok <- tryCatch({
    httr2::req_perform(req, path = dfile)
    TRUE
  }, error = function(e) FALSE)

  if (!ok || !file.exists(dfile) || file.info(dfile)$size == 0) return(FALSE)

  first_lines <- tryCatch(readLines(dfile, n = 10, warn = FALSE), error = function(e) character(0))
  if (is_sec_block_page(first_lines)) {
    file.remove(dfile)
    return(FALSE)
  }
  TRUE
}

# Local path of a raw filing downloaded by getFilings (or of its extracted text,
# with root = "edgar_Filings_text"). "/" is dropped from form types (10-K/A -> 10-KA).
filing_path <- function(cik, form.type, date.filed, accession, root = "edgar_Filings") {
  ftype <- gsub("/", "", form.type)
  file.path(root, paste0("Form ", ftype), cik,
            sprintf("%s_%s_%s_%s.txt", cik, ftype, date.filed, accession))
}
