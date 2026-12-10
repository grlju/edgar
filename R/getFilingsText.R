#' Retrieves EDGAR filings and extracts their text
#'
#' \code{getFilingsText} downloads EDGAR filings (by default annual reports,
#' Form 10-K) and extracts the plain text of their main document.
#'
#' getFilingsText takes CIKs, form type, filing year and quarter as input. It
#' downloads the raw filings that are not yet in the "edgar_Filings" directory
#' with \link[edgar]{getFilings}, and then extracts the text of each filing with
#' \link[edgar]{extractFilingText}: the main document only, without exhibits,
#' HTML markup or SGML tags. The text files are saved in the
#' "edgar_FilingsText" directory in the current working directory, with the
#' same folder layout and file names as the raw filings. Filings whose text file
#' already exists are not extracted again.
#'
#' Extraction runs in parallel with \link[future.apply:future_lapply]{future_lapply},
#' so set a plan first, e.g. \code{future::plan(future::multisession)}. The
#' progress bar can be controlled with the \link[progressr]{progressr} package.
#' According to SEC EDGAR's guidelines a user also needs to declare user agent.
#'
#' @param cik.no vector of CIK numbers of firms in integer format. Suppress leading
#' zeroes from CIKs. cik.no = 'ALL' for all CIKs.
#'
#' @param form.type character vector of form types. The default is "10-K".
#'
#' @param filing.year vector of four digit numeric years.
#'
#' @param quarter vector of one digit quarter numbers. By default c(1, 2, 3, 4).
#'
#' @param downl.permit "y" or "n". With "n" (the default) the user is asked for
#' permission before filings are downloaded.
#'
#' @param useragent Should be in the form of "Your Name Contact@domain.com"
#'
#' @param fallback "none" (default) or "justext"; see \link[edgar]{extractFilingText}.
#'
#' @param delete.raw Logical. If TRUE, each raw filing is deleted once its text
#' has been extracted, to save disk space. Default FALSE.
#'
#' @param use_proxy Logical. If TRUE, HTTP requests will use a proxy connection.
#'
#' @param proxy_url Character. URL of the proxy server. Required if \code{use_proxy = TRUE}.
#'
#' @param proxy_user Character. Username for proxy authentication. Required if \code{use_proxy = TRUE}.
#'
#' @param proxy_pass Character. Password for proxy authentication. Required if \code{use_proxy = TRUE}.
#'
#' @return The filing information from \link[edgar]{getFilings} (CIK, company
#' name, form type, date filed, accession number, raw file path and download
#' status), with the path of the text file in text.file and the extraction
#' status in text.status: "Text extracted", "Text exists", "No text in
#' document", "No document in filing", "Text extraction failed" or "Raw file
#' missing".
#'
#' @examples
#' \dontrun{
#' library(progressr)
#' handlers(global = TRUE)
#'
#' output <- getFilingsText(cik.no = c(1000180, 38079), filing.year = 2006,
#'                          downl.permit = "y", useragent = useragent)
#' ## Downloads the 10-K filings of the two firms filed in 2006 and saves their
#' ## text in edgar_FilingsText/Form 10-K/<cik>/.
#'
#' readLines(output$text.file[1])
#' }
#' @export
#' @importFrom future.apply future_lapply
#' @importFrom progressr progressor

getFilingsText <- function(
    cik.no = "ALL",
    form.type = "10-K",
    filing.year,
    quarter = c(1, 2, 3, 4),
    downl.permit = "n",
    useragent = NULL,
    fallback = c("none", "justext"),
    delete.raw = FALSE,
    use_proxy = FALSE,
    proxy_url = NULL,
    proxy_user = NULL,
    proxy_pass = NULL
) {
  fallback <- match.arg(fallback)
  if (fallback == "justext" && !justext_available()) {
    stop("fallback = 'justext' needs the reticulate package and the Python package justext ",
         "(reticulate::py_install(\"justext\")).", call. = FALSE)
  }

  UA <- sec_user_agent(useragent)
  check_proxy_args(use_proxy, proxy_url, proxy_user, proxy_pass)

  index.df <- filing_index(cik.no, form.type, filing.year, quarter, useragent)
  index.df$text.file <- filing_path(index.df$cik, index.df$form.type, index.df$date.filed,
                                    index.df$accession.number, root = "edgar_FilingsText")
  text.exists <- file.exists(index.df$text.file)

  # download only the raw filings whose text is not extracted yet
  index.df <- download_filings(index.df, downl.permit, UA, use_proxy, proxy_url,
                               proxy_user, proxy_pass, wanted = !text.exists)
  index.df$text.status <- ifelse(text.exists, "Text exists", NA_character_)

  todo <- which(is.na(index.df$text.status))
  raw.ok <- file.exists(index.df$destfile[todo]) & file.size(index.df$destfile[todo]) > 0
  index.df$text.status[todo[!raw.ok]] <- "Raw file missing"
  todo <- todo[raw.ok]

  if (length(todo)) {
    raw.files <- index.df$destfile[todo]
    text.files <- index.df$text.file[todo]
    progressr::with_progress({
      p <- progressr::progressor(along = todo)
      status <- future.apply::future_lapply(seq_along(todo), function(i) {
        res <- tryCatch(
          attr(extractFilingText(raw.files[i], text.files[i], fallback = fallback), "kind"),
          error = function(e) "error"
        )
        p()
        switch(res,
               html = , text = , justext = "Text extracted",
               empty = "No text in document",
               `no document` = "No document in filing",
               "Text extraction failed")
      }, future.seed = TRUE)
    })
    index.df$text.status[todo] <- unlist(status)

    if (isTRUE(delete.raw)) {
      done <- todo[index.df$text.status[todo] != "Text extraction failed"]
      file.remove(index.df$destfile[done])
    }
  }

  index.df
}
