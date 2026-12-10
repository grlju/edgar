#' Retrieves EDGAR filings from SEC server
#'
#' \code{getFilings} retrieves EDGAR filings for a specific CIKs, form-type,
#' filing year and quarter of the filing.
#'
#' getFilings function takes CIKs, form type, filing year, and quarter of the
#' filing as input. It creates new directory "edgar_Filings" to
#' store all downloaded filings. All the filings will be stored in the
#' current working directory. Keep the same current working directory for
#' further process. According to SEC EDGAR's guidelines a user also needs to
#' declare user agent. The progress bar can be controlled with the
#' \link[progressr]{progressr} package. See in particular
#' \link[progressr:handlers]{handlers}
#'
#' @param cik.no vector of CIK number of firms in integer format. Suppress leading
#' zeroes from CIKs. Keep cik.no = 'ALL' if needs to download for all CIKs.
#'
#' @param form.type character vector containing form type to be downloaded.
#' form.type = 'ALL' if need to download all forms.
#'
#' @param filing.year vector of four digit numeric year
#'
#' @param quarter vector of one digit quarter integer number. By deault, it is kept
#' as c(1, 2, 3, 4).
#'
#' @param downl.permit "y" or "n". The default value of downl.permit is "n". It
#' asks a user permission to download fillings. This permission helps the user
#' to decide in case if number of filings are large. Setting downl.permit = "y"
#' will not ask for user permission to download filings.
#'
#' @param useragent Should be in the form of "Your Name Contact@domain.com"
#'
#' @param use_proxy Logical. If TRUE, HTTP requests will use a proxy connection.
#' 
#' @param proxy_url Character. URL of the proxy server. Required if \code{use_proxy = TRUE}.
#' 
#' @param proxy_user Character. Username for proxy authentication. Required if \code{use_proxy = TRUE}.
#' 
#' @param proxy_pass Character. Password for proxy authentication. Required if \code{use_proxy = TRUE}.
#' 
#' @return Function downloads EDGAR filings and returns download status in dataframe
#' format with CIK, company name, form type, date filed, accession number, and
#' download status.
#'
#' @examples
#' \dontrun{
#' # if a progress update is desired
#' library(progressr)
#' handlers(global = TRUE)
#'
#' output <- getFilings(cik.no = c(1000180, 38079), c('10-K','10-Q'),
#'                      2006, quarter = c(1, 2, 3), downl.permit = "n", useragent)
#'
#' ## download '10-Q' and '10-K' filings filed by the firm with
#' ## CIK = 1000180 in quarters 1, 2, and 3 of the year 2006. These
#' ## filings will be stored in the current working directory.
#'
#' output <- getFilings(cik.no = 1000180, c('10-K','10-Q'),
#'                      2006, quarter = c(1, 2, 3), downl.permit = "y", useragent)
#'}
#' @export
#' @import httr2
#' @importFrom R.utils gunzip
#' @importFrom progressr progressor handlers

getFilings <- function(
    cik.no = "ALL",
    form.type = "ALL",
    filing.year,
    quarter = c(1, 2, 3, 4),
    downl.permit = "n",
    useragent = NULL,
    use_proxy = FALSE,
    proxy_url = NULL,
    proxy_user = NULL,
    proxy_pass = NULL
) {

  UA <- sec_user_agent(useragent)
  check_proxy_args(use_proxy, proxy_url, proxy_user, proxy_pass)

  index.df <- filing_index(cik.no, form.type, filing.year, quarter, useragent)
  download_filings(index.df, downl.permit, UA, use_proxy, proxy_url, proxy_user, proxy_pass)
}

# Filings in the master indexes of filing.year (downloaded with getMasterIndex if
# missing) for the given CIKs, form types and quarters, with their accession
# number and local path (destfile).
filing_index <- function(cik.no, form.type, filing.year, quarter, useragent) {
  if (!is.numeric(filing.year)) {
    stop("Input year(s) is not numeric.")
  }
  all.ciks <- length(cik.no) == 1 && cik.no == "ALL"
  all.types <- length(form.type) == 1 && form.type == "ALL"

  index.df <- data.frame()
  for (year in filing.year) {
    filepath <- file.path("edgar_MasterIndex", paste0(year, "master.rds"))
    if (!file.exists(filepath)) {
      getMasterIndex(year, useragent)
    }
    year.master <- readRDS(filepath)

    keep <- year.master$quarter %in% quarter
    if (!all.types) keep <- keep & year.master$form.type %in% form.type
    if (!all.ciks) keep <- keep & year.master$cik %in% cik.no
    subset <- year.master[keep, ]
    if (nrow(subset) > 0) {
      subset$filing.year <- year
      index.df <- rbind(index.df, subset)
    }
  }

  if (nrow(index.df) == 0) {
    stop("No filing information found for given CIK(s)/Form Type in the specified year(s)/quarter(s).")
  }

  index.df <- index.df[order(index.df$cik, index.df$filing.year), ]
  index.df$edgar.link <- as.character(index.df$edgar.link)
  accessions <- vapply(strsplit(index.df$edgar.link, "/"), `[`, "", 4)
  index.df$accession.number <- sub("\\.txt$", "", accessions)
  index.df$destfile <- filing_path(index.df$cik, index.df$form.type,
                                   index.df$date.filed, index.df$accession.number)
  index.df
}

# Download the filings of index.df whose destfile does not exist yet, after
# asking the user unless downl.permit is "y". Only rows where `wanted` is TRUE
# are considered; the others get the status "Not needed". Adds file_exists and status.
download_filings <- function(index.df, downl.permit, UA, use_proxy = FALSE, proxy_url = NULL,
                             proxy_user = NULL, proxy_pass = NULL, wanted = rep(TRUE, nrow(index.df))) {
  index.df$file_exists <- file.exists(index.df$destfile)
  index.df$status <- ifelse(index.df$file_exists, "Already exists",
                            ifelse(wanted, NA_character_, "Not needed"))
  missing <- which(is.na(index.df$status))

  if (length(missing) == 0) {
    message("No download needed.")
    return(index.df)
  }

  if (tolower(downl.permit) == "n") {
    downl.permit <- readline(prompt = sprintf("Total filings to download = %d. Proceed? (y/n): ", length(missing)))
  }
  if (tolower(downl.permit) != "y") {
    message("Download cancelled by user.")
    index.df$status[missing] <- "Skipped"
    return(index.df)
  }

  progressr::with_progress({
    p <- progressr::progressor(along = missing)
    for (i in missing) {
      dir.create(dirname(index.df$destfile[i]), recursive = TRUE, showWarnings = FALSE)
      edgar.link <- paste0("https://www.sec.gov/Archives/", index.df$edgar.link[i])
      res <- download_sec_file(edgar.link, index.df$destfile[i], UA, use_proxy, proxy_url, proxy_user, proxy_pass)
      index.df$status[i] <- if (res) "Download success" else "Download error"
      p()
    }
  })

  index.df
}
