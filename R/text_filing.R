## Text extraction from raw EDGAR filings (the complete submission .txt files that
## getFilings downloads). Ported from the circular_firms project (text_filing.R of
## 2026-12-09). Per filing:
##  - the main document is the first <DOCUMENT> whose <TYPE> matches the header's
##    CONFORMED SUBMISSION TYPE (10-K/A = 10-KA etc.; some 1990s filings put an
##    exhibit such as EX-27 first), else the first <DOCUMENT>. Exhibits are dropped;
##  - its body is the part between <TEXT> and </TEXT>;
##  - the body is HTML if it has HTML tags (<html>, <body>, <div>, <font>, <p>, <br>,
##    <span>, <td>); the plain-text SGML tags (<PAGE>, <TABLE>, <S>, <C>, ...) do not count;
##  - HTML: the text nodes outside script/style/noscript/form/title and outside the
##    hidden inline-XBRL header (<ix:header>), one per line. Invalid UTF-8 is read as
##    Windows-1252. If libxml2 cannot parse the markup, the tags are stripped instead;
##  - plain text: the main document's lines without the SGML wrapper lines and layout
##    tags, whitespace squished, empty lines dropped;
##  - filings without <DOCUMENT> tags: the HTML of the whole file if it has any, else
##    the <TEXT> block;
##  - filings that are only an SEC header (no <DOCUMENT>, <TEXT> or <html>; EDGAR has
##    no documents for a few 1990s filings) give no text.

squish_lines <- function(x) {
  x <- stringr::str_squish(x)
  x[nzchar(x)]
}

# SGML markup of plain-text filings (and literal copies of it inside HTML): the
# document wrapper lines and the layout tags <PAGE>, <TABLE>, <CAPTION>, <S>, <C>,
# <FN>, <F1>, <R>, <PRE>, <TOC>.
sgml_clean <- function(x) {
  x <- x[!grepl("^\\s*</?(document|text)>\\s*$|^\\s*<(type|sequence|filename|description)>", x, ignore.case = TRUE)]
  squish_lines(gsub("(?i)</?(page|table|caption|s|c|fn|f\\d+|r\\d*|pre|toc)(\\s[^<>]{0,40})?>", " ", x, perl = TRUE))
}

is_html_body <- function(x) {
  any(grepl("<html|<body|<div|<font|<p[ >/]|<br|<span|<td[ >]", x, ignore.case = TRUE))
}

# Bytes that are not valid UTF-8 (older filings in Windows-1252) would make
# read_html refuse the whole document.
lines_to_utf8 <- function(x) {
  bad <- !validUTF8(x)
  if (any(bad)) x[bad] <- iconv(x[bad], "windows-1252", "UTF-8", sub = " ")
  x
}

# Fallback when libxml2 cannot parse the markup (e.g. "Memory allocation failed"
# on some deeply nested documents): remove script/style blocks and tags, and
# decode common entities.
strip_html_tags <- function(x) {
  s <- paste(x, collapse = "\n")
  s <- gsub("(?is)<(script|style|noscript|ix:header|title)\\b.*?</\\1\\s*>", " ", s, perl = TRUE)
  s <- gsub("(?s)<!--.*?-->", " ", s, perl = TRUE)
  s <- gsub("<[^>]*>", " ", s)
  s <- sub("<[^>]*$", " ", s)                  # a tag cut off at the end of a truncated filing
  ent <- c("&nbsp;" = " ", "&amp;" = "&", "&lt;" = "<", "&gt;" = ">", "&quot;" = "\"", "&apos;" = "'",
           "&#160;" = " ", "&rsquo;" = "'", "&lsquo;" = "'", "&rdquo;" = "\"", "&ldquo;" = "\"",
           "&mdash;" = "-", "&ndash;" = "-", "&bull;" = " ")
  for (e in names(ent)) s <- gsub(e, ent[[e]], s, fixed = TRUE)
  m <- gregexpr("&#(x[0-9A-Fa-f]+|[0-9]+);", s)
  regmatches(s, m) <- lapply(regmatches(s, m), function(z) {
    if (!length(z)) return(z)
    n <- sub("^&#(x?)([0-9A-Fa-f]+);$", "\\2", z)
    cp <- ifelse(grepl("^&#x", z), strtoi(n, 16L), strtoi(n, 10L))
    vapply(cp, function(k) if (is.na(k) || k < 32 || k > 0x10FFFF) " " else intToUtf8(k), "")
  })
  squish_lines(strsplit(s, "\n", fixed = TRUE)[[1]])
}

html_body_text <- function(x) {
  x <- lines_to_utf8(x)
  # The hidden inline-XBRL header is cut out as text before parsing: an XPath
  # test alone depends on how the libxml2 version names "ix:" elements.
  s <- gsub("(?is)<ix:header\\b.*?</ix:header\\s*>", " ", paste(x, collapse = "\n"), perl = TRUE)
  doc <- tryCatch(xml2::read_html(s), error = function(e) {
    warning("HTML parsing failed (", conditionMessage(e), "); tags stripped instead", call. = FALSE)
    NULL
  })
  if (is.null(doc)) return(strip_html_tags(x))
  txt <- xml2::xml_find_all(doc, paste0(
    "//text()[not(ancestor::script or ancestor::style or ancestor::noscript",
    " or ancestor::form or ancestor::title or ancestor::*[name()='ix:header'])]"))
  sgml_clean(xml2::xml_text(txt))
}

# Line range (first, last) of the main document of a filing, or c(NA, NA) if the
# filing has no <DOCUMENT> tags.
main_document_range <- function(x) {
  norm_type <- function(s) gsub("[^A-Z0-9]", "", toupper(s))
  open <- grep("^\\s*<document>", x, ignore.case = TRUE)
  if (!length(open)) return(c(NA_integer_, NA_integer_))
  type_line <- grep("^\\s*<type>", x, ignore.case = TRUE)
  types <- vapply(open, function(o) {
    t <- type_line[type_line > o & type_line <= o + 5]
    if (length(t)) sub("^\\s*<type>\\s*", "", x[t[1]], ignore.case = TRUE) else ""
  }, "")
  sub_type <- grep("CONFORMED SUBMISSION TYPE:", x, ignore.case = TRUE, value = TRUE)
  k <- if (length(sub_type)) {
    match(norm_type(sub(".*SUBMISSION TYPE:", "", sub_type[1], ignore.case = TRUE)), norm_type(types))
  } else NA
  if (is.na(k)) k <- 1L
  nxt <- if (k < length(open)) open[k + 1] else length(x) + 1L
  close <- grep("^\\s*</document>", x, ignore.case = TRUE)
  close <- close[close > open[k] & close < nxt]
  if (!length(close)) {                         # no </DOCUMENT>: end before the filing's closing lines
    close <- grep("^\\s*(</sec-document>|</ims-document>|-----END PRIVACY-ENHANCED MESSAGE)", x, ignore.case = TRUE)
    close <- close[close > open[k] & close < nxt] - 1L
  }
  c(open[k], if (length(close)) close[1] else nxt - 1L)
}

# Extract the text of the main document from the lines of a raw filing.
# Returns list(text = character vector, kind = one of
#   "html", "text"  - text found;
#   "empty"         - the main document has no text (e.g. HTML pages that are only images);
#   "no document"   - the filing is only an SEC header;
#   "none"          - nothing recognisable to extract).
filing_text <- function(lines) {
  out <- function(text, kind) list(text = text, kind = if (kind %in% c("html", "text") && !length(text)) "empty" else kind)
  # first, so that grep() sees lines with Windows-1252 bytes: on invalid UTF-8 it
  # returns FALSE (with a warning), which would e.g. take HTML for plain text
  lines <- lines_to_utf8(lines)

  if (!any(grepl("<document>|<text>|<html", lines, ignore.case = TRUE))) {
    return(out(character(0), "no document"))
  }

  rng <- main_document_range(lines)
  if (!anyNA(rng)) {
    doc <- lines[rng[1]:rng[2]]
    ts <- grep("<text>", doc, ignore.case = TRUE)[1]
    te <- utils::tail(grep("</text>", doc, ignore.case = TRUE), 1)
    te <- if (length(te)) te else NA_integer_
    body <- if (!is.na(ts) && !is.na(te) && ts < te) doc[(ts + 1):(te - 1)] else if (!is.na(ts)) doc[-(1:ts)] else doc
    if (is_html_body(body)) return(out(html_body_text(body), "html"))
    return(out(sgml_clean(doc), "text"))
  }

  # no <DOCUMENT> tags
  if (is_html_body(lines)) return(out(html_body_text(lines), "html"))
  ts <- grep("<text>", lines, ignore.case = TRUE)[1]
  te <- utils::tail(grep("</text>", lines, ignore.case = TRUE), 1)
  if (!is.na(ts) && length(te) && ts < te) return(out(sgml_clean(lines[ts:te]), "text"))
  out(character(0), "none")
}

# Optional fallback with the Python package justext (through reticulate), for
# filings where filing_text() finds nothing. Needs reticulate and a Python
# environment with justext installed (reticulate::py_install("justext")).
justext_available <- function() {
  requireNamespace("reticulate", quietly = TRUE) && reticulate::py_module_available("justext")
}

justext_text <- function(lines) {
  if (!requireNamespace("reticulate", quietly = TRUE)) {
    stop("The 'justext' fallback needs the reticulate package.", call. = FALSE)
  }
  justext <- reticulate::import("justext", delay_load = FALSE)
  start <- grep("<html", lines, ignore.case = TRUE)[1]
  if (is.na(start)) return(character(0))
  end <- grep("</html>", lines, ignore.case = TRUE)
  end <- if (length(end) && end[1] >= start) end[1] else length(lines)
  paragraphs <- justext$justext(paste(lines_to_utf8(lines[start:end]), collapse = "\n"),
                                justext$get_stoplist("English"))
  squish_lines(vapply(paragraphs, function(p) p$text, ""))
}

# "\n" line ends on every system, so output is the same on Windows and Linux.
write_lines_lf <- function(x, path) {
  con <- file(path, "wb")
  on.exit(close(con))
  writeLines(x, con, sep = "\n", useBytes = TRUE)
}

#' Extract the text of a downloaded EDGAR filing
#'
#' \code{extractFilingText} reads one raw EDGAR filing, as downloaded by
#' \link[edgar]{getFilings}, and returns the plain text of its main document
#' without exhibits, HTML markup or SGML tags.
#'
#' The main document is the first document whose type matches the filing's
#' submission type (for a 10-K, the 10-K itself rather than an exhibit), or else
#' the first document. HTML documents are parsed with \pkg{xml2}. The hidden
#' inline XBRL header of recent filings is removed, and if the markup cannot be
#' parsed, the tags are stripped instead. Plain-text documents are cleaned of
#' SGML layout tags such as \code{<PAGE>} and \code{<TABLE>}. Whitespace is
#' squished and empty lines are dropped.
#'
#' @param filename path of a raw filing (.txt) downloaded from EDGAR.
#'
#' @param dest.filename optional path. If given, the text is written there with
#' "\\n" line endings (an empty file if the filing has no text).
#'
#' @param fallback "none" (default) or "justext". With "justext", filings in
#' which no text is found are passed to the Python package justext through
#' \pkg{reticulate}. This needs reticulate and a Python environment with justext
#' installed, e.g. \code{reticulate::py_install("justext")}. It is rarely needed.
#'
#' @return A character vector with one element per line of text, with the
#' attribute "kind": "html" or "text" (text found), "empty" (the main document
#' has no text, e.g. only images), "no document" (the filing is only an SEC
#' header), "justext" (text found by the fallback) or "none" (nothing found).
#'
#' @examples
#' \dontrun{
#' output <- getFilings(cik.no = 1000180, form.type = "10-K", filing.year = 2006,
#'                      downl.permit = "y", useragent = useragent)
#' txt <- extractFilingText(output$destfile[1])
#' head(txt)
#' }
#' @export
#' @importFrom xml2 read_html xml_find_all xml_text

extractFilingText <- function(filename, dest.filename = NULL, fallback = c("none", "justext")) {
  fallback <- match.arg(fallback)
  lines <- readLines(filename, warn = FALSE)
  res <- filing_text(lines)
  if (res$kind == "none" && fallback == "justext") {
    txt <- justext_text(lines)
    if (length(txt)) res <- list(text = txt, kind = "justext")
  }
  if (!is.null(dest.filename) && res$kind != "none") {
    dir.create(dirname(dest.filename), recursive = TRUE, showWarnings = FALSE)
    write_lines_lf(res$text, dest.filename)
  }
  structure(res$text, kind = res$kind)
}
