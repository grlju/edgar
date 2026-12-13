#' EDGAR state and country codes
#'
#' The two-character codes that EDGAR uses for states and countries in filing
#' headers (\code{STATE OF INCORPORATION}, \code{STATE} of the business and
#' mail address) and in XBRL (\code{dei:EntityIncorporationStateCountryCode}):
#' US states and DC (e.g. "DE"), "X1" for the United States without a state,
#' Canadian provinces ("A0" to "B0", and "Z4" for Canada at the federal level),
#' and other countries and territories (e.g. "D0" Bermuda, "E9" Cayman Islands,
#' "PR" Puerto Rico).
#'
#' @format A data frame with 309 rows and 4 variables:
#' \describe{
#'   \item{code}{EDGAR code}
#'   \item{description}{description as published by the SEC}
#'   \item{country}{country: "UNITED STATES", "CANADA", or the description for
#'   other countries and territories; NA for "XX" (unknown)}
#'   \item{group}{"US", "Canada" or "Other", the section of the SEC's list}
#' }
#' @source \url{https://www.sec.gov/submit-filings/filer-support-resources/edgar-state-country-codes}
#' (page dated Aug. 31, 2021; last reviewed June 5, 2024)
"EdgarStateCodes"

# Codes that count as a valid state or country ("XX" means unknown).
valid_state_codes <- function() {
  edgar::EdgarStateCodes$code[edgar::EdgarStateCodes$code != "XX"]
}

# Keep x if it is a valid EDGAR state or country code (any case, surrounding
# whitespace ignored), else NA. Returns upper-case codes.
valid_state_code <- function(x) {
  x <- toupper(trimws(as.character(x)))
  ifelse(x %in% valid_state_codes(), x, NA_character_)
}

# Country of EDGAR codes ("UNITED STATES", "CANADA", "BERMUDA", ...).
state_country <- function(code) {
  edgar::EdgarStateCodes$country[match(toupper(code), edgar::EdgarStateCodes$code)]
}

# Lower-case names (and common alternative names) of states, provinces and
# countries with their EDGAR code, in three groups: US, Canada, other. Used to
# read names from XBRL and free text, US first.
state_names <- function() {
  if (is.null(.state_cache$names)) .state_cache$names <- build_state_names()
  .state_cache$names
}
.state_cache <- new.env(parent = emptyenv())

build_state_names <- function() {
  sc <- edgar::EdgarStateCodes[edgar::EdgarStateCodes$code != "XX", ]
  nm <- tolower(sc$description)
  nm <- sub(", canada$", "", nm)
  nm[sc$code == "Z4"] <- "canada"
  nm[sc$code == "X1"] <- "united states"
  # "Korea, Republic of" -> "republic of korea" etc.
  inverted <- grepl("^[^,]+, [^,]+ of( the)?$", nm)
  nm[inverted] <- sub("^([^,]+), (.+)$", "\\2 \\1", nm[inverted])
  nm <- sub(" \\(.*\\)$", "", nm)                # "falkland islands (malvinas)"
  out <- data.frame(name = nm, code = sc$code, group = sc$group, stringsAsFactors = FALSE)
  # the SEC's own wording too, e.g. "korea, republic of"
  orig <- sub(" \\(.*\\)$", "", tolower(sc$description[inverted]))
  out <- rbind(out, data.frame(name = orig, code = sc$code[inverted], group = sc$group[inverted],
                               stringsAsFactors = FALSE))
  aliases <- data.frame(
    name = c("washington d.c.", "washington, d.c.", "south korea", "korea", "north korea",
             "british virgin islands", "u.s. virgin islands", "united states virgin islands",
             "england", "england and wales", "scotland", "wales", "northern ireland", "great britain",
             "people's republic of china", "the netherlands", "russia", "iran", "vietnam",
             "macao", "kazakhstan", "the bahamas", "commonwealth of the bahamas",
             "newfoundland and labrador", "curacao", "republic of ireland", "republic of the marshall islands",
             "republic of panama", "republic of singapore", "czechia", "laos", "syria", "tanzania",
             "moldova", "micronesia", "brunei", "libya", "north macedonia", "eswatini",
             "democratic republic of the congo", "ivory coast", "cabo verde"),
    code = c("DC", "DC", "M5", "M5", "M4",
             "D8", "VI", "VI",
             "X0", "X0", "X0", "X0", "X0", "X0",
             "F4", "P7", "1Z", "K9", "Q1",
             "N5", "1P", "C5", "C5",
             "A4", "P8", "L2", "1T",
             "R1", "U0", "2N", "M7", "V9", "W0",
             "1S", "1K", "D9", "N1", "1U", "V6",
             "Y3", "L7", "E8"),
    stringsAsFactors = FALSE
  )
  aliases$group <- edgar::EdgarStateCodes$group[match(aliases$code, edgar::EdgarStateCodes$code)]
  out <- rbind(out, aliases)
  out[!duplicated(out$name), ]
}

# EDGAR code for a state, province or country given as a code or as a name
# (e.g. XBRL "Delaware", "CAYMAN ISLANDS", "E9"); NA if unknown.
state_code_from_value <- function(x) {
  x <- trimws(as.character(x))
  code <- valid_state_code(x)
  nm <- state_names()
  by_name <- nm$code[match(gsub("\\s+", " ", tolower(x)), nm$name)]
  ifelse(is.na(code), by_name, code)
}
