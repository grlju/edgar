# Helpers for offline tests: a temporary working directory with a fake master
# index, so that no test contacts the SEC.

fixture <- function(name) test_path("fixtures", name)

fake_master <- function() {
  data.frame(
    cik = c("1", "1", "2", "3"),
    company.name = c("TEST CORP", "TEST CORP", "OLD TEXT INC", "HEADER ONLY CO"),
    form.type = c("10-K", "8-K", "10-K405", "10-K"),
    date.filed = c("2021-03-01", "2021-05-01", "2021-03-02", "2021-03-03"),
    edgar.link = c("edgar/data/1/0000000001-21-000001.txt",
                   "edgar/data/1/0000000001-21-000002.txt",
                   "edgar/data/2/0000000002-97-000001.txt",
                   "edgar/data/3/0000000003-95-000001.txt"),
    quarter = c(1, 2, 1, 1),
    stringsAsFactors = FALSE
  )
}

# Switch to a fresh temporary directory holding edgar_MasterIndex/2021master.rds;
# with raw = TRUE also put the fixture filings where getFilings would save them.
local_edgar_dir <- function(raw = FALSE, env = parent.frame()) {
  fixtures <- normalizePath(test_path("fixtures"))
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_dir(dir, .local_envir = env)
  dir.create("edgar_MasterIndex")
  master <- fake_master()
  saveRDS(master, file.path("edgar_MasterIndex", "2021master.rds"))
  if (raw) {
    files <- c("1" = "html_10k.txt", "2" = "text_10k.txt", "3" = "header_only.txt")
    for (cik in names(files)) {
      row <- master[master$cik == cik & master$form.type != "8-K", ]
      dest <- edgar:::filing_path(row$cik, row$form.type, row$date.filed,
                                  sub("\\.txt$", "", basename(row$edgar.link)))
      dir.create(dirname(dest), recursive = TRUE)
      file.copy(file.path(fixtures, files[[cik]]), dest)
    }
  }
  invisible(dir)
}
