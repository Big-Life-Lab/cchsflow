# L6 integration test for LBSDWSS and employment_status on PUMF RData.
# Run from the cchsflow root. Set CCHS_PUMF_RDATA to the folder of
# cchsflow-data PUMF RData files (CCHS_2001.RData ... CCHS_2022.RData).

suppressMessages(pkgload::load_all(quiet = TRUE))
vd <- read.csv("inst/extdata/variable_details.csv", stringsAsFactors = FALSE)
vars <- read.csv("inst/extdata/variables.csv", stringsAsFactors = FALSE)
dir <- Sys.getenv("CCHS_PUMF_RDATA", "../cchsflow-data/data/sources/rdata")
cyc <- c(cchs2001_p="CCHS_2001", cchs2003_p="CCHS_2003", cchs2005_p="CCHS_2005",
         cchs2007_2008_p="CCHS_2007_2008", cchs2009_2010_p="CCHS_2009_2010",
         cchs2011_2012_p="CCHS_2011_2012", cchs2013_2014_p="CCHS_2013_2014",
         cchs2015_2016_p="CCHS_2015_2016", cchs2017_2018_p="CCHS_2017_2018",
         cchs2019_2020_p="CCHS_2019_2020", cchs2022_p="CCHS_2022")
src <- c(cchs2001_p="LBFADWSS", cchs2003_p="LBFCDWSS", cchs2005_p="LBSEDWSS",
         cchs2015_2016_p="LBFDVWSS", cchs2017_2018_p="LBFDVWSS",
         cchs2019_2020_p="LBFDGWSS", cchs2022_p="LBFDGWSS")
for (db in names(cyc)) {
  e <- new.env(); load(file.path(dir, paste0(cyc[[db]], ".RData")), envir = e)
  d <- get(ls(e)[1], envir = e); names(d) <- toupper(names(d))
  s <- if (db %in% names(src)) src[[db]] else "LBSDWSS"
  want <- intersect(c("LBSDWSS","employment_status"),
                    vars$variable[grepl(db, vars$databaseStart, fixed = TRUE)])
  r <- suppressWarnings(suppressMessages(rec_with_table(setNames(list(d[, s, drop = FALSE]), db), variables = want,
          database_name = db, variable_details = vd, log = FALSE, notes = FALSE))); if (is.list(r) && !is.data.frame(r)) r <- r[[1]]
  cat("\n=====", db, "source", s, "n =", nrow(d), "\n")
  raw <- as.numeric(haven::zap_labels(d[[s]]))
  for (v in want) {
    out <- r[[v]]; if (is.null(out)) { cat("MISSING", v, "cols:", names(r), "\n"); next }
    lab <- ifelse(haven::is_tagged_na(out), paste0("NA(", haven::na_tag(out), ")"), as.character(as.numeric(out)))
    cat("--", v, "\n"); print(table(source = raw, harmonised = lab, useNA = "ifany"))
  }
}
