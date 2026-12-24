# Integration test for energy_exp and energy_exp_cat3 on PUMF RData.
# Run from the cchsflow root:
#   Rscript ceps/cep-003-physical-activity/integration-test-energy-exp.R [database ...]
# Set CCHS_PUMF_RDATA to the folder of cchsflow-data PUMF RData files.
#
# Checks, for adults aged 18 and over:
#   1. energy_exp does not depend on the number of active days
#   2. from 2015, weekly MET-minutes (energy_exp * 420) do not exceed PAADVVOL,
#      Statistics Canada's volume of weekly activity. PAADVVOL also counts
#      active transportation, so it can be larger.
#   3. the 2015+ distribution is on the same scale as PACDEE (2001-2014)
#
# rec_with_table() evaluates derived variables one row at a time, which takes
# hours on a full file. The script therefore recodes the inputs with
# rec_with_table(), calls the derived functions on whole columns, and checks a
# sample of rows against rec_with_table() end to end.

suppressMessages(pkgload::load_all(quiet = TRUE))
vd <- read.csv("inst/extdata/variable_details.csv", stringsAsFactors = FALSE)
dir <- Sys.getenv("CCHS_PUMF_RDATA", "../cchsflow-data/data/sources/rdata")
cyc <- c(cchs2013_2014_p = "CCHS_2013_2014", cchs2015_2016_p = "CCHS_2015_2016",
         cchs2017_2018_p = "CCHS_2017_2018", cchs2019_2020_p = "CCHS_2019_2020")
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 0) cyc <- cyc[args]
inputs <- c("PAA_045", "PAA_050", "PAA_075", "PAA_080", "PAADVDYS", "PAADVVIG",
            "PAYDVTOA", "PAYDVADL", "PAYDVVIG", "PAYDVDYS")

for (db in names(cyc)) {
  e <- new.env(); load(file.path(dir, paste0(cyc[[db]], ".RData")), envir = e)
  d <- as.data.frame(get(ls(e)[1], envir = e)); names(d) <- toupper(names(d))
  derived <- "PAADVDYS" %in% names(d)
  src <- if (derived) c("DHHGAGE", inputs) else c("DHHGAGE", "PACDEE")
  recode <- function(rows, want) {
    out <- suppressWarnings(suppressMessages(rec_with_table(
      setNames(list(d[rows, src]), db), variables = want, database_name = db,
      variable_details = vd, log = FALSE, notes = FALSE)))
    if (is.data.frame(out)) out else out[[1]]
  }
  first <- c("DHHGAGE_cont", if (derived) inputs else "energy_exp")
  r <- recode(seq_len(nrow(d)), first)
  if (derived) {
    r$energy_exp <- suppressWarnings(do.call(
      calculate_energy_exp, unname(as.list(r[c("DHHGAGE_cont", inputs)]))))
    set.seed(2026); rows <- sort(sample(nrow(d), 60))
    end_to_end <- recode(rows, c(first, "energy_exp"))$energy_exp
    cat("\n60 sampled rows match rec_with_table():", isTRUE(all.equal(
      as.numeric(end_to_end), as.numeric(r$energy_exp[rows]))), "\n")
  }
  r$energy_exp_cat3 <- suppressWarnings(categorize_energy_exp(r$energy_exp))
  num <- function(x) as.numeric(haven::zap_labels(x))
  age <- as.numeric(as.character(r$DHHGAGE_cont)); w <- num(d$WTS_M)
  ee <- as.numeric(r$energy_exp); adult <- !is.na(age) & age >= 18
  ok <- adult & !is.na(ee)
  cat("\n=====", db, "adults", sum(adult), "with energy_exp", sum(ok), "\n")
  cat("weighted mean", round(weighted.mean(ee[ok], w[ok]), 2),
      " maximum", round(max(ee[ok]), 1), "\n")
  cat3 <- as.character(r$energy_exp_cat3); k <- ok & cat3 %in% c("1", "2", "3")
  cat("weighted % inactive, moderately active, active:",
      round(100 * tapply(w[k], cat3[k], sum) / sum(w[k]), 1), "\n")
  if (derived) {
    vol <- num(d$PAADVVOL); vol[vol >= 99996] <- NA
    j <- ok & !is.na(vol); mets <- round(ee * 420)
    cat("compared with PAADVVOL:", sum(j), " equal", round(100 * mean(mets[j] == vol[j]), 1),
        "%  exceeds it", sum(mets[j] > vol[j]), "\n")
    y <- !adult & !is.na(ee) & !is.na(age)
    cat("ages 12 to 17 with energy_exp", sum(y), if (any(y))
      paste(" weighted mean", round(weighted.mean(ee[y], w[y]), 2)), "\n")
  }
}
