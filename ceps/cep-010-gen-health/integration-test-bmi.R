# Integration test for the BMI variables on the PUMF files.
# Run from the cchsflow root. Set CCHS_PUMF_RDATA to the folder of
# cchsflow-data PUMF RData files (CCHS_2001.RData ... CCHS_2022.RData).
#
# For each cycle: how many respondents have Statistics Canada's BMI and the
# derived BMI, how well the two agree, and the weighted share in each class.
# Inputs are recoded with rec_with_table(). The derived functions are then
# called on whole columns, because rec_with_table() calls them row by row;
# 30 respondents per cycle are also recoded end to end and compared.

suppressMessages(pkgload::load_all(quiet = TRUE))
vd <- read.csv("inst/extdata/variable_details.csv", stringsAsFactors = FALSE)
dir <- Sys.getenv("CCHS_PUMF_RDATA", "../cchsflow-data/data/sources/rdata")
cyc <- commandArgs(TRUE)
if (length(cyc) == 0) {
  cyc <- c("2001", "2003", "2005", "2007_2008", "2009_2010", "2011_2012",
           "2013_2014", "2015_2016", "2017_2018", "2019_2020", "2022")
}
num <- function(x) as.numeric(haven::zap_labels(x))
recode <- function(d, v, db) {
  as.data.frame(suppressWarnings(suppressMessages(rec_with_table(
    d, variables = v, database_name = db, variable_details = vd,
    log = FALSE, notes = FALSE))))
}
offered <- function(v, db) {
  any(vd$variable == v & grepl(paste0("\\b", db, "\\b"), vd$databaseStart))
}

for (cy in cyc) {
  db <- paste0("cchs", cy, "_p")
  e <- new.env()
  load(file.path(dir, paste0("CCHS_", cy, ".RData")), envir = e)
  d <- as.data.frame(get(ls(e)[1], envir = e))
  names(d) <- toupper(names(d))
  d <- d[, grepl("^DHH.*(GAGE|_SEX)$|^HWT|^WTS(AM|.*_M)$", names(d))]
  w <- num(d[[grep("^WTS", names(d))[1]]])
  cat("\n=====", db, "n =", nrow(d), "\n")

  if (offered("HWTGISW_cat2", db)) {
    r <- recode(d, "HWTGISW_cat2", db)$HWTGISW_cat2
    k <- r %in% c("1", "2")
    cat(sprintf("HWTGISW_cat2: %d classified, overweight or obese %.1f%%\n",
                sum(k), 100 * weighted.mean(r[k] == "2", w[k])))
  } else cat("HWTGISW_cat2: not offered\n")
  if (!offered("HWTGBMI_der", db)) { cat("HWTGBMI_der: not offered\n"); next }

  r <- recode(d, c("DHHGAGE_cont", "HWTGHTM", "HWTGWTK", "HWTGBMI"), db)
  age <- num(r$DHHGAGE_cont)
  pub <- num(r$HWTGBMI)
  der <- suppressWarnings(calculate_bmi(r$HWTGHTM, r$HWTGWTK))
  cls <- suppressWarnings(categorize_bmi_adult(der, r$DHHGAGE_cont))
  grp <- cut(age, c(0, 18, 65, 100), right = FALSE,
             labels = c("under 18", "18 to 64", "65 and over"))
  n <- function(x) as.vector(tapply(!is.na(x), grp, sum))
  print(data.frame(age = levels(grp), n = as.vector(table(grp)),
                   HWTGBMI = n(pub), HWTGBMI_der = n(der),
                   mean_der = round(as.vector(
                     tapply(num(der), grp, mean, na.rm = TRUE)), 1)),
        row.names = FALSE)
  both <- !is.na(der) & !is.na(pub)
  cat(sprintf("within 0.15 of HWTGBMI: %.2f%% of %d\n",
              100 * mean(abs(num(der) - pub)[both] <= 0.15), sum(both)))
  k <- cls %in% as.character(1:6)
  cat("HWTGBMI_der_cat6, weighted %:", paste(sprintf("%s = %.1f", 1:6,
    100 * vapply(1:6, function(i) weighted.mean(cls[k] == i, w[k]), 0)),
    collapse = ", "), "\n")

  set.seed(1)
  i <- sample(nrow(d), 30)
  s <- recode(d[i, ], c("DHHGAGE_cont", "HWTGHTM", "HWTGWTK", "HWTGBMI_der",
                        "HWTGBMI_der_cat6"), db)
  cat("30 respondents, end to end, same result:",
      isTRUE(all.equal(num(s$HWTGBMI_der), num(der)[i])) &&
        identical(as.character(s$HWTGBMI_der_cat6), as.character(cls)[i]), "\n")
}
