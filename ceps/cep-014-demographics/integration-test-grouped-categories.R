# Integration test for PUMF variables whose categories changed between cycles.
# Run from the cchsflow root. Set CCHS_PUMF_RDATA to the folder of
# cchsflow-data PUMF RData files (CCHS_2001.RData ... CCHS_2022.RData).
#
# Cross-tabulates source codes, with Statistics Canada's labels, by the
# harmonized value for each database that lists the variable.

suppressMessages(pkgload::load_all(quiet = TRUE))
vd <- read.csv("inst/extdata/variable_details.csv", stringsAsFactors = FALSE)
dir <- Sys.getenv("CCHS_PUMF_RDATA", "../cchsflow-data/data/sources/rdata")
cyc <- c("2001", "2003", "2005", "2007_2008", "2009_2010", "2011_2012",
         "2013_2014", "2015_2016", "2017_2018", "2019_2020", "2022")
want <- c("DHHGMS", "DHHGMS_cat2", "DHHGHSZ", "DHHGHSZ_cat2",
          "DHHGAGE_2005plus", "DHHGAGE_cat8", "DHHGAGE_cat5",
          "DHHGAGE_cat5_2005plus")

for (cy in cyc) {
  db <- paste0("cchs", cy, "_p")
  e <- new.env()
  load(file.path(dir, paste0("CCHS_", cy, ".RData")), envir = e)
  d <- as.data.frame(get(ls(e)[1], envir = e)); names(d) <- toupper(names(d))
  cat("\n=====", db, "n =", nrow(d), "\n")
  for (v in want) {
    rows <- vd[vd$variable == v & grepl(paste0("\\b", db, "\\b"), vd$databaseStart), ]
    if (nrow(rows) == 0) { cat("--", v, "not offered\n"); next }
    tokens <- trimws(strsplit(rows$variableStart[1], ",")[[1]])
    s <- sub(".*::", "", tokens[startsWith(tokens, paste0(db, "::"))])
    if (length(s) == 0) s <- gsub("\\[|\\]", "", tokens[startsWith(tokens, "[")])
    r <- suppressWarnings(suppressMessages(rec_with_table(
      setNames(list(d[, s, drop = FALSE]), db), variables = v,
      database_name = db, variable_details = vd, log = FALSE, notes = FALSE)))
    if (!is.data.frame(r)) r <- r[[1]]
    code <- as.numeric(haven::zap_labels(d[[s]])); lab <- attr(d[[s]], "labels")
    tab <- as.data.frame(table(code = code, value = as.character(r[[v]]),
                               useNA = "ifany"), stringsAsFactors = FALSE)
    tab <- tab[tab$Freq > 0, ]
    tab$label <- names(lab)[match(as.numeric(tab$code), lab)]
    tab <- tab[order(as.numeric(tab$code)), ]
    cat("--", v, "from", s, "\n")
    cat(sprintf("   %s [%s] -> %s: %d\n", tab$code, tab$label, tab$value, tab$Freq), sep = "")
  }
}
