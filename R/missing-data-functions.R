# ==============================================================================
# Missing data
# ==============================================================================
#
# Statistics Canada gives a missing answer one of four codes. They are always the
# four highest values of the field, so the last digit gives the reason:
#
#   reason       codes                      tag here
#   valid skip   6, 96, 996, 9.996, 999.96  a (not applicable)
#   don't know   7, 97, 997, 9.997, 999.97  b (missing)
#   refusal      8, 98, 998, 9.998, 999.98  b
#   not stated   9, 99, 999, 9.999, 999.99  b
#
# Source: CCHS 2015-2016 user guide, section 7.2. variable_details.csv says which
# codes each variable uses in each survey.
#
# Derived functions work in three steps:
#   1. clean_variables() turns the codes into tagged NAs.
#   2. The calculation uses tagged NAs only.
#   3. clean_variables() checks the result. It returns tagged NAs, or Statistics
#      Canada's codes if the user asks for output_format = "original".
#
# When inputs are missing for different reasons, step 2 follows the order in
# Statistics Canada's derived variable documents:
#   1. People the question is not about, such as non-drinkers, are not applicable.
#   2. If a required question has no answer, the result is not stated.
#   3. If the required questions were only skipped, the result is not applicable.
# A function writes 1 as its own condition, before it checks for missing values.
# get_priority_missing() does 2 and 3.

# ==============================================================================
# PUBLIC FUNCTIONS
# ==============================================================================

#' Find missing values
#'
#' Says which elements are missing in at least one of the variables. Use it after
#' \code{\link{clean_variables}}, in \code{dplyr::case_when()}.
#'
#' @param ... Variables to check. Any NA counts as missing, tagged or not.
#' @param auto_detect If TRUE (default), the numbers 996 to 999, 999.6 to 999.9, and
#'   999.96 to 999.99 also count as missing, so that the function works on uncleaned
#'   data. Use FALSE for a cleaned quantity that can really reach 996, such as
#'   minutes in a week.
#' @param output_format No longer used. It is accepted so that older code still runs.
#' @return Logical vector, as long as the longest variable.
#'
#' @examples
#' any_missing(c(1, 2, haven::tagged_na("a")), c(1, 999, 3))
#'
#' @export
any_missing <- function(..., auto_detect = TRUE, output_format = "tagged_na") {
  vars <- list(...)
  if (length(vars) == 0) return(logical(0))

  missing <- logical(max(lengths(vars)))
  for (x in vars) {
    i <- seq_along(x)
    if (auto_detect) x <- tag_high_codes(x)
    missing[i] <- missing[i] | is.na(x)
  }
  missing
}

#' Choose one reason when several values are missing
#'
#' Returns the missing value to use for each element. Not stated comes before not
#' applicable, as in Statistics Canada's derived variables: a required question
#' without an answer decides the result, even if another question was skipped. A blank
#' is used only if no variable gives a reason.
#'
#' People the question is not about are not applicable, whatever else is missing. The
#' derived function must check for them first, with a condition of its own.
#'
#' @param ... Variables to combine.
#' @param auto_detect Use FALSE for a cleaned quantity that can really reach 996. See
#'   \code{\link{any_missing}}.
#' @param output_format "tagged_na" (default), or "original" for the codes 996 and
#'   999. Inside a derived function, use tagged NAs and let
#'   \code{\link{clean_variables}} write the codes at the end.
#' @return Numeric vector, as long as the first variable. An element with no
#'   missing value is NA.
#'
#' @examples
#' # Not stated comes before not applicable
#' get_priority_missing(haven::tagged_na("a"), haven::tagged_na("b"))
#'
#' @export
get_priority_missing <- function(..., auto_detect = TRUE, output_format = "tagged_na") {
  vars <- list(...)
  if (length(vars) == 0) return(logical(0))

  n <- length(vars[[1]])
  result <- rep(NA_real_, n)
  for (x in vars) {
    i <- seq_len(min(n, length(x)))
    x <- if (auto_detect) tag_high_codes(x[i]) else x[i]
    # Not stated replaces any other reason, and any reason replaces a blank
    no_reason <- is.na(haven::na_tag(result[i]))
    use <- haven::is_tagged_na(x, "b") | (is.na(x) & no_reason)
    result[i][use] <- x[use]
  }

  if (output_format == "original") write_codes(result, 996, 999) else result
}

#' Give one missing value
#'
#' Use it in a derived function where the logic decides that a result is missing.
#'
#' @param missing_type "not_applicable" (the question does not apply to this person)
#'   or "not_stated" (it applies, and there is no usable answer).
#' @param variable_name Name of the variable in variable_details.csv.
#' @param output_format "tagged_na" (default), or "original" for the variable's
#'   Statistics Canada code.
#' @return One missing value: NA(a) or NA(b), or the variable's code for "not
#'   applicable" or "not stated". A variable without codes of its own uses 996 and
#'   999. If every code could be a real value, the result is NA(a) or NA(b).
#'
#' @examples
#' assign_missing("not_applicable", "DHHGAGE_cont")
#' assign_missing("not_applicable", "DHHGAGE_cont", "original")
#' assign_missing("not_stated", "DHHGAGE_cont", "original")
#'
#' @export
assign_missing <- function(missing_type, variable_name, output_format = "tagged_na") {
  if (!missing_type %in% c("not_applicable", "not_stated")) {
    stop("missing_type must be 'not_applicable' or 'not_stated'")
  }
  if (!output_format %in% c("tagged_na", "original")) {
    stop("output_format must be 'tagged_na' or 'original'")
  }
  if (is.null(variable_name) || variable_name == "") {
    stop("variable_name cannot be NULL or empty")
  }

  if (output_format == "original") return(missing_rules(variable_name)[[missing_type]])
  haven::tagged_na(if (missing_type == "not_applicable") "a" else "b")
}

# ==============================================================================
# THE CODES OF EACH VARIABLE
# ==============================================================================

# Codes that are too high to be the answer to most questions. They count as missing even
# if the worksheet does not list them, unless the variable has real values that high.
.high_codes <- data.frame(
  code = c(996, 999.6, 999.96, 997:999, 999.7, 999.8, 999.9, 999.97, 999.98, 999.99),
  tag = rep(c("a", "b"), c(3, 9))
)

# Rules already read in this session, by variable name
.missing_rules <- new.env(parent = emptyenv())

#' Missing codes and real values of one variable
#'
#' @param name Name of the variable in variable_details.csv.
#' @return List with:
#'   codes, tags: every missing code, and "a" or "b" for each.
#'   not_applicable, not_stated: what to write for an answer without a code.
#'   points, ranges: the real values. Both are NULL if they cannot be checked.
#'   otherwise: the tag for a value that is neither a code nor real, or NULL.
#' @noRd
missing_rules <- function(name) {
  if (is.null(.missing_rules[[name]])) .missing_rules[[name]] <- read_missing_rules(name)
  .missing_rules[[name]]
}

#' Read the rules of one variable from variable_details.csv
#'
#' The same number can be a code in one survey and a real value in another. A
#' category or a midpoint is always real. So are 6 to 9 if another survey copies them:
#' SMK_09C, for example, holds numbers of years, except in 2001. From 96 up, a number
#' is read the way that most surveys use it, and as a code in a tie.
#'
#' @noRd
read_missing_rules <- function(name, sheet = load_worksheet_metadata("variable_details", use_rdata = FALSE)) {
  rows <- sheet[sheet$variable == name, ]
  if (nrow(rows) == 0) return(default_missing_rules(name))

  # Rows for a function's result have no codes or ranges to read
  is_result <- grepl("^Func::", rows$recEnd)
  results <- rows[is_result, ]
  rows <- rows[!is_result & !rows$recStart %in% c("N/A", "NA::a", "NA::b"), ]
  surveys <- strsplit(rows$databaseStart, " *, *")
  is_missing <- grepl("^NA::", rows$recEnd)
  is_copy <- rows$recEnd == "copy"

  # Real values: categories and midpoints, and ranges that are copied
  points <- suppressWarnings(as.numeric(rows$recEnd))
  points <- unique(points[!is.na(points)])
  ranges <- lapply(rows$recStart[is_copy], copied_range)
  highest <- max(0, points, vapply(ranges, function(range) range$max, 0))
  is_category <- all(rows$typeEnd == "cat")

  # One line for each code in each survey
  listed <- lapply(which(is_missing & rows$recStart != "else"), function(i) {
    expand.grid(code = codes_in(rows$recStart[i]), survey = surveys[[i]],
                tag = sub("NA::", "", rows$recEnd[i]), stringsAsFactors = FALSE)
  })
  none <- data.frame(code = numeric(), survey = character(), tag = character())
  listed <- do.call(rbind, c(list(none), listed))

  # Within one survey a code comes before a copied range, which is often too wide
  is_real <- function(code) {
    using <- unique(listed$survey[listed$code == code])
    inside <- vapply(ranges, function(range) in_range(code, range), TRUE)
    copying <- setdiff(unlist(surveys[is_copy][inside]), using)
    code %in% points || (length(copying) > 0 && (code < 96 || length(copying) > length(using)))
  }

  # 996 to 999 are codes as well, unless real values can be that high
  codes <- listed[!duplicated(listed$code), c("code", "tag")]
  high <- if (is_category || highest < 996) .high_codes
  codes <- rbind(codes, high[!high$code %in% codes$code, ])
  codes <- codes[!vapply(codes$code, is_real, TRUE), ]

  # An answer without a code gets the codes that most surveys use, if they are safe
  pairs <- vapply(split(listed, listed$survey), function(one) {
    width <- sub(".$", "", max(one$code))
    skip <- one$code[one$tag == "a"]
    paste(if (length(skip)) max(skip) else paste0(width, 6), paste0(width, 9))
  }, "")
  pairs <- c(names(sort(table(pairs), decreasing = TRUE)), if (length(high)) "996 999")
  safe <- Filter(function(pair) !is_real(pair[1]) && !is_real(pair[2]),
                 lapply(strsplit(as.character(pairs), " "), as.numeric))
  written <- if (length(safe)) safe[[1]] else haven::tagged_na("a", "b")

  # Categories are the same in every survey, so they can always be checked. A continuous
  # variable can have real values that are not listed here if it only holds the midpoints
  # of groups. So can a calculation, such as energy_exp, unless it only passes on an input
  # with the same range, as it does for the smoking ages.
  inputs <- unlist(regmatches(results$variableStart, gregexpr("[A-Za-z0-9_]+", results$variableStart)))
  passes_on <- any(sheet$variable %in% inputs & sheet$recEnd == "copy" &
                     sheet$recStart %in% rows$recStart[is_copy])
  can_check <- if (is_category) {
    length(points) > 0
  } else {
    any(is_copy) && (nrow(results) == 0 || passes_on)
  }
  otherwise <- rows$recEnd[rows$recStart == "else" & is_missing]

  list(codes = codes$code, tags = codes$tag, not_applicable = written[1], not_stated = written[2],
       points = if (can_check) points, ranges = if (can_check) ranges,
       otherwise = if (can_check && length(otherwise)) sub("NA::", "", otherwise[1]))
}

#' Rules for a name that is not in variable_details.csv
#' @noRd
default_missing_rules <- function(name) {
  warning("Variable '", name, "' has no rules in variable_details.csv, so 6 to 9, 96 to 99, ",
          "and 996 to 999 were all read as missing codes.", call. = FALSE)
  pattern <- .default_cchs_pattern()
  list(codes = c(pattern$na_a_codes, pattern$na_b_codes),
       tags = rep(c("a", "b"), lengths(pattern[c("na_a_codes", "na_b_codes")])),
       not_applicable = 996, not_stated = 999)
}

#' Default missing codes, from the CCHS missing-data schema
#'
#' @return List with na_a_codes and na_b_codes: the codes of every width in
#'   inst/metadata/schemas/cchs/cchs_missing_data.yaml.
#' @noRd
.default_cchs_pattern <- function() {
  widths <- load_cchs_missing_data()$pattern_definitions$patterns
  codes <- function(reason) {
    found <- lapply(widths, function(width) {
      width$priority_hierarchy[[reason]][c("original_codes", "decimal_codes")]
    })
    sort(unique(as.numeric(unlist(found))))
  }
  list(na_a_codes = codes("not_applicable"), na_b_codes = codes("missing_data"))
}

#' List the codes in a worksheet cell
#'
#' @param cell A code, a range, or a list, such as "996", "[9.997,9.999]", or "[7,8,9]".
#' @return Numeric vector, such as 9.997, 9.998, 9.999.
#' @noRd
codes_in <- function(cell) {
  ends <- strsplit(gsub("[][ ]", "", cell), ",")[[1]]
  decimals <- max(nchar(sub("^[^.]*[.]?", "", ends)))
  ends <- as.numeric(ends)
  round(seq(ends[1], ends[length(ends)], by = 10^-decimals), decimals)
}

#' Range of the values that a "copy" rule copies
#' @param cell A range, a number, or "else", which copies every number without a rule.
#' @noRd
copied_range <- function(cell) {
  if (cell == "else") return(parse_range_notation("[-inf,inf]"))
  if (!grepl(",", cell)) cell <- paste0("[", cell, ",", cell, "]")
  parse_range_notation(cell, expand_integers = FALSE)
}

#' Is each number inside a range from parse_range_notation()?
#' @noRd
in_range <- function(x, range) {
  above <- if (range$min_inclusive) x >= range$min else x > range$min
  below <- if (range$max_inclusive) x <= range$max else x < range$max
  above & below
}

# ==============================================================================
# CODES AND TAGS
# ==============================================================================

#' Replace the elements that have a tag with that tagged NA
#' @noRd
set_tags <- function(x, tag) {
  # Only a double can hold a tag, and a labelled integer is not converted by itself
  if (is.integer(x)) storage.mode(x) <- "double"
  for (one in unique(tag[!is.na(tag)])) x[tag %in% one] <- haven::tagged_na(one)
  x
}

#' Turn the high codes into tagged NAs, whatever the variable
#' @noRd
tag_high_codes <- function(x) {
  if (!is.numeric(x)) return(x)
  set_tags(x, .high_codes$tag[match(x, .high_codes$code)])
}

#' Turn tagged NAs into codes
#' @noRd
write_codes <- function(x, not_applicable, not_stated) {
  is_a <- haven::is_tagged_na(x, "a")
  is_b <- haven::is_tagged_na(x, "b")
  x[is_a] <- not_applicable
  x[is_b] <- not_stated
  as.numeric(x)
}
