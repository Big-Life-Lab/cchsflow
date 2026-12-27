# ==============================================================================
# Cleaning the inputs and results of derived functions
# ==============================================================================
#
# clean_variables() is the first and last step of every derived function. See
# missing-data-functions.R for the missing codes and how they are read.

#' Clean variables before or after a calculation
#'
#' Uses the rules in variable_details.csv to find missing answers, and values that
#' are out of range.
#'
#' @details
#' A value is missing if it is one of the variable's codes, or a label such as
#' "NA(a)" or "Not stated". The numbers 996 to 999 are codes for every variable that
#' has no real values that high.
#'
#' If the worksheet lists every real value, any other value becomes not stated. The
#' worksheet does not do so for midpoints of groups, or for most calculated variables.
#'
#' The rules of all surveys are used together, because a derived function is not told
#' which survey the data come from. If a number is a code in one survey and a real
#' value in another, 6 to 9 count as values. Higher numbers are read the way that most
#' surveys use them.
#'
#' @param vars Named list of variables. The names must be in variable_details.csv.
#' @param output_format "tagged_na" (default) returns NA(a) for not applicable and
#'   NA(b) for don't know, refusal, and not stated. "original" returns Statistics
#'   Canada's codes: each code as it was in the data, and the variable's code for
#'   not applicable or not stated where the data had none.
#' @param check_length Stop if the variables have different lengths (default TRUE).
#' @return Named list of cleaned variables.
#' @export
#'
#' @examples
#' # Cigarettes a day, with the codes for valid skip, don't know, and not stated
#' cigarettes <- c(10, 996, 997, 999)
#' clean_variables(list(SMK_204 = cigarettes))
#' clean_variables(list(SMK_204 = cigarettes), output_format = "original")
#'
#' # The code depends on the variable. Height uses 9.996 to 9.999
#' clean_variables(list(HWTGHTM = c(1.75, 9.996, 9.999), SMK_204 = c(10, 996, 999)))
clean_variables <- function(vars, output_format = "tagged_na", check_length = TRUE) {
  check_clean_arguments(vars, output_format, check_length)
  Map(clean_variable, vars, names(vars), output_format)
}

#' Clean one variable
#' @noRd
clean_variable <- function(x, name, output_format) {
  if (length(x) == 0) return(x)
  if (is.factor(x) || is.character(x)) x <- coerce_cchs_label_strings(as.character(x))
  rules <- missing_rules(name)

  value <- as.double(x)
  code <- match(value, rules$codes)
  tag <- ifelse(is.na(code), haven::na_tag(value), rules$tags[code])

  if (!is.null(rules$otherwise)) {
    real <- value %in% rules$points
    for (range in rules$ranges) real <- real | in_range(value, range)
    tag[!is.na(value) & is.na(code) & !real] <- rules$otherwise
  }

  # Codes that were in the data are kept as they are. Only tags have to be written.
  if (output_format == "original") {
    tagged <- set_tags(value, ifelse(is.na(code), tag, NA))
    return(write_codes(tagged, rules$not_applicable, rules$not_stated))
  }
  set_tags(x, tag)
}

#' Stop with a clear message if clean_variables() cannot use its arguments
#' @noRd
check_clean_arguments <- function(vars, output_format, check_length) {
  if (is.null(vars) || length(vars) == 0) {
    stop("vars parameter is required and must be a non-empty list")
  }
  if (!is.list(vars)) {
    stop("vars must be a named list")
  }
  if (is.null(names(vars)) || any(names(vars) == "")) {
    stop("All variables in vars list must be named")
  }
  if (!output_format %in% c("tagged_na", "original")) {
    stop("output_format must be 'tagged_na' or 'original'")
  }
  if (!is.logical(check_length) || length(check_length) != 1) {
    stop("check_length must be a single logical value (TRUE or FALSE)")
  }

  given <- vars[!vapply(vars, is.null, TRUE)]
  for (name in names(given)) {
    if (!is.atomic(given[[name]])) {
      stop("Variable '", name, "' must be a vector or factor, not ", class(given[[name]])[1])
    }
    if (length(given[[name]]) == 0) {
      warning("Variable '", name, "' is empty and will return empty result")
    }
  }

  if (check_length && length(unique(lengths(given))) > 1) {
    if (length(given) == 2) {
      stop(paste(names(given), collapse = " and "), " must have the same length")
    }
    stop("All input vectors (", paste(names(given), collapse = ", "), ") must have the same length")
  }
}

#' Coerce CCHS Label Strings to Numeric with Tagged NAs
#'
#' Converts character input to numeric while mapping recognized CCHS
#' missing-data labels to tagged NAs. Handles values arriving as labelled
#' strings (e.g. from sjlabelled exports) or as rec_with_table() factor
#' levels ("NA(a)", "NA(b)"), where plain as.numeric() would silently
#' collapse the not-applicable / not-stated distinction to NA.
#'
#' @param x Character vector
#' @return Numeric vector with tagged NAs for recognized labels; other
#'   non-numeric strings become plain NA
#' @noRd
coerce_cchs_label_strings <- function(x) {
  labels <- tolower(trimws(x))
  result <- suppressWarnings(as.numeric(x))

  na_a_labels <- c("not applicable", "valid skip", "na(a)", "na::a")
  na_b_labels <- c(
    "missing", "not stated", "don't know", "dont know", "refusal",
    "na(b)", "na::b"
  )

  result[labels %in% na_a_labels] <- haven::tagged_na("a")
  result[labels %in% na_b_labels] <- haven::tagged_na("b")

  result
}

#' Normalize Input Lengths for Derived Variable Functions
#'
#' Validates that all inputs share a common length, recycling length-1
#' (scalar) inputs to the longest length. Mismatched multi-element vectors
#' raise an error rather than silently flooding the result with NAs.
#'
#' @param vars Named list of input vectors
#' @return List with `vars` (recycled inputs) and `n` (common length)
#' @noRd
normalize_input_lengths <- function(vars) {
  lengths <- vapply(vars, length, integer(1))
  n <- max(lengths)

  if (n == 0) {
    return(list(vars = vars, n = 0L))
  }

  if (!all(lengths %in% c(1L, n))) {
    stop(
      "All input vectors (", paste(names(vars), collapse = ", "),
      ") must have the same length (or length 1, which is recycled)"
    )
  }

  needs_recycling <- lengths == 1L & n > 1L
  vars[needs_recycling] <- lapply(vars[needs_recycling], rep_len, n)

  list(vars = vars, n = n)
}

#' Expand NULL optional inputs to NA vectors
#'
#' Replaces the common pattern of manually expanding NULL optional parameters
#' to NA vectors of the correct length. Used in Step 1 of derived variable
#' functions that have optional inputs (e.g., calculate_pack_years).
#'
#' @param vars Named list of optional input variables (may contain NULLs)
#' @param n Integer length for the NA vectors (from primary required inputs)
#' @return Named list with NULLs replaced by rep(NA_real_, n)
#' @noRd
expand_null_inputs <- function(vars, n) {
  for (name in names(vars)) {
    if (is.null(vars[[name]])) {
      vars[[name]] <- rep(NA_real_, n)
    }
  }
  vars
}

#' Pass-through for worksheet-routed derived variables
#'
#' Standard implementation for derived variables where the worksheet handles
#' PUMF/Master source routing. The function receives a single input, cleans it
#' using `clean_variables()` metadata, and returns the result.
#'
#' This eliminates boilerplate for variables like `age_start_smoking`,
#' `age_first_cigarette`, and `smoked_100_lifetime` where the function body
#' is identical: NULL check, empty check, clean, return.
#'
#' @param value Numeric vector. The input value(s) from the worksheet-routed
#'   source variable. NULL if the variable is not in the dataset.
#' @param variable_name Character. The cchsflow variable name (e.g.,
#'   "age_start_smoking"). Used for `clean_variables()` pattern lookup and
#'   `assign_missing()` labelling.
#' @param output_format Character. Output format ("tagged_na" or "original").
#'
#' @return Cleaned numeric vector with missing codes in the requested format.
#'   Returns a single NA::b for NULL input, `numeric(0)` for empty input.
#'
#' @examples
#' \dontrun{
#' # Inside a derived variable function:
#' calculate_age_start_smoking <- function(age_start_smoking = NULL,
#'                                         output_format = "tagged_na") {
#'   derive_passthrough(age_start_smoking, "age_start_smoking", output_format)
#' }
#' }
#'
#' @noRd
derive_passthrough <- function(value, variable_name, output_format = "tagged_na") {

  # NULL input — variable not in dataset
  if (is.null(value)) {
    return(assign_missing("not_stated", variable_name, output_format))
  }

  # Empty input
  if (length(value) == 0) return(numeric(0))

  # Clean using variable_details.csv metadata and return
  cleaned <- clean_variables(
    vars = stats::setNames(list(value), variable_name),
    output_format = output_format
  )

  return(cleaned[[variable_name]])
}

#' Encode tagged NAs as factor-safe strings
#'
#' Converts tagged NAs in a numeric vector to their string equivalents
#' ("NA(a)", "NA(b)", "NA(c)") so they survive factor conversion in
#' recodeflow's rec_with_table(). Only touches elements that are tagged
#' NAs — if no tagged NAs are present, returns the vector unchanged.
#'
#' @param x Numeric vector, possibly containing tagged NAs.
#' @return The original vector if no tagged NAs are present; otherwise a
#'   character vector with tagged NA positions replaced by "NA(a)" etc.
#'   (valid codes coerce to character as a side effect of R's type rules).
#' @noRd
prep_cat_output <- function(x) {
  idx_a <- haven::is_tagged_na(x, "a")
  idx_b <- haven::is_tagged_na(x, "b")
  idx_c <- haven::is_tagged_na(x, "c")
  if (!any(idx_a | idx_b | idx_c)) return(x)
  out <- as.character(x)
  out[idx_a] <- "NA(a)"
  out[idx_b] <- "NA(b)"
  out[idx_c] <- "NA(c)"
  out
}

#' Range notation parser for variable_details.csv
#'
#' Parses range notation from variable_details.csv supporting both integer ranges
#' (like [7,9] meaning integers 7,8,9) and continuous ranges (like [18.5,25) meaning
#' 18.5 ≤ x < 25).
#'
#' @param range_string Character string containing range notation
#' @param range_type Character indicating expected range type:
#'   - "auto" (default): Auto-detect based on bracket notation and decimal values
#'   - "integer": Force integer range interpretation (generates sequence)
#'   - "continuous": Force continuous range interpretation
#' @param expand_integers Logical. If TRUE and range_type is "integer",
#'   returns all integers in the range as a vector
#'
#' @return For continuous ranges: List with min, max, min_inclusive, max_inclusive
#'   For integer ranges: List with min, max, values (if expand_integers=TRUE)
#'   Returns NULL if parsing fails
#'
#' @details
#' **Supported Patterns:**
#' - Integer ranges: `[7,9]` → integers 7,8,9
#' - Continuous ranges: `[18.5,25)` → 18.5 ≤ x < 25
#' - Continuous ranges: `[18.5,25]` → 18.5 ≤ x ≤ 25
#' - Infinity ranges: `[30,inf)` → x ≥ 30
#' - Special codes: `NA::a`, `NA::b`, `copy`, `else` (passed through unchanged)
#' - Function calls: `Func::function_name` (passed through unchanged)
#'
#' **Mathematical Bracket Notation:**
#' - `[a,b]` - Closed interval: a ≤ x ≤ b
#' - `[a,b)` - Half-open interval: a ≤ x < b
#' - `(a,b]` - Half-open interval: a < x ≤ b
#' - `(a,b)` - Open interval: a < x < b
#'
#' **Auto-Detection Logic:**
#' - Contains decimal values → continuous range
#' - Uses mathematical bracket notation `[a,b)` → continuous range
#' - Simple `[integer,integer]` → integer range (generates sequence)
#' - Contains "inf" → continuous range
#'
#' @examples
#' \dontrun{
#' # Integer ranges (existing pattern)
#' parse_range_notation("[7,9]")
#' # Returns: list(min=7, max=9, values=c(7,8,9), type="integer")
#'
#' # Continuous ranges
#' parse_range_notation("[18.5,25)")
#' # Returns: list(min=18.5, max=25, min_inclusive=TRUE, max_inclusive=FALSE, type="continuous")
#'
#' parse_range_notation("[30,inf)")
#' # Returns: list(min=30, max=Inf, min_inclusive=TRUE, max_inclusive=FALSE, type="continuous")
#'
#' # Special cases
#' parse_range_notation("NA::a")   # Returns: list(type="special", value="NA::a")
#' parse_range_notation("copy")    # Returns: list(type="special", value="copy")
#' parse_range_notation("else")    # Returns: list(type="special", value="else")
#' }
#'
#' @keywords internal
parse_range_notation <- function(range_string, range_type = "auto", expand_integers = TRUE) {
  # Handle NULL, NA, or empty inputs
  if (is.null(range_string) || is.na(range_string) || range_string == "" || range_string == "N/A") {
    return(NULL)
  }

  # Clean input
  range_clean <- trimws(range_string)

  # Handle special codes (NA::a, NA::b, copy, else, etc.)
  if (grepl("^(NA::[ab]|copy|else)$", range_clean)) {
    return(list(
      type = "special",
      value = range_clean
    ))
  }

  # Handle function calls (Func::function_name)
  if (grepl("^Func::", range_clean)) {
    return(list(
      type = "function",
      value = range_clean
    ))
  }

  # Handle single numeric values (not ranges)
  if (grepl("^[0-9]+\\.?[0-9]*$", range_clean)) {
    numeric_val <- as.numeric(range_clean)
    return(list(
      type = "single_value",
      value = numeric_val,
      min = numeric_val,
      max = numeric_val
    ))
  }

  # Parse bracket notation ranges using simple character analysis
  first_char <- substr(range_clean, 1, 1)
  last_char <- substr(range_clean, nchar(range_clean), nchar(range_clean))

  if (!first_char %in% c("[", "(") || !last_char %in% c("]", ")")) {
    return(NULL)
  }

  # Extract bracket types
  left_bracket <- first_char
  right_bracket <- last_char

  # Extract content between brackets
  inner_content <- substr(range_clean, 2, nchar(range_clean) - 1)

  # Find comma position
  comma_pos <- regexpr(",", inner_content)
  if (comma_pos[1] == -1) {
    return(NULL)
  }

  min_str <- trimws(substr(inner_content, 1, comma_pos[1] - 1))
  max_str <- trimws(substr(inner_content, comma_pos[1] + 1, nchar(inner_content)))

  # Parse min value (handle "inf" and numeric values)
  if (tolower(min_str) == "inf") {
    min_val <- Inf
  } else {
    min_val <- suppressWarnings(as.numeric(min_str))
    if (is.na(min_val)) {
      return(NULL)
    }
  }

  # Parse max value (handle "inf" and numeric values)
  if (tolower(max_str) == "inf") {
    max_val <- Inf
  } else {
    max_val <- suppressWarnings(as.numeric(max_str))
    if (is.na(max_val)) {
      return(NULL)
    }
  }

  # Determine inclusivity from bracket types
  min_inclusive <- (left_bracket == "[")
  max_inclusive <- (right_bracket == "]")

  # Auto-detect range type if not specified
  if (range_type == "auto") {
    has_mathematical_notation <- (!min_inclusive || !max_inclusive)
    has_decimals <- (min_val != floor(min_val)) || (max_val != floor(max_val))
    has_infinity <- is.infinite(min_val) || is.infinite(max_val)

    if (has_mathematical_notation || has_decimals || has_infinity) {
      range_type <- "continuous"
    } else {
      range_type <- "integer"
    }
  }

  # Build result based on detected/specified type
  if (range_type == "integer") {
    if (expand_integers && is.finite(min_val) && is.finite(max_val)) {
      integer_values <- seq(from = as.integer(min_val), to = as.integer(max_val), by = 1)
    } else {
      integer_values <- NULL
    }

    return(list(
      type = "integer",
      min = as.integer(min_val),
      max = as.integer(max_val),
      values = integer_values,
      min_inclusive = min_inclusive,
      max_inclusive = max_inclusive
    ))

  } else if (range_type == "continuous") {
    return(list(
      type = "continuous",
      min = min_val,
      max = max_val,
      min_inclusive = min_inclusive,
      max_inclusive = max_inclusive
    ))
  }

  # Fallback for unrecognized type
  return(NULL)
}
