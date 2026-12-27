#' @title Categorize immigration status
#'
#' @description
#' Derives an 8-category immigration classification combining immigrant
#' status, country of birth, ethnicity (white / visible minority), and
#' recency of arrival.
#'
#' @details
#' Works for both PUMF and Master CCHS files; the worksheet supplies
#' database-appropriate feeder variables for each cycle block. Ethnicity
#' uses 1 = White regardless of source granularity (PUMF 2-category or
#' Master 7-category). This variable only covers pre-2019 cycles; 2019+
#' cycles use SDCDVVM which has a different category structure. Years in
#' Canada splits immigrants into recent (< 10 years) and established
#' (>= 10 years); this parameter is not used for Canada-born respondents.
#' Ethnicity is intentionally not cleaned via \code{clean_variables()}
#' because it can be either the PUMF 2-category or Master 7-category
#' variable.
#'
#' @param immigrant_status Immigrant status (1 = immigrant,
#'   2 = non-immigrant).
#' @param born_canada Country of birth (1 = Canada, 2 = outside Canada).
#' @param ethnicity Ethnicity (1 = White, > 1 = visible minority).
#' @param years Time in Canada in years (continuous). Values < 10 are
#'   recent; values >= 10 are established.
#' @param output_format Output missing data format: "tagged_na" (default)
#'   or "original".
#'
#' @return Integer vector: 1 = White Canada-born, 2 = visible minority
#'   Canada-born, 3 = White immigrant recent, 4 = visible minority
#'   immigrant recent, 5 = White immigrant established, 6 = visible
#'   minority immigrant established, 7 = White non-immigrant foreign-born,
#'   8 = visible minority non-immigrant foreign-born. Missing data:
#'   \code{haven::tagged_na("a")} (not applicable),
#'   \code{haven::tagged_na("b")} (not stated/invalid).
#'
#' @examples
#' # Scalar
#' categorize_immigration(1, 2, 2, 4.5)  # 4 (VM immigrant, recent)
#' categorize_immigration(2, 1, 1, 0)    # 1 (White, Canada-born)
#'
#' @seealso \code{\link{calculate_pct_time}}
#'
#' @export
categorize_immigration <- function(immigrant_status, born_canada, ethnicity,
                                   years, output_format = "tagged_na") {
  # Note: ethnicity intentionally NOT cleaned via clean_variables() because
  # it can be either PUMF 2-cat or Master 7-cat — metadata-driven range
  # validation would reject valid Master values. Missing detection uses
  # direct tagged_na checks instead.

  # rec_with_table() passes text and factors. as.numeric() would lose "NA(a)" and
  # "NA(b)", and give the position of a factor level instead of its label.
  to_number <- function(x) {
    if (is.factor(x) || is.character(x)) x <- coerce_cchs_label_strings(as.character(x))
    as.double(x)
  }
  immigrant_status <- to_number(immigrant_status)
  born_canada <- to_number(born_canada)
  ethnicity <- to_number(ethnicity)
  years <- to_number(years)

  result <- dplyr::case_when(
    # Canada-born (non-immigrant): years not consulted
    immigrant_status == 2 & born_canada == 1 & ethnicity == 1 ~ 1L,  # White
    immigrant_status == 2 & born_canada == 1 & ethnicity >  1 ~ 2L,  # VM
    # Immigrant, born outside Canada, recent (< 10 years)
    immigrant_status == 1 & born_canada == 2 & ethnicity == 1 & years <  10 ~ 3L,
    immigrant_status == 1 & born_canada == 2 & ethnicity >  1 & years <  10 ~ 4L,
    # Immigrant, born outside Canada, established (10+ years)
    immigrant_status == 1 & born_canada == 2 & ethnicity == 1 & years >= 10 ~ 5L,
    immigrant_status == 1 & born_canada == 2 & ethnicity >  1 & years >= 10 ~ 6L,
    # Non-immigrant, born outside Canada
    immigrant_status == 2 & born_canada == 2 & ethnicity == 1 ~ 7L,  # White
    immigrant_status == 2 & born_canada == 2 & ethnicity >  1 ~ 8L,  # VM
    # A question without an answer comes before a skipped one
    haven::is_tagged_na(immigrant_status, "b") |
      haven::is_tagged_na(born_canada, "b") |
      haven::is_tagged_na(ethnicity, "b") |
      haven::is_tagged_na(years, "b") ~ haven::tagged_na("b"),
    haven::is_tagged_na(immigrant_status, "a") |
      haven::is_tagged_na(born_canada, "a") |
      haven::is_tagged_na(ethnicity, "a") |
      haven::is_tagged_na(years, "a") ~ haven::tagged_na("a"),
    TRUE ~ haven::tagged_na("b")
  )

  output_cleaned <- clean_variables(vars = list(
    immigration_der = result
  ), output_format = output_format)

  prep_cat_output(output_cleaned$immigration_der)
}
