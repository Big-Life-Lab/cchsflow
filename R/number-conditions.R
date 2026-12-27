#' Count chronic conditions
#'
#' Holds the rule that the four functions below share. It follows Statistics Canada's
#' usual rule for a sum: if any answer is missing, so is the total.
#'
#' @param ... Conditions, coded 1 (yes) or 2 (no).
#' @param resp_condition_der Respiratory condition, coded 1 or 2 (yes) or 3 (no).
#' @param CCC_051 Arthritis, coded 1 (yes) or 2 (no).
#' @param arthritis_not_asked,bronchitis_not_asked TRUE for people whose survey did not
#'   ask them that question. It is then left out, and the rest are counted.
#' @return The number of conditions, or "5+". It is "NA(b)" if any answer is missing, or
#'   "NA(a)" if every question was skipped.
#' @noRd
count_conditions <- function(..., resp_condition_der, CCC_051,
                             arthritis_not_asked = FALSE, bronchitis_not_asked = FALSE) {
  others <- list(...)
  # %in% compares the label of a factor. as.numeric() would give its position.
  has <- c(lapply(c(others, list(CCC_051)), `%in%`, 1), list(resp_condition_der %in% 1:2))
  yes <- Reduce(`+`, has)
  result <- if_else2(yes >= 5, "5+", yes)

  complete <- Reduce(`&`, c(
    lapply(others, `%in%`, 1:2),
    list(
      CCC_051 %in% 1:2 | arthritis_not_asked,
      resp_condition_der %in% 1:3 | bronchitis_not_asked
    )
  ))
  if (all(complete)) return(result)

  # Not applicable only if every question was skipped
  skipped <- lapply(c(others, list(CCC_051, resp_condition_der)), was_skipped)
  result[!complete] <- "NA(b)"
  result[Reduce(`&`, skipped)] <- "NA(a)"
  result
}

#' Was the question skipped (valid skip, or not applicable)?
#' @noRd
was_skipped <- function(x) {
  haven::is_tagged_na(x, "a") | as.character(x) %in% c("NA(a)", "6")
}

#' Is the person 12 to 14 years old? FALSE if the age is missing or not given.
#' @noRd
is_12_to_14 <- function(age) {
  if (is.null(age)) return(FALSE)
  age <- suppressWarnings(as.numeric(as.character(age)))
  !is.na(age) & age >= 12 & age < 15
}

#' @title Number of chronic conditions (5 chronic conditions, without mood disorder)
#'
#' @description This function generates a derived variable (number_conditions)
#'  for the 2001 CCHS cycle. It counts five CCHS-defined conditions (heart
#'  disease, cancer, stroke, bowel disorder, and arthritis) plus the derived
#'  respiratory condition variable. Mood disorder (CCC_280) was not collected
#'  in the 2001 cycle.
#'
#' @param CCC_121 variable indicating if respondent has heart disease (1 =
#'  respondent has heart disease, 2 = respondent does not have heart disease)
#'
#' @param CCC_131 variable indicating if respondent has active cancer (1 =
#'  respondent has active cancer, 2 =  respondent does not have active cancer)
#'
#' @param CCC_151 variable indicating if respondent suffers from the effects
#'  of a stroke (1 = respondent suffers from stroke effects, 2 = respondent
#'  does not suffer from stroke effects)
#'
#' @param CCC_171 variable indicating if respondent has a bowel disorder (1 =
#'  respondent has bowel disorder, 2 = respondent does not have a bowel
#'  disorder)
#'
#' @param resp_condition_der derived variable indicating if respondent has a
#'  respiratory condition (1 = respondent is over the age of 35 and has
#'  a respiratory condition, 2 = respondent is under the age of 35 and has a
#'  respiratory conditions, 3 = respondent does not have a respiratory
#'  condition). See \code{\link{resp_condition_fun}} for
#'  documentation on how variable was derived.
#'
#' @param CCC_051 variable indicating if respondent has arthritis or
#'  rheumatism (1 = respondent has arthritis or rheumatism, 2 = respondent does
#'  not have arthritis or rheumatism)
#'
#' @details mood disorder (CCC_280) was not asked to respondents in the 2001
#'  CCHS survey cycle. This mean respondents in this cycle will only be able to
#'  have a maximum of 6 chronic conditions as opposed to 7 for respondents in
#'  other cycles. \code{\link{multiple_conditions_fun2}} is used for CCHS cycles
#'  from 2003 to 2014.
#'
#' @return A categorical variable indicating the number of chronic conditions
#'  a respondent has. Respondents with 5 or more conditions are grouped in the
#'  "5+" category. If any answer is missing, the number is "NA(b)" (not stated). It is
#'  "NA(a)" (not applicable) if every question was skipped.
#'
#' @examples
#' \dontrun{
#' # Using rec_with_table() to generate multiple_conditions in a CCHS
#' # cycle.
#'
#' # multiple_conditions_fun1() is specified in variable_details.csv along with
#' # the CCHS variables and cycles included.
#'
#' # To generate multiple_conditions, use rec_with_table() and specify the
#' # multiple_conditions, along with the variables that are derived from it.
#' # Since resp_condition_der is also a derived variable, you will have to
#' # specify the variables that are derived from it. In this example, data
#' # from the 2001 CCHS will be used, so DHHGAGE_cont, CCC_091, and CCC_91A,
#' # and CCC_031 will be specified along with resp_condition_der.
#'
#' library(cchsflow)
#' conditions_2001 <- suppressWarnings(rec_with_table(
#'   cchs2001_p,
#'   c(
#'     "DHHGAGE_cont", "CCC_091",
#'     "CCC_91A", "CCC_031", "CCC_121", "CCC_131", "CCC_151", "CCC_171", "CCC_280",
#'     "resp_condition_der", "CCC_051", "number_conditions"
#'   )
#' ))
#'
#' head(conditions_2001)
#'
#' # Generating multiple_conditions with user inputted values
#' # Let's say you are an individual that has heart disease, bowel disorder,
#' # and arthritis. multiple_conditions_fun1() can be used to count the number
#' # of chronic conditions you have
#'
#' library(cchsflow)
#' num_conditions <- multiple_conditions_fun1(
#'   CCC_121 = 1, CCC_131 = 2,
#'   CCC_151 = 2, CCC_171 = 1, resp_condition_der = 3, CCC_051 = 1
#' )
#'
#' print(num_conditions)
#' }
#'
#' @seealso \code{\link{multiple_conditions_fun2}}
#' @export

multiple_conditions_fun1 <-
  function(CCC_121, CCC_131, CCC_151, CCC_171, resp_condition_der, CCC_051) {
    count_conditions(
      CCC_121, CCC_131, CCC_151, CCC_171,
      resp_condition_der = resp_condition_der, CCC_051 = CCC_051
    )
  }

#' @title Number of chronic conditions (6 chronic conditions)
#'
#' @description This function generates a derived variable (number_conditions)
#'  that counts the number of chronic conditions a respondent has. This function
#'  takes 6 CCHS-defined conditions (heart disease, cancer, stroke, bowel
#'  disorder, mood disorder and arthritis), and well one derived variable
#'  (respiratory condition) to count the number of conditions a respondent has.
#'
#' @param CCC_121 variable indicating if respondent has heart disease (1 =
#'  respondent has heart disease, 2 = respondent does not have heart disease)
#'
#' @param CCC_131 variable indicating if respondent has active cancer (1 =
#'  respondent has active cancer, 2 =  respondent does not have active cancer)
#'
#' @param CCC_151 variable indicating if respondent suffers from the effects
#'  of a stroke (1 = respondent suffers from stroke effects, 2 = respondent
#'  does not suffer from stroke effects)
#'
#' @param CCC_171 variable indicating if respondent has a bowel disorder (1 =
#'  respondent has bowel disorder, 2 = respondent does not have a bowel
#'  disorder)
#'
#' @param CCC_280 variable indicating if respondent has a mood disorder (1 =
#'  respondent has a mood disorder, 2 = respondent does not have a mood
#'  disorder. Note, variable was not asked to respondents in the 2001 CCHS
#'  survey cycle.
#'
#' @param resp_condition_der derived variable indicating if respondent has a
#'  respiratory condition. (1 = respondent is over the age of 35 and has
#'  a respiratory condition, 2 = respondent is under the age of 35 and has a
#'  respiratory conditions, 3 = respondent does not have a respiratory
#'  condition). See \code{\link{resp_condition_fun}} for
#'  documentation on how variable was derived.
#'
#' @param CCC_051 variable indicating if respondent has arthritis or
#'  rheumatism (1 = respondent has arthritis or rheumatism, 2 = respondent does
#'  not have arthritis or rheumatism)
#'
#' @param age age in years (DHHGAGE_cont for _p cycles, DHH_AGE for _m cycles).
#'  Only needed for 2009 to 2014, when respondents aged 12 to 14 have
#'  no arthritis answer. Without it, their number is "NA(b)".
#'
#' @details mood disorder (CCC_280) was not asked to respondents in the 2001
#'  CCHS survey cycle. This mean respondents in this cycle will only be able to
#'  have a maximum of 6 chronic conditions as opposed to 7 for respondents in
#'  other cycles. \code{\link{multiple_conditions_fun1}} is used for the 2001
#'  CCHS cycle.
#'
#' @return A categorical variable indicating the number of chronic conditions
#'  a respondent has. Respondents with 5 or more conditions are grouped in the
#'  "5+" category. If any answer is missing, the number is "NA(b)" (not stated). It is
#'  "NA(a)" (not applicable) if every question was skipped. Ages 12 to 14 without an
#'  arthritis answer are the exception: the other conditions are counted, and
#'  \code{\link{fewer_questions_fun}} shows who they are.
#'
#' @examples
#' \dontrun{
#' # Using rec_with_table() to generate multiple_conditions in a CCHS
#' # cycle.
#'
#' # multiple_conditions_fun2() is specified in variable_details.csv along with
#' # the CCHS variables and cycles included.
#'
#' # To generate multiple_conditions, use rec_with_table() and specify the
#' # multiple_conditions, along with the variables that are derived from it.
#' # Since resp_condition_der is also a derived variable, you will have to
#' # specify the variables that are derived from it. In this example, data
#' # from the 2010 CCHS will be used, so DHHGAGE_cont, CCC_091, and CCC_031
#' # will be specified along with resp_condition_der.
#'
#' library(cchsflow)
#' conditions_2009_2010 <- suppressWarnings(rec_with_table(
#'   cchs2009_2010_p,
#'   c(
#'     "DHHGAGE_cont", "CCC_091",
#'     "CCC_031", "CCC_121", "CCC_131", "CCC_151", "CCC_171", "CCC_280",
#'     "resp_condition_der", "CCC_051", "number_conditions"
#'   )
#' ))
#'
#' head(conditions_2009_2010)
#'
#' # Generating multiple_conditions with user inputted values
#' # Let's say you are an individual that has heart disease, bowel disorder,
#' # and arthritis. multiple_conditions_fun2() can be used to count the number
#' # of chronic conditions you have
#'
#' library(cchsflow)
#' num_conditions <- multiple_conditions_fun2(
#'   CCC_121 = 1, CCC_131 = 2,
#'   CCC_151 = 2, CCC_171 = 1, CCC_280 = 2, resp_condition_der = 3, CCC_051 = 1
#' )
#'
#' print(num_conditions)
#' }
#'
#' @seealso \code{\link{multiple_conditions_fun1}}
#' @seealso \code{\link{multiple_conditions_fun3}}
#' @export

multiple_conditions_fun2 <-
  function(CCC_121, CCC_131, CCC_151, CCC_171, CCC_280, resp_condition_der,
           CCC_051, age = NULL) {
    count_conditions(
      CCC_121, CCC_131, CCC_151, CCC_171, CCC_280,
      resp_condition_der = resp_condition_der, CCC_051 = CCC_051,
      arthritis_not_asked = is_12_to_14(age)
    )
  }

#' @title Number of chronic conditions (5 chronic conditions, without bowel disorder)
#'
#' @description This function generates a derived variable (number_conditions)
#'  for CCHS 2015-2016 and 2017-2018 cycles (PUMF and master). Bowel disorder
#'  (CCC_171) is excluded because it was not collected in the PUMF for these
#'  cycles; mood disorder (CCC_280) is included. This function counts five
#'  CCHS-defined conditions (heart disease, cancer, stroke, mood disorder, and
#'  arthritis) plus the derived respiratory condition variable.
#'
#' @param CCC_121 variable indicating if respondent has heart disease (1 =
#'  respondent has heart disease, 2 = respondent does not have heart disease)
#'
#' @param CCC_131 variable indicating if respondent has active cancer (1 =
#'  respondent has active cancer, 2 = respondent does not have active cancer)
#'
#' @param CCC_151 variable indicating if respondent suffers from the effects
#'  of a stroke (1 = respondent suffers from stroke effects, 2 = respondent
#'  does not suffer from stroke effects)
#'
#' @param CCC_280 variable indicating if respondent has a mood disorder (1 =
#'  respondent has a mood disorder, 2 = respondent does not have a mood
#'  disorder)
#'
#' @param resp_condition_der derived variable indicating if respondent has a
#'  respiratory condition (1 = respondent is over the age of 35 and has
#'  a respiratory condition, 2 = respondent is under the age of 35 and has a
#'  respiratory condition, 3 = respondent does not have a respiratory
#'  condition). See \code{\link{resp_condition_fun}} for documentation on how
#'  variable was derived.
#'
#' @param CCC_051 variable indicating if respondent has arthritis or
#'  rheumatism (1 = respondent has arthritis or rheumatism, 2 = respondent
#'  does not have arthritis or rheumatism)
#'
#' @param age age in years (DHHGAGE_cont for _p cycles, DHH_AGE for _m cycles).
#'  Only needed for 2015-2016, when some respondents aged 12 to 14 have
#'  no arthritis answer. Without it, their number is "NA(b)".
#'
#' @details Bowel disorder (CCC_171) was not collected in the PUMF for
#'  cchs2015_2016_p and cchs2017_2018_p. To maintain consistency across PUMF
#'  and master for these cycles, CCC_171 is excluded from both.
#'  \code{\link{multiple_conditions_fun1}} is used for 2001 cycles;
#'  \code{\link{multiple_conditions_fun2}} is used for 2003-2014 cycles.
#'
#' @return A categorical variable indicating the number of chronic conditions
#'  a respondent has. Respondents with 5 or more conditions are grouped in the
#'  "5+" category. If any answer is missing, the number is "NA(b)" (not stated). It is
#'  "NA(a)" (not applicable) if every question was skipped. Ages 12 to 14 without an
#'  arthritis answer are the exception: the other conditions are counted, and
#'  \code{\link{fewer_questions_fun}} shows who they are.
#'
#' @examples
#' \dontrun{
#' library(cchsflow)
#' conditions_2015_2016 <- suppressWarnings(rec_with_table(
#'   cchs2015_2016_p,
#'   c(
#'     "DHHGAGE_cont", "CCC_091",
#'     "CCC_031", "CCC_121", "CCC_131", "CCC_151", "CCC_280",
#'     "resp_condition_der", "CCC_051", "number_conditions"
#'   )
#' ))
#'
#' head(conditions_2015_2016)
#' }
#'
#' @seealso \code{\link{multiple_conditions_fun1}}
#' @seealso \code{\link{multiple_conditions_fun2}}
#' @export

multiple_conditions_fun3 <-
  function(CCC_121, CCC_131, CCC_151, CCC_280, resp_condition_der, CCC_051,
           age = NULL) {
    count_conditions(
      CCC_121, CCC_131, CCC_151, CCC_280,
      resp_condition_der = resp_condition_der, CCC_051 = CCC_051,
      arthritis_not_asked = is_12_to_14(age)
    )
  }

#' @title Number of chronic conditions, 2007-2008 (6 chronic conditions)
#'
#' @description This function generates a derived variable (number_conditions)
#'  for the 2007-2008 CCHS cycle. It counts the same conditions as
#'  \code{\link{multiple_conditions_fun2}}. The difference is chronic bronchitis,
#'  one of the questions behind the respiratory condition variable: 29%
#'  of respondents in the PUMF have no answer to it.
#'
#' @inheritParams multiple_conditions_fun2
#'
#' @param CCC_91A variable indicating if respondent has chronic bronchitis (1 =
#'  yes, 2 = no)
#'
#' @param CCC_91E variable indicating if respondent has emphysema (1 = yes, 2 =
#'  no). Asked from age 30.
#'
#' @param CCC_91F variable indicating if respondent has COPD (1 = yes, 2 = no).
#'  Asked from age 30.
#'
#' @param CCC_031 variable indicating if respondent has asthma (1 = yes, 2 = no)
#'
#' @details Respondents without a bronchitis answer who have no other respiratory
#'  condition are counted as having none. "Don't know" and refusal cannot be told
#'  from "not stated" here, so the few people who gave those answers are treated
#'  the same way.
#'
#' @return A categorical variable indicating the number of chronic conditions
#'  a respondent has. Respondents with 5 or more conditions are grouped in the
#'  "5+" category. If any answer other than chronic bronchitis is missing, the
#'  number is "NA(b)" (not stated). It is "NA(a)" (not applicable) if every
#'  question was skipped. \code{\link{fewer_questions_fun}} shows whose number
#'  leaves out bronchitis.
#'
#' @examples
#' # Heart disease, and no answer about bronchitis
#' multiple_conditions_fun4(
#'   CCC_121 = 1, CCC_131 = 2, CCC_151 = 2, CCC_171 = 2, CCC_280 = 2,
#'   resp_condition_der = "NA(b)", CCC_051 = 2,
#'   CCC_91A = "NA(b)", CCC_91E = 2, CCC_91F = 2, CCC_031 = 2
#' ) # 1
#'
#' @seealso \code{\link{multiple_conditions_fun2}}
#' @export

multiple_conditions_fun4 <-
  function(CCC_121, CCC_131, CCC_151, CCC_171, CCC_280, resp_condition_der,
           CCC_051, CCC_91A, CCC_91E, CCC_91F, CCC_031) {
    # Under 30, resp_condition_der already allows for the skipped emphysema and COPD questions
    count_conditions(
      CCC_121, CCC_131, CCC_151, CCC_171, CCC_280,
      resp_condition_der = resp_condition_der, CCC_051 = CCC_051,
      bronchitis_not_asked = !(CCC_91A %in% 1:2) & CCC_91E %in% 2 & CCC_91F %in% 2 &
        CCC_031 %in% 2
    )
  }

#' @title Is the number of chronic conditions based on fewer questions?
#'
#' @description This function generates a derived variable
#'  (number_conditions_fewer) that shows whose number of conditions leaves out a
#'  question. There are two such groups: respondents aged 12 to 14 without an
#'  arthritis answer (2009 to 2016), and respondents without a chronic bronchitis
#'  answer (2007-2008). Their number can be too low.
#'
#' @param number_conditions number of chronic conditions, from
#'  \code{\link{multiple_conditions_fun1}} and the functions like it
#'
#' @param CCC_051 variable indicating if respondent has arthritis or
#'  rheumatism (1 = yes, 2 = no)
#'
#' @param resp_condition_der respiratory condition (1 or 2 = yes, 3 = no). See
#'  \code{\link{resp_condition_fun}}.
#'
#' @param CCC_91A variable indicating if respondent has chronic bronchitis (1 =
#'  yes, 2 = no). Only for the 2007-2008 cycle.
#'
#' @details The comparison is with the other respondents in the same cycle.
#'  Differences between cycles are not shown. For example, mood disorder was not
#'  asked in 2001. COPD is asked only from age 30 or 35, and that is not shown either.
#'
#' @return 1 = yes, a question is left out; 2 = no. If the number of conditions
#'  is missing, so is this variable, for the same reason: "NA(a)" (not
#'  applicable) or "NA(b)" (not stated).
#'
#' @examples
#' fewer_questions_fun("1", CCC_051 = 2, resp_condition_der = 3)       # 2
#' fewer_questions_fun("1", CCC_051 = "NA(a)", resp_condition_der = 3) # 1
#'
#' @export

fewer_questions_fun <-
  function(number_conditions, CCC_051, resp_condition_der, CCC_91A = NULL) {
    # These people have a number, so a missing answer was left out of it
    fewer <- !(CCC_051 %in% 1:2)
    if (!is.null(CCC_91A)) {
      fewer <- fewer | (!(CCC_91A %in% 1:2) & !(resp_condition_der %in% 1:2))
    }
    counted <- as.character(number_conditions) %in% c(0:5, "5+")
    result <- if_else2(fewer, 1, 2)
    if (all(counted)) return(result)
    result[!counted] <- "NA(b)"
    # "6" is not a skip here: a number of conditions has no such code
    result[haven::is_tagged_na(number_conditions, "a") |
      as.character(number_conditions) %in% "NA(a)"] <- "NA(a)"
    result
  }
