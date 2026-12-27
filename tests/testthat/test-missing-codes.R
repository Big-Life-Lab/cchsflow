# Statistics Canada gives a missing answer one of four codes, which are always the four highest values
# of the field. The last digit is the reason: 6 valid skip, 7 don't know, 8 refusal, 9 not stated.
# Users can ask for tagged NAs (the default) or for those codes (output_format = "original").

tags <- function(x) haven::na_tag(as.double(x))
na_a <- haven::tagged_na("a")
na_b <- haven::tagged_na("b")

# Statistics Canada asks people aged 12 to 17 the PAY questions, and adults the PAA questions
energy_adult <- function(vigorous, hours = 1, minutes = 0, format = "tagged_na", age = 25) {
  calculate_energy_exp(
    age = age, PAA_045 = hours, PAA_050 = minutes, PAA_075 = 0, PAA_080 = 0, PAADVDYS = 3, PAADVVIG = vigorous,
    PAYDVTOA = na_a, PAYDVADL = na_a, PAYDVVIG = na_a, PAYDVDYS = na_a, output_format = format
  )
}
energy_youth <- function(vigorous, format = "tagged_na") {
  calculate_energy_exp(
    age = 15, PAA_045 = na_a, PAA_050 = na_a, PAA_075 = na_a, PAA_080 = na_a, PAADVDYS = na_a, PAADVVIG = na_a,
    PAYDVTOA = 0, PAYDVADL = 60, PAYDVVIG = vigorous, PAYDVDYS = 3, output_format = format
  )
}

# ---- Reading and returning the codes ----

test_that("the original form returns the survey's own codes", {
  cigarettes <- c(10, 996, 997, 998, 999)
  height <- c(1.75, 9.996, 9.997, 9.998, 9.999)
  smoker <- c(1, 6, 7, 8, 9)

  expect_equal(clean_variables(list(SMK_204 = cigarettes), "original")$SMK_204, cigarettes)
  expect_equal(clean_variables(list(HWTGHTM = height), "original")$HWTGHTM, height)
  expect_equal(clean_variables(list(SMK_005 = smoker), "original")$SMK_005, smoker)
})

test_that("the tagged form keeps two reasons, whatever the width of the code", {
  two_reasons <- c(NA, "a", "b", "b", "b")

  expect_equal(tags(clean_variables(list(SMK_204 = c(10, 996:999)))$SMK_204), two_reasons)
  expect_equal(tags(clean_variables(list(HWTGHTM = c(1.75, 9.996, 9.997, 9.998, 9.999)))$HWTGHTM), two_reasons)
  expect_equal(tags(clean_variables(list(PAADVVIG = c(300, 99996:99999)))$PAADVVIG), two_reasons)
})

test_that("codes are read for every survey, and not only for the last one", {
  # Height has the codes 96 and 99 in two surveys, and 9.996 to 9.999 in the others
  expect_equal(tags(clean_variables(list(HWTGHTM = c(1.75, 96, 99)))$HWTGHTM), c(NA, "a", "b"))
})

test_that("a missing answer without a code of its own becomes not stated, never don't know", {
  # 500 cigarettes a day is outside the range in the worksheet
  no_code <- c(na_a, na_b, 500)

  expect_equal(clean_variables(list(SMK_204 = no_code), "original")$SMK_204, c(996, 999, 999))
  expect_equal(clean_variables(list(SMK_005 = no_code), "original")$SMK_005, c(6, 9, 9))
})

test_that("assign_missing() gives the code for not applicable or not stated, undamaged", {
  expect_equal(assign_missing("not_applicable", "DHHGAGE_cont", "original"), 96)
  expect_equal(assign_missing("not_stated", "DHHGAGE_cont", "original"), 99)
  expect_equal(assign_missing("not_applicable", "energy_exp", "original"), 99.6)
  expect_equal(assign_missing("not_stated", "energy_exp", "original"), 99.9)
})

test_that("a code is written only if it cannot be a real value", {
  written <- function(name) clean_variables(stats::setNames(list(c(na_a, na_b)), name), "original")[[1]]

  # Most surveys use 6 and 9 for LBFA_31A_b, but group 6 is "Other" in 2001. The rest use 96 and 99
  expect_equal(written("LBFA_31A_b"), c(96, 99))
  # Two surveys use 96 and 99 for height, and the others 9.996 to 9.999
  expect_equal(written("HWTGHTM"), c(9.996, 9.999))
  # RAC_2B has 4 for "not applicable"
  expect_equal(written("RAC_2B"), c(4, 9))
  # Some variables have no codes of their own
  expect_equal(written("diet_score_cat3"), c(996, 999))
  expect_equal(written("HWTGBMI_der"), c(996, 999))

  # A survey weight can be 996, and the worksheet has no codes for weights. The answer stays NA
  expect_equal(tags(written("WTS_M")), c("a", "b"))
  expect_equal(clean_variables(list(WTS_M = c(996, 997.5, 999)))$WTS_M, c(996, 997.5, 999))
})

test_that("get_priority_missing() puts not stated before not applicable, in any order of the variables", {
  first <- c(na_b, na_b, na_a, na_a, 5)
  second <- c(na_a, na_b, na_b, na_a, 5)

  expect_equal(tags(get_priority_missing(first, second)), c("b", "b", "b", "a", NA))
  expect_equal(tags(get_priority_missing(second, first)), c("b", "b", "b", "a", NA))
  expect_equal(get_priority_missing(first, second, output_format = "original"), c(999, 999, 999, 996, NA))
})

test_that("get_priority_missing() uses a reason before a blank", {
  # A blank has no reason. The survey may not have the variable
  expect_equal(tags(get_priority_missing(c(NA, NA), c(na_a, na_b))), c("a", "b"))
  expect_equal(tags(get_priority_missing(c(na_a, na_b), c(NA, NA))), c("a", "b"))
})

test_that("auto_detect = FALSE counts only NA values, for data that is already cleaned", {
  minutes <- c(300, 996, na_b)

  expect_equal(any_missing(minutes), c(FALSE, TRUE, TRUE))
  expect_equal(any_missing(minutes, auto_detect = FALSE), c(FALSE, FALSE, TRUE))
  expect_equal(tags(get_priority_missing(minutes, c(1, na_b, 1), auto_detect = FALSE)), c(NA, "b", "b"))
})

test_that("labelled columns give the same results as plain numbers", {
  cigarettes <- c(10, 996:999)
  labels <- c("Not stated" = 999)
  whole <- as.integer(cigarettes)
  whole_labels <- c("Not stated" = 999L)

  # haven::read_sav(user_na = TRUE) returns labelled_spss columns, which keep Statistics Canada's codes
  columns <- list(
    haven::labelled(cigarettes, labels),
    haven::labelled(whole, whole_labels),
    haven::labelled_spss(cigarettes, labels, na_range = c(996, 999)),
    haven::labelled_spss(whole, whole_labels, na_range = c(996L, 999L))
  )
  for (x in columns) {
    expect_equal(tags(clean_variables(list(SMK_204 = x))$SMK_204), c(NA, "a", "b", "b", "b"))
    expect_equal(clean_variables(list(SMK_204 = x), "original")$SMK_204, cigarettes)
    expect_equal(any_missing(x), c(FALSE, TRUE, TRUE, TRUE, TRUE))
    expect_equal(tags(get_priority_missing(x)), c(NA, "a", "b", "b", "b"))
  }

  # Nothing is missing in this one
  answers <- haven::labelled(1:2, c(Yes = 1L, No = 2L))
  expect_equal(any_missing(answers), c(FALSE, FALSE))
  expect_equal(as.double(clean_variables(list(CCC_091 = answers))$CCC_091), c(1, 2))

  height <- haven::labelled_spss(c(1.75, 9.996, 9.999), c("Not stated" = 9.999), na_range = c(9.996, 9.999))
  expect_equal(tags(calculate_bmi(height, c(70, 70, 70))), c(NA, "a", "b"))
})

# ---- One number, two meanings ----

# Rules of one made-up variable, from a worksheet with these rows
made_up <- function(recStart, recEnd, surveys) {
  read_missing_rules("x", data.frame(
    variable = "x", typeEnd = "cont", databaseStart = surveys, variableStart = "[X]",
    recStart = recStart, recEnd = recEnd
  ))
}

test_that("6 to 9 are answers if any survey copies them, however many use them as codes", {
  years <- made_up(c("6", "[7,9]", "[0,82]"), c("NA::a", "NA::b", "copy"), c("s1, s2", "s1, s2", "s3"))
  expect_false(any(6:9 %in% years$codes))
})

test_that("from 96 up, most surveys decide, and a tie counts as a code", {
  is_code <- function(copying) 96 %in% made_up(c("96", "[0,168]"), c("NA::a", "copy"), c("s1, s2", copying))$codes
  expect_true(is_code("s3"))
  expect_true(is_code("s3, s4"))
  expect_false(is_code("s3, s4, s5"))
})

test_that("a number that is a code in some surveys and an answer in others has one reading", {
  # 6 to 9 are codes in 2001, and years since quitting in later surveys
  expect_equal(clean_variables(list(SMK_09C = 6:9))$SMK_09C, 6:9)
  # Public files use 96 to 99 as codes for hours at a computer. Master files copy 0 to
  # 168, with 99.6 to 99.9 as codes
  expect_equal(tags(clean_variables(list(SAC_1 = c(95, 96, 99, 99.6, 99.9)))$SAC_1), c(NA, "a", "b", "a", "b"))
})

test_that("a public column that still has its codes is cleaned under its own name", {
  # 9 is "not stated" in public files, and 9 years in Canada in Master files
  years <- clean_variables(list(SDCGRES_cont = c(4.5, 9)))$SDCGRES_cont
  expect_equal(tags(calculate_pct_time(c(45, 45), c(2, 2), years)), c(NA, "b"))
  expect_equal(calculate_pct_time(45, 2, 9), 20)

  age <- clean_variables(list(DHHGAGE_cont = c(47, 99)))$DHHGAGE_cont
  expect_equal(tags(calculate_pack_years(c(1, 1), age, c(20, 20), c(20, 20), c(NA, NA))), c(NA, "b"))
})

test_that("a survey's own code comes before the range that it copies", {
  # The worksheet copies SMK_203 from 8 to 99, and lists 96 to 99 as codes
  expect_equal(tags(clean_variables(list(SMK_203 = c(20, 96, 99)))$SMK_203), c(NA, "a", "b"))
  expect_true(9 %in% made_up(c("9", "[0,9]"), c("NA::b", "copy"), c("s1", "s1"))$codes)
})

test_that("996 to 999 are missing answers, unless the variable has real values that high", {
  # Master files store this age in three digits, but the worksheet lists only 96 to 99
  expect_equal(tags(clean_variables(list(SMK_203 = c(20, 996:999)))$SMK_203), c(NA, "a", "b", "b", "b"))
  # Minutes in a week, and dollars
  expect_equal(clean_variables(list(PAA_050 = c(996, 999)))$PAA_050, c(996, 999))
  expect_equal(clean_variables(list(INCGHH_cont = c(996, 999)))$INCGHH_cont, c(996, 999))
})

test_that("a worksheet can use other tags than a and b", {
  rules <- made_up(c("[0,10]", "96"), c("copy", "NA::c"), "s1")
  expect_equal(tags(set_tags(c(5, 96), rules$tags[match(c(5, 96), rules$codes)])), c(NA, "c"))
})

test_that("rules can copy one number, or every number that has no other rule", {
  every <- made_up(c("else", "996"), c("copy", "NA::a"), "s1")
  one <- made_up(c("7", "9"), c("copy", "NA::b"), "s1")

  expect_equal(every$tags[every$codes == 996], "a")
  expect_true(in_range(5000, every$ranges[[1]]))
  expect_equal(in_range(6:8, one$ranges[[1]]), c(FALSE, TRUE, FALSE))
})

# ---- Real values are kept ----

test_that("no real value is read as a missing code, for any variable or survey", {
  rules <- load_worksheet_metadata("variable_details", use_rdata = FALSE)
  rules <- rules[!grepl("Func::", rules$recEnd) & !rules$recStart %in% c("N/A", "NA::a", "NA::b", "else"), ]
  numbers <- function(cells) as.numeric(unlist(strsplit(gsub("[][()]", "", cells), ",")))

  lost <- character(0)
  for (rows in split(rules, paste(rules$variable, rules$databaseStart))) {
    # Codes are the highest values of the field, so real values are always lower
    lowest_code <- min(numbers(rows$recStart[grepl("^NA::", rows$recEnd)]), Inf)
    copied <- numbers(rows$recStart[rows$recEnd == "copy"])
    grouped <- suppressWarnings(as.numeric(rows$recEnd))
    real <- unique(c(copied[copied < lowest_code], grouped[!is.na(grouped)]))
    if (!length(real)) next

    name <- rows$variable[1]
    cleaned <- suppressWarnings(clean_variables(stats::setNames(list(real), name)))[[1]]
    if (anyNA(cleaned)) lost <- c(lost, paste(name, paste(real[is.na(cleaned)], collapse = " ")))
  }

  expect_equal(unique(lost), character(0))
})

test_that("pack-years counts occasional smokers who report 6 to 9 cigarettes or days", {
  occasional <- function(cigarettes, days) {
    calculate_pack_years(
      smoking_status = 3, age = 50, age_start_smoking = NA, cigs_per_day = NA, time_quit_smoking = NA,
      cigs_occasional = cigarettes, days_per_month = days, age_first_cigarette = 20
    )
  }

  for (n in 6:9) {
    expect_equal(occasional(n, 30), n / 20 * 30)
    expect_equal(occasional(10, n), 10 * n / 30 / 20 * 30)
  }
})

test_that("ages of 96 and over are kept, because Master files hold the exact age", {
  # 1 is aged 35 and over, with the condition
  expect_equal(categorize_CCC_091(age = 97, CCC_091 = 1), 1)
  expect_equal(calculate_pct_time(age = 98, born_in_canada = 2, years_in_canada = 49), 50)
  # A daily smoker since age 20, with one pack a day
  expect_equal(calculate_pack_years(1, age = 97, age_start_smoking = 20, cigs_per_day = 20, time_quit_smoking = NA), 77)
  expect_equal(energy_adult(0, age = 97), 60 * 3 / 7 / 60)
})

test_that("6 to 9 years in Canada are kept", {
  expect_equal(
    calculate_pct_time(age = rep(20, 4), born_in_canada = rep(2, 4), years_in_canada = 6:9),
    6:9 / 20 * 100
  )
})

test_that("energy expenditure counts totals of 996 to 999 minutes", {
  # 16 hours and 36 minutes is 996 minutes
  expect_equal(energy_adult(0, hours = 16, minutes = 36), 996 * 3 / 7 / 60)
  expect_equal(energy_adult(0, hours = 16, minutes = 39), 999 * 3 / 7 / 60)
  # 996 minutes of vigorous activity, in 20 hours of activity
  expect_equal(energy_adult(996, hours = 20), ((20 * 60 - 996) * 3 + 996 * 6) / 7 / 60)
})

test_that("a value outside the worksheet's range becomes not stated", {
  expect_equal(tags(clean_variables(list(HWTGHTM = c(0.2, 1.75, 5)))$HWTGHTM), c("b", NA, "b"))
  # These ages are copied in some surveys. In others, a function passes them on
  for (name in c("SMK_040", "SMK_203", "SMK_207", "SMKG040_cont", "SMKG203_cont", "SMKG207_cont")) {
    expect_equal(tags(clean_variables(stats::setNames(list(c(5, 20, 500)), name))[[1]]), c("b", NA, "b"))
  }
})

test_that("a calculated result is not checked against the range of other surveys", {
  # The worksheet copies energy_exp from 0 to 43.5 up to 2014, and calculates it from
  # 2015. The highest result in the public files is 90
  expect_equal(clean_variables(list(energy_exp = 90))$energy_exp, 90)
  # Categories are the same in every survey, so they can be checked
  expect_equal(tags(clean_variables(list(CCC_091 = c(1, 2, 3)))$CCC_091), c(NA, NA, "b"))
})

# ---- Derived variables ----

test_that("energy expenditure takes the reason from the questions for the person's age", {
  # The person was asked, and did not answer
  expect_equal(tags(energy_adult(na_b)), "b")
  expect_equal(tags(energy_youth(na_b)), "b")
  # A real total of 996 minutes is not a reason
  expect_equal(tags(energy_adult(996, minutes = na_b)), "b")

  # Without an age, nobody knows which questions the person had
  expect_equal(tags(energy_adult(0, age = na_b)), "b")

  # The person was not asked: the province did not choose the module
  expect_equal(tags(energy_adult(na_a)), "a")
  expect_equal(tags(energy_youth(na_a)), "a")
})

test_that("energy expenditure never turns a missing answer into a number", {
  expect_equal(energy_adult(na_b, format = "original"), 99.9)
  expect_equal(energy_youth(na_a, format = "original"), 99.6)
})

test_that("asking for the codes does not change later results", {
  energy_adult(0, hours = 140, format = "original")
  expect_equal(energy_adult(0, hours = 140), 140 * 60 * 3 / 7 / 60)
})

test_that("derived variables use not stated for a missing answer, as Statistics Canada does", {
  expect_equal(calculate_bmi(1.75, na_b, output_format = "original"), 999)
  expect_equal(derive_EDUDR04_2015plus(na_b, na_b, na_b, na_b, output_format = "original"), 9)
})

# Statistics Canada first excludes the people the question is not about (not applicable). Then a required
# question without an answer gives not stated, even if another one was skipped.

test_that("body mass index is not stated if one measure was skipped and the other was not answered", {
  expect_equal(tags(calculate_bmi(c(na_a, na_b, na_a), c(na_b, na_a, na_a))), c("b", "b", "a"))
  expect_equal(tags(adjust_bmi(c(1, 1, 1), c(na_a, na_b, na_a), c(na_b, na_a, na_a))), c("b", "b", "a"))
})

test_that("people who did not drink are excluded before the other answers are checked", {
  drinks <- function(fun, ...) {
    answers <- list(DHH_SEX = 1, ALWDWKY = 0, ALC_1 = 1, ALW_1 = 1, ALW_2A1 = 0, ALW_2A2 = 0, ALW_2A3 = 0,
                    ALW_2A4 = 0, ALW_2A5 = 0, ALW_2A6 = 0, ALW_2A7 = 0)
    answers <- utils::modifyList(answers, list(...))
    do.call(fun, answers[intersect(names(formals(fun)), names(answers))])
  }

  for (fun in list(calculate_binge_drinking, calculate_drinking_risk_short, calculate_drinking_risk_long)) {
    # No drinks in the past week
    expect_equal(drinks(fun, ALW_1 = 2, ALW_2A1 = na_b), "NA(a)")
    # A drinker who left out one day, and skipped another
    expect_equal(drinks(fun, ALW_2A1 = na_b, ALW_2A2 = na_a), "NA(b)")
    expect_equal(drinks(fun, ALW_2A1 = na_a, ALW_2A2 = na_b), "NA(b)")
  }
  for (fun in list(calculate_drinking_risk_short, calculate_drinking_risk_long)) {
    # No drinks in the past year, so the questions on the past week were skipped
    expect_equal(drinks(fun, ALC_1 = 2, ALW_1 = na_a, ALWDWKY = na_b), "NA(a)")
  }
})

test_that("pack-years takes the reason from the questions for the person's smoking status", {
  reason <- function(status, ...) {
    answers <- list(smoking_status = status, age = 50, age_start_smoking = 20, cigs_per_day = 20, time_quit_smoking = 5,
                    cigs_occasional = 5, days_per_month = 10, age_first_cigarette = 18, smoked_100_lifetime = 1)
    answers <- utils::modifyList(answers, list(...))
    tags(do.call(calculate_pack_years, answers))
  }

  needed <- list(
    c("age_start_smoking", "cigs_per_day"),
    c("age_start_smoking", "cigs_per_day", "time_quit_smoking", "cigs_occasional", "days_per_month"),
    c("cigs_occasional", "days_per_month", "age_first_cigarette"),
    c("age_start_smoking", "cigs_per_day", "time_quit_smoking")
  )
  for (status in 1:4) {
    # One skipped and one not answered, in both orders
    for (skipped in needed[[status]]) for (unanswered in setdiff(needed[[status]], skipped)) {
      one <- do.call(reason, c(status, stats::setNames(list(na_a, na_b), c(skipped, unanswered))))
      expect_equal(one, "b", info = paste(status, skipped, unanswered))
    }
    # All skipped
    all_skipped <- stats::setNames(rep(list(na_a), length(needed[[status]])), needed[[status]])
    expect_equal(do.call(reason, c(status, all_skipped)), "a")
  }

  # A question for other smokers is not a reason
  expect_equal(reason(1, time_quit_smoking = na_b), NA_character_)
  expect_equal(reason(1, cigs_per_day = na_a, time_quit_smoking = na_b), "a")
})

test_that("immigration is not stated if one question was skipped and another was not answered", {
  expect_equal(categorize_immigration(na_b, 1, 1, na_a), "NA(b)")
  expect_equal(categorize_immigration(2, 1, na_b, na_a), "NA(b)")
  expect_equal(categorize_immigration(na_a, na_a, na_a, na_a), "NA(a)")
})

test_that("the age that people started smoking is not stated if a daily smoker did not say", {
  # Daily smokers skip the question for former daily smokers
  expect_equal(tags(calculate_SMKG040_cont(c(na_b, na_a, na_a), c(na_a, na_b, na_a))), c("b", "b", "a"))
})

# For every derived variable: values that its inputs can take, in one survey
derived_cases <- function() {
  rules <- load_worksheet_metadata("variable_details", use_rdata = FALSE)
  surveys <- strsplit(rules$databaseStart, " *, *")
  calls <- which(grepl("^Func::", rules$recEnd) & grepl("DerivedVar::", rules$variableStart))

  inputs <- function(name, survey) {
    rows <- rules[rules$variable == name & vapply(surveys, function(s) survey %in% s, TRUE), ]
    grouped <- suppressWarnings(as.numeric(rows$recEnd))
    ranges <- strsplit(gsub("[][()]", "", rows$recStart[rows$recEnd == "copy"]), ",")
    copied <- unlist(lapply(ranges, function(r) {
      r <- pmin(as.numeric(r), 3000)
      c(r, r[1] + diff(range(r)) * c(0.1, 0.35, 0.6))
    }))
    real <- unique(c(grouped[!is.na(grouped)], copied))
    if (!length(real)) real <- c(1, 2, 20)
    c(real, na_a, na_b)
  }

  lapply(calls, function(i) {
    survey <- surveys[[i]][length(surveys[[i]])]
    feeders <- strsplit(gsub("^.*DerivedVar::\\[|\\].*$", "", rules$variableStart[i]), " *, *")[[1]]
    arguments <- lapply(seq_along(feeders), function(k) {
      values <- inputs(feeders[k], survey)
      values[(seq_len(120) * (2 * k + 1) + k) %% length(values) + 1]
    })
    list(variable = rules$variable[i], fun = sub("^Func::", "", rules$recEnd[i]), arguments = arguments)
  })
}

test_that("the original form is the tagged form with the codes written out", {
  different <- character(0)
  for (case in derived_cases()) {
    derive <- get(case$fun, asNamespace("cchsflow"))
    if (!"output_format" %in% names(formals(derive))) next

    tagged <- suppressWarnings(do.call(derive, case$arguments))
    codes <- suppressWarnings(do.call(derive, c(case$arguments, output_format = "original")))
    if (is.character(tagged)) tagged <- coerce_cchs_label_strings(tagged)

    # The last digit of a code is the reason: 6 not applicable, 9 not stated
    reason <- tags(tagged)
    same <- isTRUE(all.equal(as.numeric(codes)[is.na(reason)], as.numeric(tagged)[is.na(reason)])) &&
      all(grepl("6$", codes[reason %in% "a"])) && all(grepl("9$", codes[reason %in% "b"]))
    if (!same) different <- c(different, paste(case$variable, case$fun))
  }

  expect_equal(different, character(0))
})

test_that("derived functions look up only names that the worksheet has", {
  # Each name is reported once a session, so forget the names that earlier tests used
  rm(list = ls(.missing_rules), envir = .missing_rules)

  warned <- character(0)
  for (case in derived_cases()) {
    derive <- get(case$fun, asNamespace("cchsflow"))
    if (!"output_format" %in% names(formals(derive))) next
    withCallingHandlers(do.call(derive, case$arguments), warning = function(w) {
      warned <<- c(warned, paste0(case$fun, ": ", conditionMessage(w)))
      invokeRestart("muffleWarning")
    })
  }

  expect_equal(unique(warned), character(0))
})
