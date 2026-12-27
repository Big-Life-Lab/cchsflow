# multiple_conditions_fun1
test_that("multiple_conditions_fun1 has expected output when one or more values
           is out of range", {
  expect_equal(multiple_conditions_fun1(-1, 2, 2, 2, 1, 2), "NA(b)")
})

test_that("multiple_conditions_fun1 has expected output when all values
           are out of range", {
  expect_equal(
    multiple_conditions_fun1(-1, -2, -2, -2, -1, -2),
    "NA(b)"
  )
})

test_that("multiple_conditions_fun1 has expected output when all values
           are in range", {
  expect_equal(multiple_conditions_fun1(1, 2, 2, 2, 1, 2), 2)
})

test_that("multiple_conditions_fun1 returns '5+' when 5 or more conditions
           are present", {
  expect_equal(multiple_conditions_fun1(1, 1, 1, 1, 1, 1), "5+")
})

test_that("multiple_conditions_fun1 does not count resp_condition_der = 3
           (no respiratory condition)", {
  expect_equal(multiple_conditions_fun1(1, 2, 2, 2, 3, 2), 1)
})

test_that("multiple_conditions_fun1 counts resp_condition_der = 2
           (under 35 with respiratory condition)", {
  expect_equal(multiple_conditions_fun1(2, 2, 2, 2, 2, 2), 1)
})

test_that("multiple_conditions_fun1 is not stated when one answer is missing", {
  expect_equal(multiple_conditions_fun1(NA, 2, 2, 2, 3, 2), "NA(b)")
})

# multiple_conditions_fun2
test_that("multiple_conditions_fun2 has expected output when one or more values
          is out of range", {
  expect_equal(multiple_conditions_fun2(-1, 2, 2, 2, 2, 1, 2), "NA(b)")
})

test_that("multiple_conditions_fun2 has expected output when all values
          are out of range", {
  expect_equal(
    multiple_conditions_fun2(-1, -2, -2, -2, -2, -1, -2),
    "NA(b)"
  )
})

test_that("multiple_conditions_fun2 has expected output when all values
          are in range", {
  expect_equal(multiple_conditions_fun2(1, 2, 2, 2, 2, 1, 2), 2)
})

test_that("multiple_conditions_fun2 returns '5+' when 5 or more conditions
          are present", {
  expect_equal(multiple_conditions_fun2(1, 1, 1, 1, 1, 1, 1), "5+")
})

test_that("multiple_conditions_fun2 does not count resp_condition_der = 3
          (no respiratory condition)", {
  expect_equal(multiple_conditions_fun2(1, 2, 2, 2, 2, 3, 2), 1)
})

test_that("multiple_conditions_fun2 counts resp_condition_der = 2
          (under 35 with respiratory condition)", {
  expect_equal(multiple_conditions_fun2(2, 2, 2, 2, 2, 2, 2), 1)
})

test_that("multiple_conditions_fun2 is not stated when one answer is missing", {
  expect_equal(multiple_conditions_fun2(NA, 2, 2, 2, 2, 3, 2), "NA(b)")
})

# multiple_conditions_fun3
test_that("multiple_conditions_fun3 has expected output when one or more values
          is out of range", {
  expect_equal(multiple_conditions_fun3(-1, 2, 2, 2, 1, 2), "NA(b)")
})

test_that("multiple_conditions_fun3 has expected output when all values
          are out of range", {
  expect_equal(
    multiple_conditions_fun3(-1, -2, -2, -2, -1, -2),
    "NA(b)"
  )
})

test_that("multiple_conditions_fun3 has expected output when all values
          are in range", {
  expect_equal(multiple_conditions_fun3(1, 2, 2, 2, 1, 2), 2)
})

test_that("multiple_conditions_fun3 returns '5+' when 5 or more conditions
          are present", {
  expect_equal(multiple_conditions_fun3(1, 1, 1, 1, 1, 1), "5+")
})

test_that("multiple_conditions_fun3 does not count resp_condition_der = 3
          (no respiratory condition)", {
  expect_equal(multiple_conditions_fun3(1, 2, 2, 2, 3, 2), 1)
})

test_that("multiple_conditions_fun3 counts resp_condition_der = 2
          (under 35 with respiratory condition)", {
  expect_equal(multiple_conditions_fun3(2, 2, 2, 2, 2, 2), 1)
})

test_that("multiple_conditions_fun3 is not stated when one answer is missing", {
  expect_equal(multiple_conditions_fun3(NA, 2, 2, 2, 3, 2), "NA(b)")
})

# People with no usable answer to any of the questions
count_functions <- list(
  multiple_conditions_fun1 = multiple_conditions_fun1,
  multiple_conditions_fun2 = multiple_conditions_fun2,
  multiple_conditions_fun3 = multiple_conditions_fun3
)
# The questions, without the optional age
required <- function(fun) setdiff(names(formals(fun)), "age")
# The same answer to every question
same_answer <- function(fun, answer) do.call(fun, rep(list(answer), length(required(fun))))

for (name in names(count_functions)) {
  fun <- count_functions[[name]]

  test_that(paste(name, "is not stated when no question was answered"), {
    expect_equal(same_answer(fun, haven::tagged_na("b")), "NA(b)")
    expect_equal(same_answer(fun, "NA(b)"), "NA(b)")
    expect_equal(same_answer(fun, 9), "NA(b)")
    expect_equal(same_answer(fun, NA), "NA(b)")
  })

  test_that(paste(name, "is not applicable when every question was skipped"), {
    expect_equal(same_answer(fun, haven::tagged_na("a")), "NA(a)")
    expect_equal(same_answer(fun, "NA(a)"), "NA(a)")
    expect_equal(same_answer(fun, 6), "NA(a)")
  })

  test_that(paste(name, "is not stated when some questions were skipped and the others not answered"), {
    answers <- rep(list(haven::tagged_na("a")), length(required(fun)))
    answers[[2]] <- haven::tagged_na("b")
    expect_equal(do.call(fun, answers), "NA(b)")
  })

  test_that(paste(name, "is not stated when only one question was answered"), {
    answers <- rep(list(haven::tagged_na("b")), length(required(fun)))
    expect_equal(do.call(fun, replace(answers, 1, 2)), "NA(b)")
    expect_equal(do.call(fun, replace(answers, 1, 1)), "NA(b)")
  })

  test_that(paste(name, "reads the label of a factor, not its position"), {
    # Nobody in these data has the condition, so "2" is the first level
    no <- factor("2", levels = c("2", "NA(b)"))
    answers <- rep(list(no), length(required(fun)))
    names(answers) <- required(fun)
    answers$resp_condition_der <- factor("3", levels = c("2", "3"))
    expect_equal(do.call(fun, answers), 0)
  })

  test_that(paste(name, "works on vectors"), {
    answers <- rep(list(c(1, 2, 9, 6)), length(required(fun)))
    names(answers) <- required(fun)
    answers$resp_condition_der <- c("1", "3", "NA(b)", "NA(a)")
    expect_equal(do.call(fun, answers), c("5+", "0", "NA(b)", "NA(a)"))
  })
}

for (name in names(count_functions)) {
  fun <- count_functions[[name]]
  inputs <- required(fun)
  # Answers to every question: yes to those named, no to the others
  answers <- function(yes) {
    no <- ifelse(inputs == "resp_condition_der", 3, 2)
    stats::setNames(as.list(ifelse(inputs %in% yes, 1, no)), inputs)
  }

  test_that(paste(name, "counts each condition"), {
    for (one in inputs) expect_equal(do.call(fun, answers(one)), 1)
  })

  test_that(paste(name, "groups from exactly five conditions"), {
    expect_equal(do.call(fun, answers(inputs[1:4])), 4)
    expect_equal(do.call(fun, answers(inputs[1:5])), "5+")
  })

  test_that(paste(name, "is not stated when any one answer is missing"), {
    for (one in inputs) for (gap in list(NA, 9, "NA(b)", haven::tagged_na("b"), 6, "NA(a)")) {
      gave <- answers(setdiff(inputs, one))
      gave[[one]] <- gap
      expect_equal(do.call(fun, gave), "NA(b)", info = paste(one, gap))
    }
  })

  test_that(paste(name, "decides person by person in a vector"), {
    several <- lapply(answers(inputs[1]), function(x) c(x, x))
    several[[2]][2] <- NA
    expect_equal(do.call(fun, several), c("1", "NA(b)"))
  })
}

# Ages 12 to 14 were not asked about arthritis in 2009 to 2014, and some of them in 2015-2016
for (name in c("multiple_conditions_fun2", "multiple_conditions_fun3")) {
  fun <- count_functions[[name]]
  inputs <- required(fun)
  person <- function(age, arthritis, heart = 1) {
    answers <- stats::setNames(as.list(ifelse(inputs == "resp_condition_der", 3, 2)), inputs)
    answers$CCC_121 <- heart
    answers$CCC_051 <- arthritis
    do.call(fun, c(answers, list(age = age)))
  }

  test_that(paste(name, "counts the other conditions at ages 12 to 14 without an arthritis answer"), {
    for (gap in list(6, 9, "NA(a)", "NA(b)", haven::tagged_na("a"), haven::tagged_na("b"))) {
      expect_equal(person(13, gap), 1)
      expect_equal(person("13", gap), 1)
      expect_equal(person(factor("13", levels = c("13", "16")), gap), 1)
      expect_equal(person(12, gap), 1)
      expect_equal(person(14, gap), 1)
    }
    expect_equal(person(13, 1), 2)
  })

  test_that(paste(name, "is not stated without an arthritis answer at other or unknown ages"), {
    for (age in list(15, 16, 70, "16", 11, NA, "NA(b)", haven::tagged_na("b"))) {
      expect_equal(person(age, "NA(b)"), "NA(b)")
    }
  })

  test_that(paste(name, "is not stated at ages 12 to 14 when another answer is missing"), {
    expect_equal(person(13, "NA(a)", heart = "NA(b)"), "NA(b)")
    expect_equal(person(13, 2, heart = "NA(b)"), "NA(b)")
  })

  test_that(paste(name, "uses each person's own age in a vector"), {
    expect_equal(person(c(13, 16), c("NA(b)", "NA(b)"), heart = c(1, 1)), c("1", "NA(b)"))
  })
}

# In 2007-2008, 29% of people have no answer about chronic bronchitis
person_2007 <- function(...) {
  answers <- list(
    CCC_121 = 1, CCC_131 = 2, CCC_151 = 2, CCC_171 = 2, CCC_280 = 2,
    resp_condition_der = "NA(b)", CCC_051 = 2,
    CCC_91A = "NA(b)", CCC_91E = 2, CCC_91F = 2, CCC_031 = 2
  )
  do.call(multiple_conditions_fun4, utils::modifyList(answers, list(...)))
}

test_that("multiple_conditions_fun4 counts the other conditions when only bronchitis is missing", {
  expect_equal(person_2007(), 1)
  expect_equal(person_2007(CCC_121 = 2), 0)
  expect_equal(person_2007(CCC_91A = 9), 1)
  expect_equal(person_2007(CCC_91A = haven::tagged_na("b")), 1)
  # Emphysema and COPD were asked from age 30
  expect_equal(person_2007(CCC_91E = "NA(a)", CCC_91F = "NA(a)", resp_condition_der = 3), 1)
  expect_equal(person_2007(resp_condition_der = factor("NA(b)", levels = c("1", "NA(b)"))), 1)
})

test_that("multiple_conditions_fun4 counts a respiratory condition that is known without bronchitis", {
  expect_equal(person_2007(resp_condition_der = 1, CCC_91F = 1), 2)
  expect_equal(person_2007(resp_condition_der = 2, CCC_031 = 1), 2)
})

test_that("multiple_conditions_fun4 is not stated when any other answer is missing", {
  for (one in c("CCC_121", "CCC_131", "CCC_151", "CCC_171", "CCC_280", "CCC_051", "CCC_91E", "CCC_91F", "CCC_031")) {
    expect_equal(do.call(person_2007, stats::setNames(list("NA(b)"), one)), "NA(b)", info = one)
  }
  # Bronchitis was answered, so the respiratory variable is missing for another reason
  expect_equal(person_2007(CCC_91A = 2), "NA(b)")
})

test_that("multiple_conditions_fun4 gives the same count as multiple_conditions_fun2 when all is answered", {
  expect_equal(person_2007(CCC_91A = 2, resp_condition_der = 3), 1)
  expect_equal(person_2007(CCC_91A = 1, resp_condition_der = 1), 2)
})

test_that("fewer_questions_fun shows whose count leaves out a question", {
  # Arthritis
  expect_equal(fewer_questions_fun("1", 2, 3), 2)
  expect_equal(fewer_questions_fun("1", "NA(a)", 3), 1)
  expect_equal(fewer_questions_fun(factor("0", levels = c("0", "5+")), haven::tagged_na("b"), 3), 1)
  # Bronchitis
  expect_equal(fewer_questions_fun("1", 2, "NA(b)", "NA(b)"), 1)
  expect_equal(fewer_questions_fun("1", 2, 3, "NA(b)"), 1)
  expect_equal(fewer_questions_fun("1", 2, 3, 2), 2)
  # A respiratory condition is known, so bronchitis adds nothing
  expect_equal(fewer_questions_fun("1", 2, 1, "NA(b)"), 2)
  expect_equal(fewer_questions_fun("5+", 2, factor("2", levels = c("2", "3")), "NA(b)"), 2)
})

test_that("fewer_questions_fun is missing, with the same reason, when the count is", {
  expect_equal(fewer_questions_fun("NA(b)", "NA(b)", 3), "NA(b)")
  expect_equal(fewer_questions_fun(factor("NA(a)"), "NA(a)", "NA(a)", "NA(a)"), "NA(a)")
  expect_equal(fewer_questions_fun(NA, 2, 3), "NA(b)")
  expect_equal(fewer_questions_fun(haven::tagged_na("a"), 2, 3), "NA(a)")
  expect_equal(fewer_questions_fun(c("1", "NA(b)"), c("NA(b)", "NA(b)"), c(3, 3)), c("1", "NA(b)"))
})

test_that("number_conditions lists its missing values in the worksheet", {
  details <- load_worksheet_metadata("variable_details", use_rdata = FALSE)
  rows <- details[details$variable == "number_conditions", ]
  for (inputs in unique(rows$variableStart)) {
    expect_true(all(c("NA::a", "NA::b") %in% rows$recEnd[rows$variableStart == inputs]))
  }
})

test_that("the worksheet gives each survey the inputs its rule needs", {
  details <- load_worksheet_metadata("variable_details", use_rdata = FALSE)
  rows <- details[details$variable == "number_conditions" & grepl("^Func::", details$recEnd), ]
  row_for <- function(survey) {
    found <- rows[vapply(strsplit(rows$databaseStart, ", *"), function(x) survey %in% x, logical(1)), ]
    expect_equal(nrow(found), 1, info = survey)
    found
  }
  for (survey in paste0("cchs", c("2009_2010", "2010", "2011_2012", "2012", "2013_2014"))) {
    expect_match(row_for(paste0(survey, "_p"))$variableStart, "CCC_051, DHHGAGE_cont\\]")
    expect_match(row_for(paste0(survey, "_m"))$variableStart, "CCC_051, DHH_AGE\\]")
  }
  expect_match(row_for("cchs2014_p")$variableStart, "CCC_051, DHHGAGE_cont\\]")
  expect_match(row_for("cchs2009_m")$variableStart, "CCC_051, DHH_AGE\\]")
  expect_match(row_for("cchs2015_2016_p")$variableStart, "CCC_051, DHHGAGE_cont\\]")
  expect_match(row_for("cchs2015_2016_m")$variableStart, "CCC_051, DHH_AGE\\]")
  for (survey in paste0("cchs2007_2008", c("_p", "_m"))) {
    expect_equal(row_for(survey)$recEnd, "Func::multiple_conditions_fun4")
    expect_match(row_for(survey)$variableStart, "CCC_051, CCC_91A, CCC_91E, CCC_91F, CCC_031\\]")
  }
  # Every question was asked at every age, so a missing answer is a missing count
  for (survey in paste0("cchs", c("2001", "2003", "2005", "2017_2018"))) for (type in c("_p", "_m")) {
    expect_match(row_for(paste0(survey, type))$variableStart, "resp_condition_der, CCC_051\\]")
  }
})
