# ARD-stage tests: build_ard() over an ADSL-like fixture. Each test opens its
# own catalog and closes it on exit. The central correctness assertion is the
# population-N percent base under missingness.

# A 2-arm ADSL with a deliberate missing SEX (subject S03, arm A) so the
# population N and the non-missing N diverge -- the % base test hinges on it.
.write_adsl <- function(dir) {
  df <- data.frame(
    USUBJID = sprintf("S%02d", 1:8),
    TRT01P = c("A", "B", "A", "B", "A", "B", "A", "B"),
    AGE = c(30, 40, NA, 60, 55, 33, 44, 51),
    SEX = c("M", "F", NA, "F", "F", "M", "M", "F"),
    RACE = c(
      "WHITE",
      "ASIAN",
      "BLACK",
      "WHITE",
      "ASIAN",
      "BLACK",
      "WHITE",
      "ASIAN"
    ),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adsl.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

# A summary object: treatment = TRT01P, summarize = ordered [AGE, SEX, RACE],
# a population filter keeping everyone (no-op) so the filtered pull is exercised.
.summary_object <- function(filters = list()) {
  object(
    id = "t1",
    type = "summary",
    dataset = "ADSL",
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(
          data_item(name = "AGE", role_type = "measure"),
          data_item(name = "SEX", role_type = "category"),
          data_item(name = "RACE", role_type = "category")
        )
      )
    ),
    filters = filters
  )
}

test_that("build_ard returns a cards ARD split by the two arms", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  ard <- build_ard(con, .summary_object())

  # It is a cards ARD (card tibble).
  expect_s3_class(ard, "card")

  d <- as.data.frame(ard)

  # AGE contributes mean and sd (a continuous summary).
  age <- d[d$variable == "AGE", ]
  expect_true(all(c("mean", "sd") %in% age$stat_name))

  # SEX and RACE contribute n and percent (a categorical tabulation).
  for (v in c("SEX", "RACE")) {
    catv <- d[d$variable == v, ]
    expect_true(all(c("n", "p") %in% catv$stat_name))
  }

  # Split by the two arms (the group is TRT01P with levels A and B).
  expect_equal(unique(d$group1[!is.na(d$group1)]), "TRT01P")
  arms <- unique(d$group1_level[d$variable == "SEX"])
  expect_setequal(as.character(arms), c("A", "B"))
})

test_that("categorical percent base is the POPULATION N under missingness", {
  # Arm A rows: S01(M), S03(NA), S05(F), S07(M) -> 4 subjects, but only 3 have a
  # non-missing SEX. The population-N base must be 4, NOT 3, so a subject with a
  # missing SEX still counts in the arm N.
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  d <- as.data.frame(build_ard(con, .summary_object()))
  sex_a <- d[d$variable == "SEX" & d$group1_level == "A", ]

  # N (the denominator) is the arm's POPULATION count (4), not the non-missing
  # count (3).
  n_stat <- unique(unlist(sex_a$stat[sex_a$stat_name == "N"]))
  expect_equal(n_stat, 4)

  # And the percent rebases on 4: M appears twice in arm A (S01, S07) -> 2/4.
  m_p <- sex_a$stat[sex_a$variable_level == "M" & sex_a$stat_name == "p"][[1L]]
  expect_equal(m_p, 2 / 4)

  # Cross-check: the non-missing base (3) would give 2/3, which we must NOT see.
  expect_false(isTRUE(all.equal(m_p, 2 / 3)))
})

test_that("summarize ORDER (AGE, SEX, RACE) is preserved in the ARD", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  d <- as.data.frame(build_ard(con, .summary_object()))
  # Drop the trailing by-variable row cards appends (variable == the arm var).
  vars <- d$variable[d$variable != "TRT01P"]
  seen <- vars[!duplicated(vars)]
  expect_equal(seen, c("AGE", "SEX", "RACE"))
})

test_that("a population filter scopes the rows the ARD is built on", {
  # Keep only arm A subjects (4 of 8). The pushed-down WHERE means arm B never
  # reaches cards, so the ARD has no B level.
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  filt <- list(list(column = "TRT01P", op = "==", value = "A"))
  d <- as.data.frame(build_ard(con, .summary_object(filters = filt)))
  arms <- unique(d$group1_level[d$variable == "SEX"])
  expect_equal(as.character(arms), "A")

  # The arm-A SEX N is still the population count of the FILTERED set (4).
  n_stat <- unique(unlist(
    d$stat[d$variable == "SEX" & d$stat_name == "N"]
  ))
  expect_equal(n_stat, 4)
})

test_that("crosstab builds a 2-way categorical ARD, population-N based", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  obj <- object(
    id = "x1",
    type = "crosstab",
    dataset = "ADSL",
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(
          data_item(name = "SEX", role_type = "category")
        )
      )
    )
  )
  d <- as.data.frame(build_ard(con, obj))
  sex <- d[d$variable == "SEX", ]
  expect_true(all(c("n", "p", "N") %in% sex$stat_name))
  # Population-N base again: arm A SEX N == 4 despite one missing SEX.
  n_a <- unique(unlist(
    sex$stat[sex$group1_level == "A" & sex$stat_name == "N"]
  ))
  expect_equal(n_a, 4)
})

test_that("a bad object aborts with class arpillar_error_input", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  # Missing the required treatment role.
  no_arm <- object(
    id = "b1",
    type = "summary",
    dataset = "ADSL",
    roles = list(
      role(
        slot = "summarize",
        items = list(
          data_item(name = "AGE", role_type = "measure")
        )
      )
    )
  )
  expect_error(build_ard(con, no_arm), class = "arpillar_error_input")

  # A summarize item whose column is absent from the dataset.
  bad_col <- object(
    id = "b2",
    type = "summary",
    dataset = "ADSL",
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(
          data_item(name = "NOPE", role_type = "measure")
        )
      )
    )
  )
  expect_error(build_ard(con, bad_col), class = "arpillar_error_input")

  # An unbound dataset ("") cannot be resolved.
  no_ds <- object(
    id = "b3",
    type = "summary",
    dataset = "",
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(
          data_item(name = "AGE", role_type = "measure")
        )
      )
    )
  )
  expect_error(build_ard(con, no_ds), class = "arpillar_error_input")

  # A non-object argument.
  expect_error(build_ard(con, list()), class = "arpillar_error_input")
})

test_that("build_ard computes the extended continuous vocabulary correctly", {
  dir <- withr::local_tempdir()
  pq <- .write_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)

  d <- as.data.frame(build_ard(con, .summary_object()))
  a <- d[
    vapply(
      d$group1_level,
      function(v) identical(as.character(v[[1L]]), "A"),
      logical(1)
    ),
  ]
  pick <- function(s) {
    as.numeric(a$stat[a$variable == "AGE" & a$stat_name == s][[1L]])
  }

  # Arm A AGE is c(30, NA, 55, 44): every extended atom is non-missing based
  # (na.rm), denominators use the non-missing n = 3. Pin each engine value
  # against the textbook formula on the SAME vector -- proves the atom is now
  # LIVE and numerically correct, not the silent NA of the pre-extension leg.
  x <- c(30, 55, 44)
  expect_equal(pick("sum"), sum(x))
  expect_equal(pick("var"), stats::var(x))
  expect_equal(pick("se"), stats::sd(x) / sqrt(length(x)))
  expect_equal(pick("cv"), 100 * stats::sd(x) / mean(x))
  expect_equal(
    pick("iqr"),
    unname(diff(stats::quantile(x, c(0.25, 0.75), type = 2)))
  )
  expect_equal(pick("p90"), unname(stats::quantile(x, 0.90, type = 2)))
  expect_equal(pick("geomean"), exp(mean(log(x))))
  expect_equal(pick("geocv"), 100 * sqrt(exp(stats::sd(log(x))^2) - 1))
  tc <- stats::qt(0.975, length(x) - 1L)
  expect_equal(pick("lclm"), mean(x) - tc * stats::sd(x) / sqrt(length(x)))
  expect_equal(pick("uclm"), mean(x) + tc * stats::sd(x) / sqrt(length(x)))

  # The default eight remain (subset check -- adding atoms must not drop any).
  expect_true(all(
    c("N", "mean", "sd", "median", "p25", "p75", "min", "max") %in% a$stat_name
  ))
})
