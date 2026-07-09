# resolve_arm() rule matrix: {arm_mode in actual/planned} x
# {dataset kind in subject/bds/occurrence} x {override set/unset} = 12 cells.
# Estimand is per-output (`options$arm_mode`), not study-level, so the
# matrix parameterizes on options.

.arm_catalog <- function(dir) {
  con <- engine_open()
  adsl <- data.frame(USUBJID = "S1", AGE = 40, SEX = "M")
  advs <- data.frame(USUBJID = "S1", PARAMCD = "SYSBP", AVAL = 120)
  adae <- data.frame(
    USUBJID = "S1",
    AEDECOD = "Headache",
    AESOC = "Nervous system",
    stringsAsFactors = FALSE
  )
  p1 <- file.path(dir, "adsl.parquet")
  p2 <- file.path(dir, "advs.parquet")
  p3 <- file.path(dir, "adae.parquet")
  nanoparquet::write_parquet(adsl, p1)
  nanoparquet::write_parquet(advs, p2)
  nanoparquet::write_parquet(adae, p3)
  register_dataset(con, "ADSL", p1)
  register_dataset(con, "ADVS", p2)
  register_dataset(con, "ADAE", p3)
  con
}

.arm_obj <- function(dataset, options = list()) {
  object(
    id = "arm1",
    type = "summary",
    dataset = dataset,
    title = "arm",
    options = options,
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01A"))),
      role(
        slot = "summarize",
        items = list(data_item(name = "AGE", role_type = "measure"))
      )
    )
  )
}

test_that("resolve_arm: subject-kind, no override, actual/planned -> TRT01A/P", {
  dir <- withr::local_tempdir()
  con <- .arm_catalog(dir)
  withr::defer(engine_close(con))
  expect_identical(
    resolve_arm(.arm_obj("ADSL", list(arm_mode = "actual")), con),
    "TRT01A"
  )
  expect_identical(
    resolve_arm(.arm_obj("ADSL", list(arm_mode = "planned")), con),
    "TRT01P"
  )
})

test_that("resolve_arm: bds-kind, no override, actual/planned -> TRTA/P", {
  dir <- withr::local_tempdir()
  con <- .arm_catalog(dir)
  withr::defer(engine_close(con))
  expect_identical(
    resolve_arm(.arm_obj("ADVS", list(arm_mode = "actual")), con),
    "TRTA"
  )
  expect_identical(
    resolve_arm(.arm_obj("ADVS", list(arm_mode = "planned")), con),
    "TRTP"
  )
})

test_that("resolve_arm: occurrence-kind, no override, actual/planned -> TRTA/P", {
  dir <- withr::local_tempdir()
  con <- .arm_catalog(dir)
  withr::defer(engine_close(con))
  expect_identical(
    resolve_arm(.arm_obj("ADAE", list(arm_mode = "actual")), con),
    "TRTA"
  )
  expect_identical(
    resolve_arm(.arm_obj("ADAE", list(arm_mode = "planned")), con),
    "TRTP"
  )
})

test_that("resolve_arm: object override wins over kind + mode", {
  dir <- withr::local_tempdir()
  con <- .arm_catalog(dir)
  withr::defer(engine_close(con))
  # Override on a subject dataset -- would resolve to TRT01A by rule.
  obj_sub <- .arm_obj("ADSL", list(arm_mode = "actual", arm = "TRT01AN"))
  expect_identical(resolve_arm(obj_sub, con), "TRT01AN")
  # Override on a bds dataset.
  obj_bds <- .arm_obj("ADVS", list(arm_mode = "planned", arm = "TRTAX"))
  expect_identical(resolve_arm(obj_bds, con), "TRTAX")
  # Override on an occurrence dataset.
  obj_occ <- .arm_obj("ADAE", list(arm_mode = "actual", arm = "TRTAZ"))
  expect_identical(resolve_arm(obj_occ, con), "TRTAZ")
})

test_that("resolve_arm: default arm_mode is planned when options$arm_mode is unset", {
  # Planned matches the historical preset default (`TRT01P`) so a
  # not-yet-migrated output continues to resolve as before. Generators
  # seed the correct mode when they seed the output.
  dir <- withr::local_tempdir()
  con <- .arm_catalog(dir)
  withr::defer(engine_close(con))
  expect_identical(resolve_arm(.arm_obj("ADSL"), con), "TRT01P")
})

test_that("resolve_arm: an explicit mode arg wins over options$arm_mode", {
  dir <- withr::local_tempdir()
  con <- .arm_catalog(dir)
  withr::defer(engine_close(con))
  # options say planned, but the caller passes an already-resolved mode (e.g.
  # from a population basis) -> the mode arg drives the rule table.
  obj <- .arm_obj("ADSL", list(arm_mode = "planned"))
  expect_identical(resolve_arm(obj, con, mode = "actual"), "TRT01A")
  expect_identical(resolve_arm(obj, con, mode = "planned"), "TRT01P")
  # mode = NULL keeps the legacy options read.
  expect_identical(resolve_arm(obj, con, mode = NULL), "TRT01P")
})

test_that("resolve_arm(role = 'pop') reads options$population as the denominator dataset", {
  dir <- withr::local_tempdir()
  con <- .arm_catalog(dir)
  withr::defer(engine_close(con))
  # ADAE (occurrence) with ADSL as the population dataset -> pop arm is
  # subject-kind (TRT01A/P). arm_mode = "actual" -> TRT01A.
  obj <- .arm_obj(
    "ADAE",
    list(arm_mode = "actual", population = "ADSL")
  )
  expect_identical(resolve_arm(obj, con, role = "pop"), "TRT01A")
  # pop_arm override wins for role = "pop".
  obj2 <- .arm_obj(
    "ADAE",
    list(arm_mode = "actual", population = "ADSL", pop_arm = "TRT01AN")
  )
  expect_identical(resolve_arm(obj2, con, role = "pop"), "TRT01AN")
})
