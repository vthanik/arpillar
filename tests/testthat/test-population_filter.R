# Phase 2 functional proof: a bound analysis set actually SUBSETS the ARD.
# Setup writes theme$populations[[id]] = {label, dataset, filter}; build_ard
# resolves options$population -> that set and ANDs its compiled filter into the
# pull(s). An empty theme leaves the ARD unfiltered (the golden-safe path,
# covered by the golden suite); here we prove the filtered path moves the data.

.pop_theme <- function() {
  list(
    populations = list(
      safety = list(
        label = "Safety Analysis Set",
        dataset = "ADSL",
        filter = 'SAFFL == "Y"'
      )
    )
  )
}

# ---- summary: the population N and stats reflect the set filter ------------

.popfilt_adsl <- function(dir) {
  df <- data.frame(
    USUBJID = sprintf("S%02d", 1:6),
    TRT01P = c("A", "A", "A", "B", "B", "B"),
    SAFFL = c("Y", "Y", "N", "Y", "Y", "N"),
    AGE = c(30, 40, 99, 50, 60, 10),
    SEX = c("M", "F", "M", "F", "M", "F"),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adsl.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.popfilt_summary_obj <- function(population = NULL) {
  opts <- list()
  if (!is.null(population)) {
    opts$population <- population
  }
  object(
    id = "demo",
    type = "summary",
    dataset = "ADSL",
    options = opts,
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(
          data_item(name = "AGE", role_type = "measure"),
          data_item(name = "SEX", role_type = "category")
        )
      )
    )
  )
}

.stat_at <- function(d, var, arm, stat_name, level = NA) {
  hit <- d$variable == var & d$group1_level == arm & d$stat_name == stat_name
  if (!is.na(level)) {
    hit <- hit & d$variable_level == level
  }
  v <- unlist(d$stat[hit])
  if (length(v) == 0L) NA_real_ else v[[1L]]
}

test_that("a summary bound to Safety subsets to SAFFL == 'Y' (N and stats drop)", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", .popfilt_adsl(dir))

  # No population bound + no theme -> the full ADSL (the golden path).
  full <- as.data.frame(build_ard(con, .popfilt_summary_obj()))
  # Bound to "safety", theme carries the SAFFL == "Y" filter.
  saf <- as.data.frame(build_ard(
    con,
    .popfilt_summary_obj("safety"),
    .pop_theme()
  ))

  # (a) The categorical population N per arm drops from 3 to 2 (S03/S06 out).
  expect_equal(.stat_at(full, "SEX", "A", "N"), 3)
  expect_equal(.stat_at(saf, "SEX", "A", "N"), 2)
  expect_equal(.stat_at(full, "SEX", "B", "N"), 3)
  expect_equal(.stat_at(saf, "SEX", "B", "N"), 2)

  # (b) The continuous stat changes: arm A AGE mean 56.33 (30,40,99) -> 35 (30,40).
  expect_equal(.stat_at(full, "AGE", "A", "mean"), mean(c(30, 40, 99)))
  expect_equal(.stat_at(saf, "AGE", "A", "mean"), 35)
})

# ---- occurrence: numerator AND denominator share the set ------------------

.popfilt_occ_adsl <- function(dir) {
  df <- data.frame(
    USUBJID = c("S01", "S02", "S03", "S04"),
    TRT01P = c("A", "A", "A", "B"),
    SAFFL = c("Y", "Y", "N", "Y"),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adsl.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.popfilt_occ_adae <- function(dir) {
  df <- data.frame(
    USUBJID = c("S01", "S02", "S03"),
    TRT01P = c("A", "A", "A"),
    SAFFL = c("Y", "Y", "N"),
    AEBODSYS = c("GI", "GI", "GI"),
    AEDECOD = c("Nausea", "Nausea", "Nausea"),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adae.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.popfilt_occ_obj <- function(population = "ADSL") {
  object(
    id = "occ",
    type = "occurrence",
    dataset = "ADAE",
    options = list(population = population),
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "hierarchy",
        items = list(
          data_item(name = "AEBODSYS"),
          data_item(name = "AEDECOD")
        )
      )
    )
  )
}

test_that("an occurrence bound to Safety filters BOTH numerator and denominator", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", .popfilt_occ_adsl(dir))
  register_dataset(con, "ADAE", .popfilt_occ_adae(dir))

  # Legacy literal "ADSL", no theme: full ADSL denominator, unfiltered events.
  full <- as.data.frame(build_ard(con, .popfilt_occ_obj("ADSL")))
  # Bound to "safety": SAFFL == "Y" scopes the ADAE events AND the ADSL denom.
  saf <- as.data.frame(build_ard(con, .popfilt_occ_obj("safety"), .pop_theme()))

  # Denominator N, arm A: 3 (S01,S02,S03) unfiltered -> 2 (S01,S02) on safety.
  expect_equal(.stat_at(full, "AEBODSYS", "A", "N", level = "GI"), 3)
  expect_equal(.stat_at(saf, "AEBODSYS", "A", "N", level = "GI"), 2)

  # Numerator n, GI arm A: 3 subjects -> 2 (S03's event dropped by the filter).
  expect_equal(.stat_at(full, "AEBODSYS", "A", "n", level = "GI"), 3)
  expect_equal(.stat_at(saf, "AEBODSYS", "A", "n", level = "GI"), 2)
})

test_that("an orphan population id falls back to the study subject-level dataset", {
  # A preset bound to "safety" on a project that never defined the set: the id
  # is unknown (legacy-literal "safety" is not a registered dataset), so the
  # occurrence denominator falls back to theme$data$pop_dataset (registered),
  # unfiltered -- it renders rather than aborting.
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", .popfilt_occ_adsl(dir))
  register_dataset(con, "ADAE", .popfilt_occ_adae(dir))

  theme <- list(data = list(pop_dataset = "ADSL")) # no populations register
  orphan <- as.data.frame(build_ard(con, .popfilt_occ_obj("safety"), theme))
  # Full (unfiltered) ADSL denominator, arm A: 3.
  expect_equal(.stat_at(orphan, "AEBODSYS", "A", "N", level = "GI"), 3)
})

test_that("an orphan occurrence with an estimand probes the fallback dataset's arm", {
  # Regression: an output with an estimand (arm_mode = "actual") bound to an
  # orphan "safety" must probe the pop arm against the FALLBACK denominator
  # (ADSL -> TRT01A), not the unregistered set id (-> generic TRTA). Otherwise
  # the arm probe and the denominator pull diverge and `.require_present` aborts
  # with `"TRTA" is not in the dataset`.
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))

  adsl <- data.frame(
    USUBJID = c("S01", "S02", "S03", "S04"),
    TRT01A = c("A", "A", "A", "B"),
    stringsAsFactors = FALSE
  )
  adsl_pq <- file.path(dir, "adsl.parquet")
  nanoparquet::write_parquet(adsl, adsl_pq)
  register_dataset(con, "ADSL", adsl_pq)

  adae <- data.frame(
    USUBJID = c("S01", "S02", "S03"),
    TRTA = c("A", "A", "A"),
    AEBODSYS = c("GI", "GI", "GI"),
    AEDECOD = c("Nausea", "Nausea", "Nausea"),
    stringsAsFactors = FALSE
  )
  adae_pq <- file.path(dir, "adae.parquet")
  nanoparquet::write_parquet(adae, adae_pq)
  register_dataset(con, "ADAE", adae_pq)

  obj <- object(
    id = "occ",
    type = "occurrence",
    dataset = "ADAE",
    options = list(population = "safety", arm_mode = "actual"),
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRTA"))),
      role(
        slot = "hierarchy",
        items = list(
          data_item(name = "AEBODSYS"),
          data_item(name = "AEDECOD")
        )
      )
    )
  )
  # No populations register -> "safety" is orphan -> denominator falls back to
  # ADSL, whose subject-level arm is TRT01A. The render must NOT abort.
  d <- as.data.frame(build_ard(con, obj, list()))
  expect_equal(.stat_at(d, "AEBODSYS", "A", "N", level = "GI"), 3)
})
