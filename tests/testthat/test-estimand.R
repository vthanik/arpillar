# Estimand resolution (⑩): actual/planned defaults from the bound population's
# basis, overridable per output, gated so a custom arm var (DOSGRP) is used
# verbatim and a non-existent rule-table column never crashes the pull.
#
# The design is a HYBRID, forced by real CDISC shapes: real ADAE carries only
# TRTA (no TRT01P), real ADSL carries TRT01A/P -- so only the kind->family rule
# table (resolve_arm) spans both frames. `.arm_var` keeps the Roles pick unless
# an estimand mode + a standard family + an EXISTING rule-table column all line
# up to override it.

.est_catalog <- function(dir) {
  con <- engine_open()
  # ADSL: subject-level, carries both estimand families + a custom arm var.
  adsl <- data.frame(
    USUBJID = c("S1", "S2"),
    TRT01A = c("A", "B"),
    TRT01P = c("A", "B"),
    DOSGRP = c("Low", "High"),
    AGE = c(40L, 50L),
    stringsAsFactors = FALSE
  )
  # ADAE: event-level, carries ONLY TRTA (the real-pilot shape) + a DECOD topic.
  adae <- data.frame(
    USUBJID = c("S1", "S1"),
    TRTA = c("A", "A"),
    AEDECOD = c("Headache", "Nausea"),
    stringsAsFactors = FALSE
  )
  p1 <- file.path(dir, "adsl.parquet")
  p2 <- file.path(dir, "adae.parquet")
  nanoparquet::write_parquet(adsl, p1)
  nanoparquet::write_parquet(adae, p2)
  register_dataset(con, "ADSL", p1)
  register_dataset(con, "ADAE", p2)
  con
}

.est_obj <- function(type, dataset, role, options = list()) {
  object(
    id = "e1",
    type = type,
    dataset = dataset,
    title = "e",
    options = options,
    roles = list(
      role(slot = "treatment", items = list(data_item(name = role))),
      role(
        slot = "summarize",
        items = list(data_item(name = "AGE", role_type = "measure"))
      )
    )
  )
}

# ---- .is_std_arm -----------------------------------------------------------

test_that(".is_std_arm matches only the actual/planned rule-table families", {
  for (v in c("TRT01A", "TRT01P", "TRTA", "TRTP")) {
    expect_true(arpillar:::.is_std_arm(v), info = v)
  }
  for (v in c(
    "DOSGRP",
    "ARM",
    "ACTARM",
    "ACTARMCD",
    "TRT02A",
    "TRTAN",
    "",
    NA_character_
  )) {
    expect_false(arpillar:::.is_std_arm(v), info = paste(v))
  }
})

# ---- .estimand_mode --------------------------------------------------------

test_that(".estimand_mode: an explicit actual/planned toggle wins", {
  obj <- .est_obj("summary", "ADSL", "TRT01P", list(arm_mode = "actual"))
  expect_identical(arpillar:::.estimand_mode(obj, list()), "actual")
  obj2 <- .est_obj("summary", "ADSL", "TRT01P", list(arm_mode = "planned"))
  expect_identical(arpillar:::.estimand_mode(obj2, list()), "planned")
})

test_that(".estimand_mode: a bound population basis drives when the toggle is auto/unset", {
  theme <- list(
    populations = list(
      saf = list(label = "Safety", dataset = "ADSL", basis = "actual"),
      eff = list(label = "Efficacy", dataset = "ADSL", basis = "planned")
    )
  )
  # arm_mode unset -> basis.
  saf <- .est_obj("summary", "ADSL", "TRT01P", list(population = "saf"))
  expect_identical(arpillar:::.estimand_mode(saf, theme), "actual")
  eff <- .est_obj("summary", "ADSL", "TRT01P", list(population = "eff"))
  expect_identical(arpillar:::.estimand_mode(eff, theme), "planned")
  # arm_mode = "auto" is treated as unset -> basis still drives.
  auto <- .est_obj(
    "summary",
    "ADSL",
    "TRT01P",
    list(population = "saf", arm_mode = "auto")
  )
  expect_identical(arpillar:::.estimand_mode(auto, theme), "actual")
})

test_that(".estimand_mode: falls back to the generator convention with no basis", {
  # occurrence -> actual; every other generator -> planned. Matches the
  # historical per-generator preset seed (now removed).
  occ <- .est_obj("occurrence", "ADAE", "TRT01P")
  expect_identical(arpillar:::.estimand_mode(occ, list()), "actual")
  sm <- .est_obj("summary", "ADSL", "TRT01P")
  expect_identical(arpillar:::.estimand_mode(sm, list()), "planned")
})

# ---- .column_present -------------------------------------------------------

test_that(".column_present reflects the catalog, and is FALSE without one", {
  dir <- withr::local_tempdir()
  con <- .est_catalog(dir)
  withr::defer(engine_close(con))
  expect_true(arpillar:::.column_present(con, "ADSL", "TRT01A"))
  expect_false(arpillar:::.column_present(con, "ADAE", "TRT01A"))
  expect_false(arpillar:::.column_present(NULL, "ADSL", "TRT01A"))
})

# ---- .arm_var integration --------------------------------------------------

test_that(".arm_var: an explicit toggle picks the estimand column when it exists", {
  dir <- withr::local_tempdir()
  con <- .est_catalog(dir)
  withr::defer(engine_close(con))
  # subject frame, role TRT01P, actual -> TRT01A (exists in ADSL).
  obj <- .est_obj("summary", "ADSL", "TRT01P", list(arm_mode = "actual"))
  expect_identical(arpillar:::.arm_var(obj, catalog = con), "TRT01A")
})

test_that(".arm_var: population basis drives the estimand with no toggle", {
  dir <- withr::local_tempdir()
  con <- .est_catalog(dir)
  withr::defer(engine_close(con))
  theme <- list(
    populations = list(saf = list(dataset = "ADSL", basis = "actual"))
  )
  obj <- .est_obj("summary", "ADSL", "TRT01P", list(population = "saf"))
  expect_identical(
    arpillar:::.arm_var(obj, catalog = con, theme = theme),
    "TRT01A"
  )
})

test_that(".arm_var: a custom arm var (DOSGRP) is used verbatim, never swapped", {
  dir <- withr::local_tempdir()
  con <- .est_catalog(dir)
  withr::defer(engine_close(con))
  # Even with an actual estimand, a non-standard family has no A/P counterpart
  # the rule table can derive -> the Roles pick wins.
  obj <- .est_obj("summary", "ADSL", "DOSGRP", list(arm_mode = "actual"))
  expect_identical(arpillar:::.arm_var(obj, catalog = con), "DOSGRP")
})

test_that(".arm_var: real-ADAE shape -- role TRT01P, actual -> TRTA (existence-gated)", {
  dir <- withr::local_tempdir()
  con <- .est_catalog(dir)
  withr::defer(engine_close(con))
  # ADAE carries only TRTA. resolve_arm(occurrence, actual) -> TRTA, which
  # EXISTS -> used, though the role var (TRT01P) is absent from the event frame.
  obj <- .est_obj("occurrence", "ADAE", "TRT01P", list(arm_mode = "actual"))
  expect_identical(arpillar:::.arm_var(obj, catalog = con), "TRTA")
})

test_that(".arm_var: a missing rule-table counterpart falls back to the role var", {
  dir <- withr::local_tempdir()
  con <- .est_catalog(dir)
  withr::defer(engine_close(con))
  # planned on the event frame -> resolve_arm -> TRTP, which is ABSENT from
  # ADAE -> fall back to the role var (never invent a non-existent column).
  obj <- .est_obj("occurrence", "ADAE", "TRT01P", list(arm_mode = "planned"))
  expect_identical(arpillar:::.arm_var(obj, catalog = con), "TRT01P")
})

test_that(".arm_var: no catalog -> the role var verbatim (render_display fallback)", {
  obj <- .est_obj("summary", "ADSL", "TRT01P", list(arm_mode = "actual"))
  expect_identical(arpillar:::.arm_var(obj), "TRT01P")
})

test_that(".arm_var: a raw options$arm override wins over everything", {
  dir <- withr::local_tempdir()
  con <- .est_catalog(dir)
  withr::defer(engine_close(con))
  obj <- .est_obj(
    "summary",
    "ADSL",
    "TRT01P",
    list(arm_mode = "actual", arm = "DOSGRP")
  )
  expect_identical(arpillar:::.arm_var(obj, catalog = con), "DOSGRP")
})
