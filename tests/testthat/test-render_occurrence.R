# The "occurrence" generator: a subject-level AE incidence table with a
# SOC>PT hierarchy, n(%) per treatment arm, population-N denominator.
#
# TWO datasets are registered: ADSL (subject-level, the population/denominator
# frame) and ADAE (event-level, several rows per subject). Reusing ADAE as its
# own denominator would give the WRONG N (event-row count, not subject count)
# -- this is the central correctness property these tests pin.
#
# Fixture hand-checked (arm N = 4 from ADSL; values are n (p%)):
#   Arm A (S001, S002): SOC GI = 2 (50.0); PT Nausea = 2 (50.0); PT Vomiting =
#     1 (25.0). S001 has BOTH a Nausea and a Vomiting row but counts once at
#     GI (subject-level dedup).
#   Arm B (S005): SOC Cardiac = 1 (25.0); PT AF = 1 (25.0); SOC GI = 0 (0.0).
#   Arm C (S009, S010): SOC GI = 1 (25.0), PT Nausea = 1 (25.0); SOC Cardiac =
#     1 (25.0), PT AF = 1 (25.0).
#   S003, S004, S006-S008, S011, S012 have zero AE rows -- they still count in
#     the population N (this is why the denominator must be ADSL, not ADAE).

.write_occ_adsl <- function(dir) {
  df <- data.frame(
    USUBJID = sprintf("S%03d", 1:12),
    TRT01P = rep(c("A", "B", "C"), each = 4),
    SAFFL = "Y",
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adsl.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.write_occ_adae <- function(dir) {
  df <- data.frame(
    USUBJID = c("S001", "S001", "S005", "S009", "S010", "S002"),
    TRT01P = c("A", "A", "B", "C", "C", "A"),
    AEBODSYS = c("GI", "GI", "Cardiac", "GI", "Cardiac", "GI"),
    AEDECOD = c("Nausea", "Vomiting", "AF", "Nausea", "AF", "Nausea"),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adae.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.occ_object <- function(
  hierarchy = c("AEBODSYS", "AEDECOD"),
  options = list()
) {
  object(
    id = "occ1",
    type = "occurrence",
    dataset = "ADAE",
    options = c(list(population = "ADSL"), options),
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "hierarchy",
        items = lapply(hierarchy, function(v) data_item(name = v))
      )
    )
  )
}

.occ_catalog <- function(dir) {
  con <- engine_open()
  register_dataset(con, "ADSL", .write_occ_adsl(dir))
  register_dataset(con, "ADAE", .write_occ_adae(dir))
  con
}

test_that("build_ard: occurrence produces a hierarchical ARD keyed on subjects, not events", {
  dir <- withr::local_tempdir()
  con <- .occ_catalog(dir)
  withr::defer(engine_close(con))

  ard <- build_ard(con, .occ_object())
  expect_s3_class(ard, "card")
  d <- as.data.frame(ard)

  # Both hierarchy variables appear as ARD 'variable' entries.
  expect_true(all(c("AEBODSYS", "AEDECOD") %in% d$variable))

  # Subject-level dedup: S001 has 2 GI-SOC rows (Nausea + Vomiting) but the
  # SOC "GI" node counts him once -- n=2 for arm A (S001 + S002), NOT 3 events.
  soc_gi_a <- d[
    d$variable == "AEBODSYS" &
      d$variable_level == "GI" &
      d$group1_level == "A" &
      d$stat_name == "n",
  ]
  expect_equal(unlist(soc_gi_a$stat), 2)

  # Population-N denominator: arm A's N is 4 (from ADSL), not the 3 distinct
  # subjects who actually have an AE row in arm A.
  soc_gi_a_N <- d[
    d$variable == "AEBODSYS" &
      d$variable_level == "GI" &
      d$group1_level == "A" &
      d$stat_name == "N",
  ]
  expect_equal(unlist(soc_gi_a_N$stat), 4)
})

test_that("build_ard: occurrence hand-checked incidence counts (n, N, p) per the fixture", {
  dir <- withr::local_tempdir()
  con <- .occ_catalog(dir)
  withr::defer(engine_close(con))

  d <- as.data.frame(build_ard(con, .occ_object()))

  .stat <- function(var, level, arm, stat_name) {
    hit <- d$variable == var &
      d$variable_level == level &
      d$group1_level == arm &
      d$stat_name == stat_name
    unlist(d$stat[hit])
  }

  # Arm A: GI=2/4=0.5, Nausea=2/4=0.5, Vomiting=1/4=0.25.
  expect_equal(.stat("AEBODSYS", "GI", "A", "n"), 2)
  expect_equal(.stat("AEBODSYS", "GI", "A", "p"), 0.5)
  expect_equal(.stat("AEDECOD", "Nausea", "A", "n"), 2)
  expect_equal(.stat("AEDECOD", "Nausea", "A", "p"), 0.5)
  expect_equal(.stat("AEDECOD", "Vomiting", "A", "n"), 1)
  expect_equal(.stat("AEDECOD", "Vomiting", "A", "p"), 0.25)

  # Arm B: Cardiac=1/4=0.25, AF=1/4=0.25, GI=0/4=0.
  expect_equal(.stat("AEBODSYS", "Cardiac", "B", "n"), 1)
  expect_equal(.stat("AEBODSYS", "Cardiac", "B", "p"), 0.25)
  expect_equal(.stat("AEDECOD", "AF", "B", "n"), 1)
  expect_equal(.stat("AEBODSYS", "GI", "B", "n"), 0)

  # Arm C: GI=1/4, Nausea=1/4, Cardiac=1/4, AF=1/4.
  expect_equal(.stat("AEBODSYS", "GI", "C", "n"), 1)
  expect_equal(.stat("AEDECOD", "Nausea", "C", "n"), 1)
  expect_equal(.stat("AEBODSYS", "Cardiac", "C", "n"), 1)
  expect_equal(.stat("AEDECOD", "AF", "C", "n"), 1)
})

test_that("build_ard: occurrence rejects a hierarchy of more than 2 levels", {
  dir <- withr::local_tempdir()
  con <- .occ_catalog(dir)
  withr::defer(engine_close(con))

  obj3 <- .occ_object(hierarchy = c("AEBODSYS", "AEBODSYS", "AEDECOD"))
  expect_error(build_ard(con, obj3), class = "arpillar_error_input")
  expect_error(build_ard(con, obj3), regexp = "3 or more hierarchy levels")
})

test_that("build_ard: occurrence requires a population dataset option", {
  dir <- withr::local_tempdir()
  con <- .occ_catalog(dir)
  withr::defer(engine_close(con))

  no_pop <- .occ_object()
  no_pop <- S7::set_props(no_pop, options = list())
  expect_error(build_ard(con, no_pop), class = "arpillar_error_input")
})

test_that("build_ard: reusing the event frame as its own denominator would be WRONG (guarded)", {
  # Regression guard for the central correctness bug: the population pull MUST
  # come from a separate, subject-level dataset, never the event frame itself.
  # This test asserts the CORRECT N (4, from ADSL) is what the engine produces
  # -- not the event-row-derived N (6, wrong) a naive same-frame denominator
  # would give.
  dir <- withr::local_tempdir()
  con <- .occ_catalog(dir)
  withr::defer(engine_close(con))

  d <- as.data.frame(build_ard(con, .occ_object()))
  n_a <- unique(unlist(
    d$stat[
      d$variable == "AEBODSYS" & d$group1_level == "A" & d$stat_name == "N"
    ]
  ))
  expect_equal(n_a, 4) # NOT 6 (the ADAE row count for arm A).
})

test_that("build_ard: occurrence supports a 1-level (PT-only) hierarchy", {
  dir <- withr::local_tempdir()
  con <- .occ_catalog(dir)
  withr::defer(engine_close(con))

  d <- as.data.frame(build_ard(con, .occ_object(hierarchy = "AEDECOD")))
  expect_true(all(d$variable[d$context == "hierarchical"] == "AEDECOD"))
  nausea_a <- unlist(d$stat[
    d$variable == "AEDECOD" &
      d$variable_level == "Nausea" &
      d$group1_level == "A" &
      d$stat_name == "n"
  ])
  expect_equal(nausea_a, 2)
})

test_that("render_display: occurrence emits SOC header rows + indented PT rows", {
  dir <- withr::local_tempdir()
  con <- .occ_catalog(dir)
  withr::defer(engine_close(con))

  obj <- .occ_object()
  ard <- build_ard(con, obj)
  disp <- render_display(ard, obj)

  expect_true("label" %in% names(disp))
  expect_setequal(setdiff(names(disp), "label"), c("A", "B", "C"))

  # SOC header rows are unindented; PT rows are indented with leading spaces.
  soc_row <- disp[trimws(disp$label) == "GI" & disp$label == "GI", ]
  expect_equal(nrow(soc_row), 1L)

  pt_row <- disp[grepl("Nausea", disp$label), ]
  expect_equal(nrow(pt_row), 1L)
  expect_true(startsWith(pt_row$label[[1L]], "  "))

  # The SOC "GI" header row's arm-A cell is the incidence "2 (50.0)".
  expect_equal(soc_row$A[[1L]], "2 (50.0)")
  # The PT "Nausea" row's arm-A cell.
  expect_equal(pt_row$A[[1L]], "2 (50.0)")
})

test_that("render_display: a PT row nests directly under its own SOC parent", {
  dir <- withr::local_tempdir()
  con <- .occ_catalog(dir)
  withr::defer(engine_close(con))

  obj <- .occ_object()
  disp <- render_display(build_ard(con, obj), obj)

  # Row order: SOC header immediately precedes its own PT children, no
  # interleaving across SOC blocks.
  labels <- trimws(disp$label)
  gi_idx <- which(labels == "GI" & disp$label == "GI")
  cardiac_idx <- which(labels == "Cardiac" & disp$label == "Cardiac")
  expect_length(gi_idx, 1L)
  expect_length(cardiac_idx, 1L)

  # Everything strictly between one SOC header and the next top-level SOC
  # header (or end of frame) is that SOC's own indented PT rows.
  soc_positions <- sort(c(gi_idx, cardiac_idx))
  block_end <- function(pos) {
    later <- soc_positions[soc_positions > pos]
    if (length(later)) min(later) - 1L else nrow(disp)
  }
  gi_children <- disp$label[(gi_idx + 1L):block_end(gi_idx)]
  expect_true(all(startsWith(gi_children, "  ")))
  expect_true(any(grepl("Nausea", gi_children)))
  expect_true(any(grepl("Vomiting", gi_children)))
  expect_false(any(grepl("AF", gi_children)))
})

test_that("render_display: 1-level (PT-only) hierarchy has no SOC header rows", {
  dir <- withr::local_tempdir()
  con <- .occ_catalog(dir)
  withr::defer(engine_close(con))

  obj <- .occ_object(hierarchy = "AEDECOD")
  disp <- render_display(build_ard(con, obj), obj)

  # Flat: every row is a PT row, all at the same (unindented) depth.
  expect_true(all(!startsWith(disp$label, "  ")))
  expect_setequal(disp$label, c("AF", "Nausea", "Vomiting"))
})

test_that("output_status ORACLE: ready predicts occurrence build_ard acceptance", {
  dir <- withr::local_tempdir()
  con <- .occ_catalog(dir)
  withr::defer(engine_close(con))

  ready <- .occ_object()
  expect_identical(output_status(ready), "ready")
  expect_no_error(build_ard(con, ready))

  draft_no_hier <- object(
    id = "occ2",
    type = "occurrence",
    dataset = "ADAE",
    options = list(population = "ADSL"),
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P")))
    )
  )
  expect_identical(output_status(draft_no_hier), "draft")
  expect_error(build_ard(con, draft_no_hier), class = "arpillar_error_input")
})
