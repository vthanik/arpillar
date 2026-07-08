# The reproducible-code emitter. The load-bearing test is REPRODUCIBILITY: an
# emitted script, sourced in a FRESH R process, must regenerate the exact same
# deliverable RTF -- byte-identical to a reference rendered in-session. That is
# the whole point of emit_code (the hardening report flagged the predecessor for
# emitting spec constructors, not a runnable analysis), so it is proven here, not
# asserted. The remaining tests pin the pretty-printer's contracts: every type
# parses, named vectors round-trip with names, a bad type aborts.

# A fixed 2-arm ADSL (mirrors the demographics golden fixture) so the emitted
# analysis has stable, hand-checkable values.
.emit_adsl <- function(dir) {
  df <- data.frame(
    USUBJID = sprintf("S%02d", 1:8),
    TRT01P = c("A", "B", "A", "B", "A", "B", "A", "B"),
    AGE = c(30, 40, 50, 60, 55, 33, 44, 51),
    SEX = c("M", "F", "M", "F", "F", "M", "M", "F"),
    stringsAsFactors = FALSE
  )
  pq <- file.path(dir, "adsl.parquet")
  nanoparquet::write_parquet(df, pq)
  pq
}

.emit_demo_object <- function() {
  object(
    id = "demo1",
    type = "summary",
    dataset = "ADSL",
    title = "Demographics and Baseline Characteristics",
    footnotes = "Safety Population.",
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(
          data_item(name = "AGE", label = "Age (years)", role_type = "measure"),
          data_item(name = "SEX", label = "Sex", role_type = "category")
        )
      )
    )
  )
}

# Run an emitted script in a FRESH R process. Prefer callr (a clean subprocess
# with the library path inherited); fall back to Rscript via system2 so the test
# still runs where callr is absent (callr is a Suggests, never a hard dep).
.run_fresh <- function(script_path) {
  if (requireNamespace("callr", quietly = TRUE)) {
    callr::rscript(script_path, show = FALSE)
    return(invisible())
  }
  rscript <- file.path(R.home("bin"), "Rscript")
  status <- system2(rscript, shQuote(script_path), stdout = TRUE, stderr = TRUE)
  st <- attr(status, "status")
  if (!is.null(st) && st != 0L) {
    stop("emitted script failed:\n", paste(status, collapse = "\n"))
  }
  invisible()
}

test_that("an emitted script regenerates the RTF byte-identically (fresh session)", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  pq <- .emit_adsl(dir)
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", pq)
  obj <- .emit_demo_object()

  # Reference: render in-session through the full seam.
  ref <- file.path(dir, "reference.rtf")
  render_rtf(build_ard(con, obj), obj, ref)

  # Emit the script, retarget its output into `dir` (the emitted default is a
  # bare "<id>.rtf" relative to the working directory), then run it standalone.
  out <- file.path(dir, "emitted.rtf")
  script <- emit_code(con, obj)
  script <- sub(
    '"demo1.rtf"',
    paste0('"', gsub("\\\\", "/", out), '"'),
    script,
    fixed = TRUE
  )
  script_path <- file.path(dir, "emit_demo.R")
  writeLines(script, script_path)

  .run_fresh(script_path)

  expect_true(file.exists(out))
  # Byte-identity via md5 AND a raw compare -- the deliverable is reproduced.
  expect_identical(
    unname(tools::md5sum(out)),
    unname(tools::md5sum(ref))
  )
  expect_identical(
    readBin(out, "raw", file.info(out)$size),
    readBin(ref, "raw", file.info(ref)$size)
  )
})

test_that("emit_code returns a parseable character(1) for every object type", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))

  # A table dataset and a figure dataset.
  adsl <- .emit_adsl(dir)
  register_dataset(con, "ADSL", adsl)

  advs <- data.frame(
    AVISIT = rep(c("W1", "W2", "W4"), 4),
    TRT01P = rep(c("D", "P"), 6),
    AVAL = as.double(1:12),
    stringsAsFactors = FALSE
  )
  advs_pq <- file.path(dir, "advs.parquet")
  nanoparquet::write_parquet(advs, advs_pq)
  register_dataset(con, "ADVS", advs_pq)

  adtte <- data.frame(
    TRT01P = rep(c("D", "P"), 6),
    AVAL = as.double(1:12),
    CNSR = rep(0:1, 6),
    stringsAsFactors = FALSE
  )
  adtte_pq <- file.path(dir, "adtte.parquet")
  nanoparquet::write_parquet(adtte, adtte_pq)
  register_dataset(con, "ADTTE", adtte_pq)

  fig_roles <- list(
    role(slot = "x", items = list(data_item(name = "AVISIT"))),
    role(
      slot = "y",
      items = list(data_item(name = "AVAL", role_type = "measure"))
    ),
    role(slot = "group", items = list(data_item(name = "TRT01P")))
  )
  km_roles <- list(
    role(
      slot = "time",
      items = list(data_item(name = "AVAL", role_type = "measure"))
    ),
    role(slot = "censor", items = list(data_item(name = "CNSR"))),
    role(slot = "group", items = list(data_item(name = "TRT01P")))
  )

  objs <- list(
    summary = .emit_demo_object(),
    line = object(
      id = "gl",
      type = "line",
      dataset = "ADVS",
      roles = fig_roles
    ),
    box = object(id = "gb", type = "box", dataset = "ADVS", roles = fig_roles),
    km = object(id = "gk", type = "km", dataset = "ADTTE", roles = km_roles)
  )

  for (nm in names(objs)) {
    script <- emit_code(con, objs[[nm]])
    expect_type(script, "character")
    expect_length(script, 1L)
    # parse() aborts on malformed code; success proves the script is valid R.
    expect_error(parse(text = script), NA)
  }

  # The two render legs are dispatched correctly by type.
  tbl <- emit_code(con, objs$summary)
  expect_match(tbl, "build_ard(con, obj)", fixed = TRUE)
  expect_match(tbl, "render_rtf(ard, obj,", fixed = TRUE)

  fig <- emit_code(con, objs$line)
  expect_match(fig, "render_ggplot(con, obj)", fixed = TRUE)
  expect_match(fig, "render_figure_rtf(con, obj,", fixed = TRUE)
})

test_that("emit_code registers BOTH datasets for an occurrence object", {
  # An occurrence object needs its event-level `dataset` AND its subject-level
  # `options$population` registered in the emitted script -- the population
  # dataset is NOT reachable via `object@dataset` alone (the two-dataset
  # architecture; see fct_render_ard.R's .resolve_pop_dataset()). A script missing
  # either registration would fail at build_ard() in a fresh session.
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", .emit_adsl(dir))

  adae <- data.frame(
    USUBJID = c("S01", "S03"),
    TRT01P = c("A", "A"),
    AEBODSYS = c("GI", "GI"),
    AEDECOD = c("Nausea", "Nausea"),
    stringsAsFactors = FALSE
  )
  adae_pq <- file.path(dir, "adae.parquet")
  nanoparquet::write_parquet(adae, adae_pq)
  register_dataset(con, "ADAE", adae_pq)

  occ <- object(
    id = "occ1",
    type = "occurrence",
    dataset = "ADAE",
    options = list(population = "ADSL"),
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
  script <- emit_code(con, occ)
  expect_error(parse(text = script), NA)
  expect_match(script, 'register_dataset(con, "ADAE",', fixed = TRUE)
  expect_match(script, 'register_dataset(con, "ADSL",', fixed = TRUE)
  expect_match(script, "build_ard(con, obj)", fixed = TRUE)
  expect_match(script, "render_rtf(ard, obj,", fixed = TRUE)
})

test_that("an emitted occurrence script regenerates the RTF byte-identically (fresh session)", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", .emit_adsl(dir))

  adae <- data.frame(
    USUBJID = c("S01", "S03", "S05"),
    TRT01P = c("A", "A", "B"),
    AEBODSYS = c("GI", "GI", "Cardiac"),
    AEDECOD = c("Nausea", "Vomiting", "AF"),
    stringsAsFactors = FALSE
  )
  adae_pq <- file.path(dir, "adae.parquet")
  nanoparquet::write_parquet(adae, adae_pq)
  register_dataset(con, "ADAE", adae_pq)

  occ <- object(
    id = "occ1",
    type = "occurrence",
    dataset = "ADAE",
    options = list(population = "ADSL"),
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

  ref <- file.path(dir, "reference.rtf")
  render_rtf(build_ard(con, occ), occ, ref)

  out <- file.path(dir, "emitted.rtf")
  script <- emit_code(con, occ)
  script <- sub(
    '"occ1.rtf"',
    paste0('"', gsub("\\\\", "/", out), '"'),
    script,
    fixed = TRUE
  )
  script_path <- file.path(dir, "emit_occ.R")
  writeLines(script, script_path)

  .run_fresh(script_path)

  expect_true(file.exists(out))
  expect_identical(
    readBin(out, "raw", file.info(out)$size),
    readBin(ref, "raw", file.info(ref)$size)
  )
})

test_that("emit_code writes to a path and returns it invisibly", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", .emit_adsl(dir))
  obj <- .emit_demo_object()

  f <- file.path(dir, "script.R")
  res <- withVisible(emit_code(con, obj, path = f))
  expect_false(res$visible)
  expect_identical(res$value, f)
  expect_true(file.exists(f))
  # The written file is the same runnable script and parses.
  expect_error(parse(f), NA)
})

test_that("a named numeric option round-trips with names preserved", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", .emit_adsl(dir))

  obj <- object(
    id = "dec",
    type = "summary",
    dataset = "ADSL",
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(data_item(name = "AGE", role_type = "measure"))
      )
    ),
    options = list(decimals = c(mean = 1, sd = 2))
  )
  script <- emit_code(con, obj)

  # The names survive -- not a bare deparse dump.
  expect_match(script, "c(mean = 1", fixed = TRUE)

  # And sourcing the emitted object reconstructs the named vector exactly:
  # pull the `obj <- object(...)` expression out of the parse tree and evaluate
  # only its right-hand side (no DB legs run).
  exprs <- parse(text = script)
  obj_expr <- Filter(
    function(e) {
      is.call(e) &&
        identical(e[[1L]], as.name("<-")) &&
        identical(e[[2L]], as.name("obj"))
    },
    as.list(exprs)
  )[[1L]]
  obj2 <- eval(obj_expr[[3L]], envir = getNamespace("arpillar"))
  expect_identical(obj2@options$decimals, c(mean = 1, sd = 2))
})

test_that("an integer option emits with an L suffix", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", .emit_adsl(dir))

  obj <- object(
    id = "topn",
    type = "summary",
    dataset = "ADSL",
    roles = list(
      role(
        slot = "summarize",
        items = list(data_item(name = "AGE", role_type = "measure"))
      )
    ),
    options = list(top_n = 5L, counts = c(a = 1L, b = 2L))
  )
  script <- emit_code(con, obj)
  expect_match(script, "top_n = 5L", fixed = TRUE)
  expect_match(script, "c(a = 1L, b = 2L)", fixed = TRUE)
})

test_that("emit_code aborts on an unsupported object type", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", .emit_adsl(dir))

  bad <- object(id = "b", type = "waterfall", dataset = "ADSL")
  expect_error(
    emit_code(con, bad),
    class = "arpillar_error_input"
  )
})

test_that("emit_code rejects a non-object and a non-catalog", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", .emit_adsl(dir))

  expect_error(
    emit_code(con, "not an object"),
    class = "arpillar_error_input"
  )
  expect_error(
    emit_code("not a catalog", .emit_demo_object()),
    class = "arpillar_error_input"
  )
})

# ---- emit_report_code -----------------------------------------------------

test_that("emit_report_code emits one shared open/close over all outputs", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", .emit_adsl(dir))

  obj1 <- .emit_demo_object()
  obj2 <- object(
    id = "demo2",
    type = "summary",
    dataset = "ADSL",
    title = "Second Table",
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(data_item(name = "AGE", role_type = "measure"))
      )
    )
  )
  rep <- report(
    id = "r1",
    name = "Study Report",
    pages = list(
      page(id = "p1", name = "Tables", objects = list(obj1, obj2))
    )
  )

  script <- emit_report_code(con, rep)
  expect_type(script, "character")
  expect_length(script, 1L)
  expect_error(parse(text = script), NA)

  # Exactly one open, one close, one registration (dataset shared across both).
  expect_identical(
    lengths(regmatches(
      script,
      gregexpr("engine_open()", script, fixed = TRUE)
    ))[[1L]],
    1L
  )
  expect_identical(
    lengths(regmatches(
      script,
      gregexpr("engine_close(con)", script, fixed = TRUE)
    ))[[1L]],
    1L
  )
  expect_identical(
    lengths(regmatches(
      script,
      gregexpr("register_dataset(con,", script, fixed = TRUE)
    ))[[1L]],
    1L
  )

  # Both outputs get a titled section.
  expect_match(script, "Output: demo1", fixed = TRUE)
  expect_match(script, "Output: demo2", fixed = TRUE)
})

test_that("emit_report_code regenerates both outputs in a fresh session", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", .emit_adsl(dir))

  obj1 <- .emit_demo_object()
  obj2 <- object(
    id = "demo2",
    type = "summary",
    dataset = "ADSL",
    title = "Second Table",
    roles = list(
      role(slot = "treatment", items = list(data_item(name = "TRT01P"))),
      role(
        slot = "summarize",
        items = list(data_item(name = "SEX", role_type = "category"))
      )
    )
  )
  rep <- report(
    id = "r1",
    pages = list(page(id = "p1", objects = list(obj1, obj2)))
  )

  # References, in-session.
  ref1 <- file.path(dir, "ref_demo1.rtf")
  ref2 <- file.path(dir, "ref_demo2.rtf")
  render_rtf(build_ard(con, obj1), obj1, ref1)
  render_rtf(build_ard(con, obj2), obj2, ref2)

  # Retarget both emitted outputs into `dir`, run the whole report script once.
  out1 <- file.path(dir, "demo1.rtf")
  out2 <- file.path(dir, "demo2.rtf")
  script <- emit_report_code(con, rep)
  script_path <- file.path(dir, "report.R")
  # The emitted outputs land as "demo1.rtf"/"demo2.rtf" in the script's working
  # directory; run the script FROM `dir` so they land alongside the references.
  writeLines(script, script_path)
  if (requireNamespace("callr", quietly = TRUE)) {
    callr::rscript(script_path, wd = dir, show = FALSE)
  } else {
    rscript <- file.path(R.home("bin"), "Rscript")
    withr::with_dir(
      dir,
      system2(rscript, shQuote(script_path), stdout = FALSE, stderr = FALSE)
    )
  }

  expect_true(file.exists(out1))
  expect_true(file.exists(out2))
  expect_identical(
    readBin(out1, "raw", file.info(out1)$size),
    readBin(ref1, "raw", file.info(ref1)$size)
  )
  expect_identical(
    readBin(out2, "raw", file.info(out2)$size),
    readBin(ref2, "raw", file.info(ref2)$size)
  )
})

test_that("emit_report_code aborts on an empty report", {
  con <- engine_open()
  withr::defer(engine_close(con))
  rep <- report(id = "empty")
  expect_error(
    emit_report_code(con, rep),
    class = "arpillar_error_input"
  )
})

# ---- theme-aware emit (Phase 2) -------------------------------------------

test_that("emit_code with an empty theme is byte-identical to the legacy script", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", .emit_adsl(dir))
  obj <- .emit_demo_object()

  # The default and an explicit empty theme produce the same themeless script.
  expect_identical(emit_code(con, obj), emit_code(con, obj, theme = list()))
  script <- emit_code(con, obj)
  expect_false(grepl("theme <- ", script, fixed = TRUE))
  expect_match(script, "build_ard(con, obj)", fixed = TRUE)
})

test_that("emit_code with a theme emits a shared theme block and threads it", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", .emit_adsl(dir))
  obj <- .emit_demo_object()
  theme <- list(
    populations = list(
      safety = list(label = "Safety", dataset = "ADSL", filter = 'SAFFL == "Y"')
    )
  )

  script <- emit_code(con, obj, theme = theme)
  expect_error(parse(text = script), NA)
  expect_match(script, "theme <- list(", fixed = TRUE)
  expect_match(script, "build_ard(con, obj, theme = theme)", fixed = TRUE)
  expect_match(
    script,
    'render_rtf(ard, obj, "demo1.rtf", theme = theme)',
    fixed = TRUE
  )
})

test_that("emit_code registers the analysis set's dataset, not the raw set id", {
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))
  register_dataset(con, "ADSL", .emit_adsl(dir))
  adae <- data.frame(
    USUBJID = c("S01", "S02"),
    TRT01P = c("A", "B"),
    AEBODSYS = c("GI", "GI"),
    AEDECOD = c("Nausea", "Nausea"),
    stringsAsFactors = FALSE
  )
  adae_pq <- file.path(dir, "adae.parquet")
  nanoparquet::write_parquet(adae, adae_pq)
  register_dataset(con, "ADAE", adae_pq)

  occ <- object(
    id = "occ1",
    type = "occurrence",
    dataset = "ADAE",
    options = list(population = "safety"),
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
  theme <- list(
    populations = list(
      safety = list(label = "Safety", dataset = "ADSL", filter = 'SAFFL == "Y"')
    )
  )

  script <- emit_code(con, occ, theme = theme)
  # The denominator is registered under its dataset ("ADSL"), NOT the set id.
  expect_match(script, 'register_dataset(con, "ADSL",', fixed = TRUE)
  expect_false(grepl('register_dataset(con, "safety"', script, fixed = TRUE))
})

test_that("an emitted THEMED occurrence script reproduces the filtered RTF (fresh session)", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  con <- engine_open()
  withr::defer(engine_close(con))

  adsl <- data.frame(
    USUBJID = c("S01", "S02", "S03", "S04"),
    TRT01P = c("A", "A", "A", "B"),
    SAFFL = c("Y", "Y", "N", "Y"),
    stringsAsFactors = FALSE
  )
  adsl_pq <- file.path(dir, "adsl.parquet")
  nanoparquet::write_parquet(adsl, adsl_pq)
  register_dataset(con, "ADSL", adsl_pq)

  adae <- data.frame(
    USUBJID = c("S01", "S02", "S03"),
    TRT01P = c("A", "A", "A"),
    SAFFL = c("Y", "Y", "N"),
    AEBODSYS = c("GI", "GI", "GI"),
    AEDECOD = c("Nausea", "Nausea", "Nausea"),
    stringsAsFactors = FALSE
  )
  adae_pq <- file.path(dir, "adae.parquet")
  nanoparquet::write_parquet(adae, adae_pq)
  register_dataset(con, "ADAE", adae_pq)

  occ <- object(
    id = "occ1",
    type = "occurrence",
    dataset = "ADAE",
    options = list(population = "safety"),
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
  theme <- list(
    populations = list(
      safety = list(
        label = "Safety Analysis Set",
        dataset = "ADSL",
        filter = 'SAFFL == "Y"'
      )
    )
  )

  # Reference: the FILTERED render through the full seam, with the theme.
  ref <- file.path(dir, "reference.rtf")
  render_rtf(build_ard(con, occ, theme), occ, ref, theme)

  out <- file.path(dir, "emitted.rtf")
  script <- emit_code(con, occ, theme = theme)
  script <- sub(
    '"occ1.rtf"',
    paste0('"', gsub("\\\\", "/", out), '"'),
    script,
    fixed = TRUE
  )
  script_path <- file.path(dir, "emit_themed.R")
  writeLines(script, script_path)
  .run_fresh(script_path)

  expect_true(file.exists(out))
  expect_identical(
    readBin(out, "raw", file.info(out)$size),
    readBin(ref, "raw", file.info(ref)$size)
  )
})
