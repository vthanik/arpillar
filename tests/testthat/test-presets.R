test_that("presets() returns a starter library of 15-20 named configs", {
  ps <- presets()
  expect_true(length(ps) >= 15L && length(ps) <= 20L)
  expect_true(!is.null(names(ps)))
  expect_false(anyDuplicated(names(ps)) > 0)
  for (p in ps) {
    expect_true(all(
      c(
        "id",
        "label",
        "domain",
        "generator",
        "roles",
        "options",
        "filters",
        "title",
        "footnotes"
      ) %in%
        names(p)
    ))
  }
})

test_that("a preset's id equals its registry key", {
  ps <- presets()
  for (nm in names(ps)) {
    expect_identical(ps[[nm]]$id, nm)
  }
})

test_that("every preset's domain is in the known set", {
  known <- c("Safety", "Efficacy", "PK", "General")
  for (p in presets()) {
    expect_true(
      p$domain %in% known,
      info = sprintf("preset %s has domain %s", p$id, p$domain)
    )
  }
})

test_that("every preset's generator is a real generators() id", {
  gen_ids <- names(generators())
  for (p in presets()) {
    expect_true(
      p$generator %in% gen_ids,
      info = sprintf(
        "preset %s references unknown generator %s",
        p$id,
        p$generator
      )
    )
  }
})

test_that("every preset's prefilled roles are a subset of its generator's slots", {
  for (p in presets()) {
    g <- generator(p$generator)
    slot_names <- vapply(g$slots, `[[`, "", "slot")
    role_names <- names(p$roles)
    expect_true(
      all(role_names %in% slot_names),
      info = sprintf(
        "preset %s fills role(s) %s not in generator %s slots %s",
        p$id,
        paste(setdiff(role_names, slot_names), collapse = ","),
        p$generator,
        paste(slot_names, collapse = ",")
      )
    )
  }
})

test_that("every preset's options carry number and number_label", {
  for (p in presets()) {
    expect_true(
      is.character(p$options$number) && nzchar(p$options$number),
      info = sprintf("preset %s missing options$number", p$id)
    )
    expect_true(
      p$options$number_label %in% c("Table", "Figure", "Listing"),
      info = sprintf("preset %s bad options$number_label", p$id)
    )
  }
})

test_that("table-kind presets use Table/Listing number_label, figure-kind use Figure", {
  for (p in presets()) {
    g <- generator(p$generator)
    if (identical(g$kind, "figure")) {
      expect_identical(
        p$options$number_label,
        "Figure",
        info = sprintf("figure preset %s should be numbered as a Figure", p$id)
      )
    } else {
      expect_true(
        p$options$number_label %in% c("Table", "Listing"),
        info = sprintf("table preset %s should be numbered as a Table", p$id)
      )
    }
  }
})

test_that("occurrence presets set population, hierarchy, and treatment", {
  occ <- Filter(function(p) identical(p$generator, "occurrence"), presets())
  expect_true(length(occ) >= 1L)
  for (p in occ) {
    expect_true(
      is.character(p$options$population) && nzchar(p$options$population),
      info = sprintf("occurrence preset %s missing options$population", p$id)
    )
    expect_true(
      is.character(p$roles$hierarchy) && length(p$roles$hierarchy) >= 1L,
      info = sprintf("occurrence preset %s missing roles$hierarchy", p$id)
    )
    expect_identical(
      p$roles$treatment,
      "TRT01P",
      info = sprintf(
        "occurrence preset %s should default treatment=TRT01P",
        p$id
      )
    )
  }
})

test_that("preset() aborts on an unknown id", {
  expect_error(preset("nope"), class = "arpillar_error_input")
})

test_that("preset() fetches a single entry matching its presets() twin", {
  ps <- presets()
  first_id <- names(ps)[[1]]
  expect_identical(preset(first_id), ps[[first_id]])
})

test_that("presets span multiple domains and generators", {
  ps <- presets()
  domains <- vapply(ps, `[[`, "", "domain")
  gens <- vapply(ps, `[[`, "", "generator")
  expect_true(length(unique(domains)) >= 2L)
  expect_true(length(unique(gens)) >= 4L)
})

test_that("every preset number is a plausible ICH E3-style dotted id", {
  for (p in presets()) {
    expect_match(
      p$options$number,
      "^[0-9]+(\\.[0-9]+)+$",
      info = sprintf(
        "preset %s has malformed number %s",
        p$id,
        p$options$number
      )
    )
  }
})

test_that("every preset filter op is one the render leg's .filter_one recognizes", {
  # Regression: a filter op the switch in .filter_one() does not recognize
  # compiles to "" and is silently dropped (drop-tolerant by design), so a
  # preset with a typo'd op (e.g. "=" instead of "==") looks fine but never
  # actually scopes the population. Pin the exact op vocabulary here.
  known_ops <- c("==", "!=", ">", "<", ">=", "<=", "%in%", "is.na", "not.na")
  for (p in presets()) {
    for (f in p$filters) {
      expect_true(
        f$op %in% known_ops,
        info = sprintf(
          "preset %s has filter on %s with unrecognized op %s",
          p$id,
          f$column,
          f$op
        )
      )
    }
  }
})

test_that("named presets exist for the required domain coverage", {
  ps <- presets()
  ids <- names(ps)
  expect_true("demographics" %in% ids)
  expect_true(any(grepl("^ae_", ids)) || any(grepl("occurrence", ids)))
  expect_true(any(vapply(ps, function(p) identical(p$generator, "km"), TRUE)))
  expect_true(any(vapply(ps, function(p) identical(p$generator, "line"), TRUE)))
  expect_true(any(vapply(ps, function(p) identical(p$generator, "box"), TRUE)))
  expect_true(any(vapply(
    ps,
    function(p) identical(p$generator, "crosstab"),
    TRUE
  )))
})
