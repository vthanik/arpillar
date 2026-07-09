# resolve_population(): the single precedence mechanism for the population
# binding. `options$population` (per-output override) wins, else
# `theme$default_population` (study default); the id is looked up in
# `theme$populations` for its {label, dataset, filter}. An id absent from the
# register is a LEGACY LITERAL dataset name (old reports set population="ADSL")
# -- resolved as "no set filter, denominator dataset = that value".

.pop_theme <- function() {
  list(
    default_population = "safety",
    populations = list(
      safety = list(
        label = "Safety Analysis Set",
        dataset = "ADSL",
        filter = 'SAFFL == "Y"'
      ),
      efficacy = list(
        label = "Full Analysis Set",
        dataset = "ADSL",
        filter = 'FASFL == "Y"'
      )
    )
  )
}

.pop_obj <- function(population = NULL) {
  opts <- list()
  if (!is.null(population)) {
    opts$population <- population
  }
  object(id = "o", type = "summary", dataset = "ADSL", options = opts)
}

test_that("resolve_population resolves a per-output set id to its full record", {
  res <- resolve_population(.pop_obj("efficacy"), .pop_theme())
  expect_identical(res$id, "efficacy")
  expect_identical(res$label, "Full Analysis Set")
  expect_identical(res$dataset, "ADSL")
  expect_identical(
    res$filter,
    list(list(column = "FASFL", op = "==", value = "Y"))
  )
})

test_that("resolve_population falls back to theme$default_population", {
  # No per-output binding -> the study default set applies.
  res <- resolve_population(.pop_obj(), .pop_theme())
  expect_identical(res$id, "safety")
  expect_identical(res$label, "Safety Analysis Set")
  expect_identical(
    res$filter,
    list(list(column = "SAFFL", op = "==", value = "Y"))
  )
})

test_that("resolve_population lets the per-output override win over the default", {
  res <- resolve_population(.pop_obj("efficacy"), .pop_theme())
  expect_identical(res$id, "efficacy")
})

test_that("resolve_population treats an unknown id as a legacy literal dataset", {
  # population="ADSL" with no populations$ADSL in the theme: the pre-analysis-
  # set behaviour -- denominator dataset = "ADSL", NO set filter.
  res <- resolve_population(.pop_obj("ADSL"), .pop_theme())
  expect_identical(res$id, "ADSL")
  expect_identical(res$dataset, "ADSL")
  expect_identical(res$filter, list())
  expect_true(is.na(res$label))
})

test_that("resolve_population on an empty theme is inert (golden-safe)", {
  # The load-bearing invariant: empty theme + legacy literal -> literal
  # dataset, no filter -> build_ard renders byte-identically to before.
  res <- resolve_population(.pop_obj("ADSL"), list())
  expect_identical(res$dataset, "ADSL")
  expect_identical(res$filter, list())

  # No binding at all + empty theme -> nothing resolves.
  none <- resolve_population(.pop_obj(), list())
  expect_true(is.na(none$id))
  expect_null(none$dataset)
  expect_identical(none$filter, list())
})

test_that("resolve_population surfaces the analysis set's estimand basis", {
  theme <- list(
    populations = list(
      saf = list(label = "Safety", dataset = "ADSL", basis = "actual"),
      eff = list(label = "Efficacy", dataset = "ADSL", basis = "planned"),
      pk = list(label = "PK", dataset = "ADPC") # no basis declared
    )
  )
  expect_identical(resolve_population(.pop_obj("saf"), theme)$basis, "actual")
  expect_identical(resolve_population(.pop_obj("eff"), theme)$basis, "planned")
  expect_true(is.na(resolve_population(.pop_obj("pk"), theme)$basis))
  # Legacy literal + no binding both carry NA basis (no set to read it from).
  expect_true(is.na(resolve_population(.pop_obj("ADSL"), theme)$basis))
  expect_true(is.na(resolve_population(.pop_obj(), list())$basis))
})

test_that("resolve_population tolerates a set with no filter", {
  theme <- list(
    populations = list(
      pk = list(label = "PK Set", dataset = "ADPC")
    )
  )
  res <- resolve_population(.pop_obj("pk"), theme)
  expect_identical(res$dataset, "ADPC")
  expect_identical(res$filter, list())
  expect_identical(res$label, "PK Set")
})
