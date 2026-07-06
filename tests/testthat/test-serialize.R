# Round-trip serialization: build a representative report, serialize it, read it
# back, and assert deep equality of every property -- including the named-vector
# @format names that the predecessor codec lost (the audit's format-name bug).

# A representative two-page report reused across the round-trip tests.
mk_report <- function() {
  # Page 1: a demographics output bound to ADSL.
  #   - treatment role: one category item (TRT01P)
  #   - summarize role: an ordered mix -- AGE (measure, carrying a named-vector
  #     format) then SEX (category). Order is meaningful and must survive.
  age <- data_item(
    name = "AGE",
    label = "Age (years)",
    role_type = "measure",
    format = list(decimals = c(mean = 1L, sd = 2L))
  )
  sex <- data_item(name = "SEX", label = "Sex", role_type = "category")
  trt <- data_item(name = "TRT01P", label = "Planned Treatment")

  demo <- object(
    id = "obj-demo",
    type = "demographics",
    title = "Table 14.1: Demographics",
    dataset = "ADSL",
    roles = list(
      role(slot = "treatment", items = list(trt)),
      role(slot = "summarize", items = list(age, sex))
    ),
    options = list(total = TRUE, big_n = c(placebo = 86L, drug = 84L)),
    footnotes = c("Percentages based on N.", "Age at baseline.")
  )

  # Page 2: a listing output bound to ADAE.
  lst <- object(
    id = "obj-lst",
    type = "listing",
    title = "Listing 16.2.1: Adverse Events",
    dataset = "ADAE",
    roles = list(
      role(
        slot = "columns",
        items = list(
          data_item(name = "USUBJID", label = "Subject"),
          data_item(name = "AEDECOD", label = "Preferred Term")
        )
      )
    )
  )

  report(
    id = "rep-1",
    name = "Study XYZ CSR outputs",
    pages = list(
      page(id = "pg-1", name = "Table 14.1", objects = list(demo)),
      page(id = "pg-2", name = "Listing 16.2.1", objects = list(lst))
    ),
    # `_meta` is the audit-trail slot at the top of `theme`; the spec
    # accepts any list here so we use it to prove named-vector round-
    # trip survival (the assertion below reads `theme$_meta$size`).
    theme = list(
      page = list(font_family = "mono", font_size = 9L),
      `_meta` = list(size = c(base = 9L, title = 11L))
    )
  )
}

test_that("report_to_json / report_from_json round-trips every property", {
  r <- mk_report()
  back <- report_from_json(report_to_json(r))

  # Deep structural equality of the whole tree.
  expect_identical(back, r)
})

test_that("named-vector @format names survive the round-trip (audit regression)", {
  r <- mk_report()
  back <- report_from_json(report_to_json(r))

  # AGE is the first item of the second role of the first page's first object.
  age_back <- back@pages[[1]]@objects[[1]]@roles[[2]]@items[[1]]
  fmt <- age_back@format$decimals

  expect_named(fmt, c("mean", "sd"))
  expect_identical(fmt, c(mean = 1L, sd = 2L))
})

test_that("named-vector @options and @theme names also survive", {
  r <- mk_report()
  back <- report_from_json(report_to_json(r))

  big_n <- back@pages[[1]]@objects[[1]]@options$big_n
  expect_named(big_n, c("placebo", "drug"))
  expect_identical(big_n, c(placebo = 86L, drug = 84L))

  size <- back@theme$`_meta`$size
  expect_named(size, c("base", "title"))
  expect_identical(size, c(base = 9L, title = 11L))
})

test_that("ordered role items keep their order", {
  r <- mk_report()
  back <- report_from_json(report_to_json(r))

  summarize_items <- back@pages[[1]]@objects[[1]]@roles[[2]]@items
  names <- vapply(summarize_items, function(i) i@name, character(1))
  expect_identical(names, c("AGE", "SEX"))
})

test_that("report_to_json writes to a file and returns the path invisibly", {
  r <- mk_report()
  f <- withr::local_tempfile(fileext = ".json")

  ret <- expect_invisible(report_to_json(r, path = f))
  expect_identical(ret, f)
  expect_true(file.exists(f))

  # The file reads back to the same report.
  expect_identical(report_from_json(f), r)
})

test_that("report_from_json rejects an unsupported schema_version", {
  r <- mk_report()
  js <- report_to_json(r)
  bumped <- sub(
    "\"schema_version\": 1",
    "\"schema_version\": 99",
    js,
    fixed = TRUE
  )

  expect_snapshot(report_from_json(bumped), error = TRUE)
  expect_error(
    report_from_json(bumped),
    class = "arpillar_error_serialize"
  )
})

test_that("report_to_json rejects a non-report input", {
  expect_snapshot(report_to_json(list(id = "nope")), error = TRUE)
  expect_error(
    report_to_json(list(id = "nope")),
    class = "arpillar_error_input"
  )
})

test_that("report_from_json rejects a non-scalar input", {
  expect_error(
    report_from_json(c("a", "b")),
    class = "arpillar_error_input"
  )
})

test_that("data_item@levels round-trips through JSON verbatim", {
  lv <- list(
    list(value = "M", display = "Male"),
    list(value = "U", expected = TRUE),
    list(value = "F", include = FALSE)
  )
  rep <- report(
    id = "r1",
    name = "R",
    pages = list(page(
      id = "p1",
      name = "P",
      objects = list(object(
        id = "o1",
        type = "summary",
        dataset = "ADSL",
        roles = list(role(
          slot = "summarize",
          items = list(data_item(name = "SEX", levels = lv))
        ))
      ))
    ))
  )
  back <- report_from_json(report_to_json(rep))
  expect_identical(
    back@pages[[1]]@objects[[1]]@roles[[1]]@items[[1]]@levels,
    lv
  )
})

test_that("a pre-levels (v1) document decodes to the empty levels list", {
  rep <- report(
    id = "r1",
    name = "R",
    pages = list(page(
      id = "p1",
      name = "P",
      objects = list(object(
        id = "o1",
        type = "summary",
        dataset = "ADSL",
        roles = list(role(
          slot = "summarize",
          items = list(data_item(name = "SEX"))
        ))
      ))
    ))
  )
  j <- report_to_json(rep)
  # Simulate a v1 writer: strip the levels field entirely.
  doc <- jsonlite::fromJSON(j, simplifyVector = FALSE)
  doc$pages[[1]]$objects[[1]]$roles[[1]]$items[[1]]$levels <- NULL
  j1 <- jsonlite::toJSON(doc, auto_unbox = TRUE, null = "null")
  back <- report_from_json(j1)
  expect_identical(
    back@pages[[1]]@objects[[1]]@roles[[1]]@items[[1]]@levels,
    list()
  )
})
