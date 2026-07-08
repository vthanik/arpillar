# The filter-expression compiler: a study-config STRING (e.g. an analysis
# set's `SAFFL == "Y"`) -> the structured list(column, op, value) predicates
# `.filter_one()` already consumes. Parses via `str2lang` and walks the AST
# (no eval -- injection-safe), so quoting/whitespace/precedence come free.

test_that(".compile_filter compiles a single equality predicate", {
  expect_identical(
    arpillar:::.compile_filter('SAFFL == "Y"'),
    list(list(column = "SAFFL", op = "==", value = "Y"))
  )
})

test_that(".compile_filter handles every comparison operator", {
  expect_identical(
    arpillar:::.compile_filter('AEREL != "RELATED"'),
    list(list(column = "AEREL", op = "!=", value = "RELATED"))
  )
  # Numeric literals stay numeric (so `.filter_one` quotes them as numbers).
  expect_identical(
    arpillar:::.compile_filter("AGE >= 18"),
    list(list(column = "AGE", op = ">=", value = 18))
  )
  expect_identical(
    arpillar:::.compile_filter("AGE > 5"),
    list(list(column = "AGE", op = ">", value = 5))
  )
  expect_identical(
    arpillar:::.compile_filter("AVAL < 100"),
    list(list(column = "AVAL", op = "<", value = 100))
  )
  expect_identical(
    arpillar:::.compile_filter("BMI <= 30"),
    list(list(column = "BMI", op = "<=", value = 30))
  )
})

test_that(".compile_filter compiles %in% with a c(...) value set", {
  expect_identical(
    arpillar:::.compile_filter('ARM %in% c("A", "B")'),
    list(list(column = "ARM", op = "%in%", value = c("A", "B")))
  )
})

test_that(".compile_filter splits an & conjunction into ANDed predicates", {
  expect_identical(
    arpillar:::.compile_filter('SAFFL == "Y" & FASFL == "N"'),
    list(
      list(column = "SAFFL", op = "==", value = "Y"),
      list(column = "FASFL", op = "==", value = "N")
    )
  )
  # Three-way conjunction, mixed literal types.
  expect_identical(
    arpillar:::.compile_filter('SAFFL == "Y" & AGE >= 18 & ARM != "SCRNFAIL"'),
    list(
      list(column = "SAFFL", op = "==", value = "Y"),
      list(column = "AGE", op = ">=", value = 18),
      list(column = "ARM", op = "!=", value = "SCRNFAIL")
    )
  )
})

test_that(".compile_filter sees through parentheses", {
  expect_identical(
    arpillar:::.compile_filter('(SAFFL == "Y")'),
    list(list(column = "SAFFL", op = "==", value = "Y"))
  )
  expect_identical(
    arpillar:::.compile_filter('(SAFFL == "Y") & (FASFL == "N")'),
    list(
      list(column = "SAFFL", op = "==", value = "Y"),
      list(column = "FASFL", op = "==", value = "N")
    )
  )
})

test_that(".compile_filter treats empty / blank / NULL / NA as no filter", {
  expect_identical(arpillar:::.compile_filter(""), list())
  expect_identical(arpillar:::.compile_filter("   "), list())
  expect_identical(arpillar:::.compile_filter(NULL), list())
  expect_identical(arpillar:::.compile_filter(NA_character_), list())
})

test_that(".compile_filter output feeds .filter_one unchanged (round-trip)", {
  # The whole point: what the compiler emits is exactly what the WHERE
  # compiler eats. Pin the seam end to end against DuckDB's quoting.
  con <- engine_open()
  withr::defer(engine_close(con))
  dbcon <- con@con
  preds <- arpillar:::.compile_filter('SAFFL == "Y" & AGE >= 18')
  known <- c("SAFFL", "AGE")
  clause <- arpillar:::.filter_sql(preds, known, dbcon)
  expect_match(clause, "SAFFL", fixed = TRUE)
  expect_match(clause, "AGE", fixed = TRUE)
  expect_match(clause, " AND ", fixed = TRUE)
})

test_that(".compile_filter rejects an unsupported operator", {
  # `|` (OR) is not in the supported vocabulary.
  expect_error(
    arpillar:::.compile_filter('SAFFL == "Y" | FASFL == "Y"'),
    class = "arpillar_error_input"
  )
  # `=` (assignment) is the classic typo for `==`.
  expect_error(
    arpillar:::.compile_filter('SAFFL = "Y"'),
    class = "arpillar_error_input"
  )
})

test_that(".compile_filter rejects a non-literal right-hand side", {
  # Column-to-column comparison has no structured predicate form.
  expect_error(
    arpillar:::.compile_filter("AGE > BASE"),
    class = "arpillar_error_input"
  )
})

test_that(".compile_filter rejects a malformed expression", {
  expect_error(
    arpillar:::.compile_filter("this is not R"),
    class = "arpillar_error_input"
  )
  # A bare predicate-less term is not a filter.
  expect_error(
    arpillar:::.compile_filter("SAFFL"),
    class = "arpillar_error_input"
  )
})
