test_that("templates() lists the v1 registry keyed by id", {
  tp <- templates()
  expect_named(
    tp,
    c("demographics", "crosstab", "mean_line", "box", "km", "occurrence")
  )
  for (t in tp) {
    expect_true(all(
      c(
        "id",
        "label",
        "kind",
        "type",
        "description",
        "slots",
        "title",
        "footnotes"
      ) %in%
        names(t)
    ))
    expect_true(t$kind %in% c("table", "figure"))
    for (s in t$slots) {
      expect_true(all(
        c("slot", "label", "accepts", "min", "max") %in% names(s)
      ))
    }
  }
})

test_that("template slot names match what the render legs extract", {
  # Grounded: summary/crosstab want treatment+summarize; line/box x/y/group;
  # km time/censor/group. The registry MUST use those exact slot strings.
  expect_setequal(
    vapply(template("demographics")$slots, `[[`, "", "slot"),
    c("treatment", "summarize")
  )
  expect_setequal(
    vapply(template("mean_line")$slots, `[[`, "", "slot"),
    c("x", "y", "group")
  )
  expect_setequal(
    vapply(template("km")$slots, `[[`, "", "slot"),
    c("time", "censor", "group")
  )
  expect_setequal(
    vapply(template("occurrence")$slots, `[[`, "", "slot"),
    c("treatment", "hierarchy")
  )
})

test_that("template() aborts on an unknown id", {
  expect_error(template("nope"), class = "arpillar_error_input")
})

test_that("option_schema covers exactly the engine-consumed keys", {
  expect_setequal(option_schema("summary")$key, "decimals")
  expect_setequal(
    option_schema("line")$key,
    c(
      "error_type",
      "ci_level",
      "legend_position",
      "palette",
      "x_order",
      "x_label",
      "y_label"
    )
  )
  expect_setequal(
    option_schema("box")$key,
    c(
      "mean_diamond",
      "legend_position",
      "palette",
      "x_order",
      "x_label",
      "y_label"
    )
  )
  expect_setequal(
    option_schema("km")$key,
    c(
      "event_value",
      "ci",
      "risk_table",
      "censor_marks",
      "legend_position",
      "palette",
      "x_label",
      "y_label",
      "time_breaks"
    )
  )
  expect_setequal(
    option_schema("occurrence")$key,
    c("population", "hier_sort")
  )
  expect_error(option_schema("waterfall"), class = "arpillar_error_input")
})

test_that("every schema default matches the engine default", {
  line <- option_schema("line")
  d <- function(df, k) df$default[[match(k, df$key)]]
  expect_identical(d(line, "error_type"), "ci")
  expect_identical(d(line, "ci_level"), 0.95)
  expect_identical(d(line, "legend_position"), "bottom")
  expect_identical(d(line, "palette"), "Set2")
  km <- option_schema("km")
  expect_identical(d(km, "event_value"), 0)
  expect_identical(d(km, "risk_table"), TRUE)
  expect_identical(d(km, "censor_marks"), TRUE)
  expect_identical(d(km, "ci"), FALSE)
  box <- option_schema("box")
  expect_identical(d(box, "mean_diamond"), FALSE)
  expect_identical(d(box, "legend_position"), "bottom")
  expect_identical(d(box, "palette"), "Set2")
  expect_identical(d(option_schema("summary"), "decimals"), 1L)
  expect_identical(d(option_schema("crosstab"), "decimals"), 1L)
  expect_identical(d(option_schema("occurrence"), "hier_sort"), "freq")
})
