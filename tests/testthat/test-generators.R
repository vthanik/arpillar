test_that("generators() lists exactly the 6 engine types, keyed by type", {
  gs <- generators()
  expect_named(
    gs,
    c("summary", "crosstab", "occurrence", "km", "line", "box")
  )
  for (g in gs) {
    expect_true(all(
      c(
        "id",
        "label",
        "kind",
        "description",
        "slots"
      ) %in%
        names(g)
    ))
    expect_true(g$kind %in% c("table", "figure"))
    for (s in g$slots) {
      expect_true(all(
        c("slot", "label", "accepts", "min", "max") %in% names(s)
      ))
    }
  }
})

test_that("a generator's id equals its registry key (the engine type)", {
  gs <- generators()
  for (nm in names(gs)) {
    expect_identical(gs[[nm]]$id, nm)
  }
})

test_that("generator slot names match what the render legs extract", {
  # Grounded: summary/crosstab want treatment+summarize; line/box x/y/group;
  # km time/censor/group; occurrence treatment+hierarchy. The registry MUST
  # use those exact slot strings -- they are the render contract.
  expect_setequal(
    vapply(generator("summary")$slots, `[[`, "", "slot"),
    c("treatment", "summarize", "by")
  )
  expect_setequal(
    vapply(generator("crosstab")$slots, `[[`, "", "slot"),
    c("treatment", "summarize", "by")
  )
  expect_setequal(
    vapply(generator("line")$slots, `[[`, "", "slot"),
    c("x", "y", "group")
  )
  expect_setequal(
    vapply(generator("box")$slots, `[[`, "", "slot"),
    c("x", "y", "group")
  )
  expect_setequal(
    vapply(generator("km")$slots, `[[`, "", "slot"),
    c("time", "censor", "group")
  )
  expect_setequal(
    vapply(generator("occurrence")$slots, `[[`, "", "slot"),
    c("treatment", "hierarchy")
  )
})

test_that("occurrence's hierarchy slot accepts category, min 1 max Inf", {
  hier <- generator("occurrence")$slots[[
    which(
      vapply(generator("occurrence")$slots, `[[`, "", "slot") == "hierarchy"
    )
  ]]
  expect_identical(hier$accepts, "category")
  expect_identical(hier$min, 1L)
  expect_true(is.infinite(hier$max))
})

test_that("summary's slots match the former demographics entry", {
  # summary REPURPOSES the old demographics generator's slots verbatim:
  # treatment (category) + summarize (measure/category, 1..Inf).
  s <- generator("summary")
  treat <- s$slots[[which(vapply(s$slots, `[[`, "", "slot") == "treatment")]]
  summ <- s$slots[[which(vapply(s$slots, `[[`, "", "slot") == "summarize")]]
  expect_identical(treat$accepts, "category")
  expect_setequal(summ$accepts, c("measure", "category"))
  expect_identical(summ$min, 1L)
  expect_true(is.infinite(summ$max))
})

test_that("line's slots match the former mean_line entry", {
  # line REPURPOSES the old mean_line generator's slots verbatim.
  l <- generator("line")
  x <- l$slots[[which(vapply(l$slots, `[[`, "", "slot") == "x")]]
  y <- l$slots[[which(vapply(l$slots, `[[`, "", "slot") == "y")]]
  g <- l$slots[[which(vapply(l$slots, `[[`, "", "slot") == "group")]]
  expect_setequal(x$accepts, c("category", "date"))
  expect_identical(y$accepts, "measure")
  expect_identical(g$accepts, "category")
})

test_that("generator() aborts on an unknown id", {
  expect_error(generator("nope"), class = "arpillar_error_input")
})

test_that("generators() has no leftover preset-flavored ids", {
  # The old registry mixed engine types (crosstab/km/box/occurrence) with
  # preset-flavored names (demographics/mean_line). generators() must be
  # ALL engine types now -- no demographics, no mean_line key.
  expect_false("demographics" %in% names(generators()))
  expect_false("mean_line" %in% names(generators()))
})

test_that("option_schema still covers exactly the engine-consumed keys", {
  expect_setequal(
    option_schema("summary")$key,
    c("decimals", "stats", "arm_mode", "stat_layout")
  )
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
    c("population", "hier_sort", "overall_row", "overall_label", "arm_mode")
  )
  expect_setequal(option_schema("crosstab")$key, c("decimals", "arm_mode"))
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
  # The estimand toggle defaults to "auto" (defer to the population basis).
  expect_identical(d(option_schema("summary"), "arm_mode"), "auto")
  expect_identical(d(option_schema("occurrence"), "arm_mode"), "auto")
})
