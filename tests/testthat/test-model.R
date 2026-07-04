# Validator tests for the S7 document model. Each class rejects a malformed
# property with a classed `arpillar_error_input` condition.

test_that("data_item accepts the three valid role_types", {
  expect_no_error(data_item(name = "AGE", role_type = "measure"))
  expect_no_error(data_item(name = "SEX", role_type = "category"))
  expect_no_error(data_item(name = "RFSTDTC", role_type = "date"))
})

test_that("data_item rejects an invalid role_type", {
  expect_snapshot(
    data_item(name = "AGE", role_type = "continuous"),
    error = TRUE
  )
  expect_error(
    data_item(name = "AGE", role_type = "continuous"),
    class = "arpillar_error_input"
  )
})

test_that("data_item rejects a missing (zero-length) name", {
  expect_error(
    data_item(role_type = "measure"),
    class = "arpillar_error_input"
  )
})

test_that("role rejects a non-data_item item", {
  expect_snapshot(
    role(
      slot = "summarize",
      items = list(data_item(name = "AGE"), "not-an-item")
    ),
    error = TRUE
  )
  expect_error(
    role(slot = "summarize", items = list("not-an-item")),
    class = "arpillar_error_input"
  )
})

test_that("object rejects a non-role in roles", {
  expect_error(
    object(id = "o1", type = "demographics", roles = list("not-a-role")),
    class = "arpillar_error_input"
  )
})

test_that("page rejects a non-object in objects", {
  expect_snapshot(
    page(id = "p1", objects = list("not-an-object")),
    error = TRUE
  )
  expect_error(
    page(id = "p1", objects = list("not-an-object")),
    class = "arpillar_error_input"
  )
})

test_that("report rejects a non-page in pages", {
  expect_error(
    report(id = "r1", pages = list("not-a-page")),
    class = "arpillar_error_input"
  )
})

test_that("object requires a scalar id and type", {
  expect_error(object(type = "demographics"), class = "arpillar_error_input")
  expect_error(object(id = "o1"), class = "arpillar_error_input")
})

test_that("a fully nested report builds without error", {
  expect_no_error(
    report(
      id = "r1",
      pages = list(
        page(
          id = "p1",
          objects = list(
            object(
              id = "o1",
              type = "demographics",
              dataset = "ADSL",
              roles = list(
                role(
                  slot = "summarize",
                  items = list(
                    data_item(name = "AGE", role_type = "measure")
                  )
                )
              )
            )
          )
        )
      )
    )
  )
})

test_that("data_item@levels validates its entry shape", {
  # A well-formed entry set constructs.
  it <- data_item(
    name = "SEX",
    levels = list(list(value = "M", display = "Male", include = TRUE))
  )
  expect_length(it@levels, 1L)
  # A value-less entry aborts with the classed input error.
  expect_error(
    data_item(name = "SEX", levels = list(list(display = "x"))),
    class = "arpillar_error_input"
  )
  expect_snapshot(
    error = TRUE,
    data_item(name = "SEX", levels = list(list(display = "x")))
  )
})
