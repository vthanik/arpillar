# layout_schema(): the universal layout / page-chrome knob registry every
# TABLE render leg consumes and an Options pane builds its layout sections
# from. The geometry defaults are PINNED to the 'tabular' factory preset --
# if either side moves, an object with no layout options would stop
# rendering byte-identically to the pre-layout engine.

test_that("layout_schema returns the option-schema frame shape", {
  ls <- layout_schema()
  expect_s3_class(ls, "data.frame")
  expect_named(ls, c("key", "label", "kind", "default", "choices"))
  expect_identical(
    ls$key,
    c(
      "titles",
      "header_n",
      "total",
      "orientation",
      "paper",
      "margins",
      "font_family",
      "font_size",
      "width_mode",
      "pagehead",
      "pagefoot",
      "spans",
      "group_skip",
      "stub_label",
      "page_by",
      "page_n",
      "page_banner",
      "panels"
    )
  )
  expect_in(
    ls$kind,
    c(
      "int",
      "choice",
      "flag",
      "text",
      "levels",
      "numvec",
      "lines",
      "band",
      "spans"
    )
  )
})

test_that("geometry defaults mirror the 'tabular' factory preset", {
  ls <- layout_schema()
  d <- function(key) ls$default[[match(key, ls$key)]]
  p <- tabular:::preset_spec()
  expect_identical(d("orientation"), p@orientation)
  expect_identical(d("paper"), p@paper_size)
  expect_identical(d("font_family"), p@font_family)
  expect_identical(as.numeric(d("font_size")), as.numeric(p@font_size))
  expect_identical(d("width_mode"), p@width_mode)
})

test_that("layout_schema snapshot pins the full registry", {
  expect_snapshot({
    ls <- layout_schema()
    data.frame(key = ls$key, label = ls$label, kind = ls$kind)
  })
})
