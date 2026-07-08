# Adversarial gate for `.validate_theme()`. Before Stage 0 the validator
# was defined but never called -- schema drift shipped silently. These
# tests pin the contract: an unknown theme block or key aborts with
# `arpillar_error_input`, and the extended spec (treatment / paths /
# preferences / footnotes / data blocks) round-trips clean.

test_that("unknown theme block is rejected at report() construction", {
  expect_error(
    report(id = "r", theme = list(unknown_block = list())),
    class = "arpillar_error_input"
  )
})

test_that("unknown key inside a known theme block is rejected", {
  expect_error(
    report(id = "r", theme = list(study = list(unknown_key = "x"))),
    class = "arpillar_error_input"
  )
})

test_that("valid extended theme constructs without error", {
  expect_no_error(
    report(
      id = "r",
      theme = list(
        study = list(sponsor = "Pfizer", protocol = "PA-101"),
        treatment = list(
          trtvar = "TRT01P",
          arms = list(list(level_n = 1L, label = "Placebo"))
        ),
        paths = list(programs_dir = "programs", output_rtf_dir = "output"),
        preferences = list(numbering_scheme = "ich"),
        footnotes = list(SAFPOP = "Safety Population.")
      )
    )
  )
})

test_that("default_population at TOP level is accepted (populations selector)", {
  expect_no_error(
    report(
      id = "r",
      theme = list(
        default_population = "safety",
        populations = list(safety = list(label = "Safety Population"))
      )
    )
  )
})

test_that("empty theme constructs (byte-golden invariant precondition)", {
  ok <- report(id = "r")
  expect_length(ok@theme, 0L)
})

test_that("decimals_by is accepted as a free-shaped register (Setup writes it)", {
  # arframe's Setup "decimals by variable" table writes theme$decimals_by; the
  # validator must accept it (a free-shaped register like populations/footnotes)
  # or every dec_add commit aborts inside set_props.
  expect_no_error(
    report(
      id = "r",
      theme = list(
        decimals_by = list(list(names = c("P|WEIGHTBL"), dp = 1L, by = "param"))
      )
    )
  )
})
