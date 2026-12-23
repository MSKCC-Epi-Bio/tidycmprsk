test_that("tbl_regression.tidycrr()", {
  expect_snapshot(
    crr(Surv(ttdeath, death_cr) ~ age + grade, trial) |>
      tbl_regression() |>
      as.data.frame()
  )
})

test_that("tbl_regression.tidycrr() preserves p-value digits", {
  old_digits <- options(digits = 7)
  on.exit(options(old_digits), add = TRUE)

  tbl <-
    crr(Surv(ttdeath, death_cr) ~ age + grade, trial) |>
    tbl_regression(pvalue_fun = gtsummary::label_style_pvalue(digits = 3))

  expect_equal(
    as.data.frame(tbl, col_labels = FALSE)$p.value,
    c("0.551", NA, NA, "0.868", "0.183")
  )
})

test_that("global_pvalue_fun.tidycrr()", {
  mod <- crr(Surv(ttdeath, death_cr) ~ age + grade, trial)
  expect_error(
    tbl <- mod |>
      tbl_regression() |>
      gtsummary::add_global_p(),
    NA
  )
  expect_snapshot(tbl |> as.data.frame(col_labels = FALSE))

  expect_equal(
    tbl$table_body$p.value[1:2],
    cardx::ard_aod_wald_test(mod) |>
      dplyr::filter(stat_name %in% "p.value") |>
      dplyr::pull(stat) |>
      unlist()
  )
})
