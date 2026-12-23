test_that("broom methods", {
  crr1 <- crr(Surv(ttdeath, death_cr) ~ age + grade, trial)

  expect_error(
    augment(crr1, times = c(10, 12)),
    NA
  )
  expect_error(
    glance(crr1),
    NA
  )
  expect_error(
    tidy(crr1),
    NA
  )
  expect_error(
    tidy(crr1, conf.int = TRUE),
    NA
  )
})

test_that("crr() and tidy.tidycrr() preserve full p-value precision", {
  old_digits <- options(digits = 7)
  on.exit(options(old_digits), add = TRUE)

  crr_default <- crr(Surv(ttdeath, death_cr) ~ age + grade, trial)
  expected_p <- 2 * stats::pnorm(abs(crr_default$tidy$statistic), lower.tail = FALSE)

  expect_equal(crr_default$tidy$p.value, expected_p)
  expect_equal(tidy(crr_default)$p.value, expected_p)
  expect_equal(tidy(crr_default, exponentiate = TRUE, conf.int = TRUE)$p.value, expected_p)
  expect_false(isTRUE(all.equal(crr_default$tidy$p.value, signif(expected_p, 2))))
})
