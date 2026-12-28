test_that("the empty template is recognised", {
  skip_if_not_installed("readxl")
  f <- system.file("extdata", "template.xlsx", package = "projSpeak")
  expect_error(ps_read_template(f), "no individual or group scores")
})

test_that("a filled template is read", {
  skip_if_not_installed("readxl")
  f <- test_path("filled.xlsx")
  z <- ps_read_template(f)
  expect_equal(z$ind_criteria, K)
  expect_equal(z$prod_criteria, P)
  expect_equal(nrow(z$ind), 96 * 2)
  expect_equal(sum(is.na(z$ind$group)), 96)
  fit <- projspeak(z$ind, z$prod, z$ind_criteria, z$prod_criteria, school = "school", se = FALSE)
  expect_equal(nrow(fit$persons), 48)
})
