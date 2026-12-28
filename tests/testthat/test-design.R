test_that("weak designs are reported", {
  set.seed(5)
  s <- ps_sim(n = 40, solo_tasks = 0, regroup = FALSE, raters = 1)
  d <- ps_design(s$ind, s$prod, K, P)
  expect_match(d$warnings, "One project and no solo task", all = FALSE)
  expect_match(d$warnings, "one rater", all = FALSE)
  s <- ps_sim(n = 40, projects = 2, solo_tasks = 0, regroup = FALSE)
  expect_match(ps_design(s$ind, s$prod, K, P)$warnings, "no regrouping", all = FALSE)
  s <- ps_sim(n = 160)
  expect_length(ps_design(s$ind, s$prod, K, P)$warnings, 0)
  half <- as.integer(sub("s", "", s$ind$person)) <= 80
  s$ind$rater <- paste0(s$ind$rater, half)
  expect_equal(ps_design(s$ind, s$prod, K, P)$subsets, 2)
})

test_that("regrouping separates former partners", {
  s <- ps_sim(n = 40, projects = 2)
  expect_equal(ps_design(s$ind, s$prod, K, P)$regrouped, 40)
})

test_that("faulty input is refused", {
  s <- ps_sim(n = 16)
  expect_error(projspeak(rbind(s$ind, s$ind[1, ]), s$prod, K, P), "more than one record")
  expect_error(projspeak(s$ind[-1], s$prod, K, P), "no column")
  z <- s$prod; z$group[1] <- "other"
  expect_error(projspeak(s$ind, z, K, P), "No members")
})

test_that("missing criterion scores do not shift a record", {
  y <- outer(c(1, 2, 3, 4), c(-1, 0, 1), "+")
  y[2, 3] <- NA
  expect_equal(projSpeak:::collapse_scores(y)$y, 1:4, tolerance = 1e-6)
})

test_that("reliability rises with raters and solo tasks", {
  set.seed(6)
  s <- quick(n = 80)
  r <- ps_dstudy(s$fit, raters = c(1, 3), solo_tasks = 0:1, n_groups = 10)$reliability
  expect_true(r[2] > r[1] && r[3] > r[1] && r[4] > max(r[2:3]))
})

test_that("single ratings do not leave a flat likelihood", {
  set.seed(7)
  f <- suppressWarnings(projspeak(ind = (s <- ps_sim(n = 60, raters = 1))$ind, s$prod, K, P))
  expect_equal(coef(f)[["sd_occasion"]], 0)
  expect_true(is.finite(suppressWarnings(ps_test(f))$p))
})
