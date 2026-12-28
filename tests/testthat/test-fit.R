# Direct REML from the full marginal covariance matrix.
direct <- function(par, p, d) {
  q <- as.list(par); M <- as.matrix(d$M)
  ZI <- diag(d$np)[match(p$ind$person, p$persons), ]
  GI <- diag(d$ng)[match(p$icell, p$cells), ]; GI[is.na(GI)] <- 0
  ZP <- diag(d$ng)[match(p$pcell, p$cells), ]
  L1 <- rbind(ZI + q$lambda * q$beta * GI %*% M, q$beta * ZP %*% M)
  L2 <- rbind(q$lambda * GI, ZP); L3 <- rbind(GI, 0 * ZP)
  V <- q$sd_theta^2 * tcrossprod(L1) + q$sd_quality^2 * tcrossprod(L2) + q$sd_influence^2 * tcrossprod(L3)
  i <- seq_len(d$nI); o <- paste(p$ind$person, p$ind$task)
  V[i, i] <- V[i, i] + q$sd_occasion^2 * outer(o, o, "==")
  diag(V) <- diag(V) + rep(c(q$sd_rating, q$sd_rating_prod)^2, c(d$nI, d$nP))
  X <- as.matrix(Matrix::bdiag(d$XI, d$XP)); y <- c(p$ci$y, p$cp$y)
  Vi <- solve(V); XVX <- t(X) %*% Vi %*% X
  b <- solve(XVX, t(X) %*% Vi %*% y); r <- y - X %*% b
  C <- cbind(q$sd_theta^2 * diag(d$np)) %*% t(L1)
  list(m2l = as.numeric(determinant(V)$modulus + determinant(XVX)$modulus +
         t(r) %*% Vi %*% r + (length(y) - ncol(X)) * log(2 * pi)),
       theta = drop(C %*% Vi %*% r))
}

test_that("likelihood and predictions match direct computation", {
  set.seed(11)
  s <- ps_sim(n = 24, projects = 2, raters = 2, missing = 0.05)
  s$ind <- s$ind[-c(3, 40, 77), ]
  p <- projSpeak:::prepare(s$ind, s$prod, K, P, NULL); d <- projSpeak:::build(p)
  par <- c(sd_theta = .6, sd_occasion = .3, sd_influence = .2, sd_quality = .5,
           lambda = .5, beta = .7, sd_rating = .4, sd_rating_prod = .35)
  x <- direct(par, p, d)
  expect_equal(projSpeak:::neg2reml(par, d), x$m2l, tolerance = 1e-8)
  expect_equal(projSpeak:::predict_effects(par, d, p)$prof, x$theta, tolerance = 1e-7,
               ignore_attr = TRUE)
})

test_that("parameters are recovered in a large sample", {
  set.seed(2)
  s <- quick(n = 400, projects = 2)
  e <- coef(s$fit)
  expect_true(s$fit$converged)
  expect_equal(e[["lambda"]], 0.4, tolerance = 0.35)
  expect_equal(e[["sd_theta"]], 0.6, tolerance = 0.15)
  expect_equal(e[["sd_quality"]], 0.5, tolerance = 0.25)
  th <- s$truth$theta[s$fit$persons$person]
  expect_gt(cor(th, s$fit$persons$proficiency), cor(th, s$fit$persons$raw_all))
  sv <- s$fit$raters$individual
  expect_equal(sv$severity, unname(s$truth$severity[sv$rater]), tolerance = 0.25)
})

test_that("school means enter the reported proficiency", {
  set.seed(3)
  s <- ps_sim(n = 80)
  num <- as.integer(sub("s", "", s$ind$person))
  s$ind$school <- ifelse(num <= 40, "A", "B")
  s$ind[K] <- s$ind[K] + ifelse(s$ind$school == "A", 1, 0)
  f <- projspeak(s$ind, s$prod, K, P, school = "school", se = FALSE)
  m <- tapply(f$persons$proficiency, f$persons$school, mean)
  expect_equal(unname(m["A"] - m["B"]), 1, tolerance = 0.5)
})

test_that("group influence is tested in the right direction", {
  set.seed(4)
  a <- quick(n = 80); b <- quick(n = 80, lambda = 0, sd_influence = 0)
  expect_lt(ps_test(a$fit)$p, 0.05)
  expect_gt(ps_test(b$fit)$p, 0.01)
})
