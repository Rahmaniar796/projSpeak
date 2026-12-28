par_names <- c("sd_theta", "sd_occasion", "sd_influence", "sd_quality",
               "lambda", "beta", "sd_rating", "sd_rating_prod")

# Mixed model equations for given parameters.
# Random effects are standardised: b = (theta, v, u).
equations <- function(par, d) {
  th <- par[1]; so2 <- par[2]^2; sv <- par[3]; su <- par[4]
  la <- par[5]; be <- par[6]; rI <- par[7]^2; rP <- par[8]^2
  BB <- d$I$BB / rI + d$P$BB / rP
  BF <- d$I$BF / rI + d$P$BF / rP
  FF <- d$I$FF / rI + d$P$FF / rP
  ldR <- d$nI * log(rI) + d$nP * log(rP)
  for (s in d$S) {
    w <- so2 / (rI * (rI + s$m * so2))
    if (w > 0) {
      BB <- BB - w * s$BB; BF <- BF - w * s$BF; FF <- FF - w * s$FF
    }
    ldR <- ldR + s$n * log1p(s$m * so2 / rI)
  }
  Ig <- Diagonal(d$ng); Ip <- Diagonal(d$np)
  Z0 <- sparseMatrix(i = integer(), j = integer(), dims = c(d$np, d$ng))
  T <- rbind(cbind(th * Ip, Z0, Z0),
             cbind((la * be * th) * d$M, sv * Ig, (la * su) * Ig),
             cbind((be * th) * d$M, 0 * Ig, su * Ig))
  A <- forceSymmetric(crossprod(T, BB %*% T) + Diagonal(d$np + 2 * d$ng))
  list(A = A, C = as.matrix(crossprod(T, BF)), FF = FF, ldR = ldR)
}

neg2reml <- function(par, d) {
  e <- equations(par, d)
  L <- Cholesky(e$A, LDL = FALSE, perm = TRUE)
  ldA <- 2 * as.numeric(determinant(L, logarithm = TRUE, sqrt = TRUE)$modulus)
  D <- e$FF - crossprod(e$C, as.matrix(solve(L, e$C, system = "A")))
  p <- ncol(D) - 1
  R <- tryCatch(chol((D + t(D)) / 2), error = function(z) NULL)
  if (is.null(R)) return(1e10)
  as.numeric(e$ldR + ldA + 2 * sum(log(diag(R)[seq_len(p)])) + R[p + 1, p + 1]^2 +
               (d$nI + d$nP - p) * log(2 * pi))
}

start_values <- function(p) {
  s <- max(sd(p$ci$y), 0.05); q <- max(sd(p$cp$y), 0.05)
  c(0.7 * s, 0.3 * s, 0.25 * s, 0.7 * q, 0.2, 0.5, 0.4 * s, 0.4 * q)
}

# Rough standard errors; dividing by them puts the parameters on a common scale.
par_scale <- function(s, d) {
  s <- pmax(s, 0.05); g <- sqrt(d$ng)
  c(s[1] / sqrt(d$np), s[2] / sqrt(length(d$nocc)), s[3] / g, s[4] / g,
    0.6 / g, 2.5 / g, s[7] / sqrt(d$nI), s[8] / sqrt(d$nP))
}

optimise <- function(d, start, fixed = NULL) {
  free <- setdiff(seq_along(start), fixed$index)
  full <- function(x) { z <- start; z[fixed$index] <- fixed$value; z[free] <- x; z }
  low <- c(0, 0, 0, 0, -10, -10, 1e-3, 1e-3)[free]
  up <- c(Inf, Inf, Inf, Inf, 10, 10, Inf, Inf)[free]
  sc <- par_scale(start, d)[free]
  best <- NULL
  starts <- list(start, start * c(1, 1, 1, 1, 0, 0, 1, 1) + c(0, 0, 0, 0, 0.8, 0, 0, 0))
  for (s in starts) {
    o <- nlminb(s[free] / sc, function(x) neg2reml(full(x * sc), d), lower = low / sc,
                upper = up / sc, control = list(rel.tol = 1e-9, iter.max = 300, eval.max = 600))
    if (is.null(best) || o$objective < best$objective) best <- o
    if (o$convergence == 0) break
  }
  list(par = setNames(full(best$par * sc), par_names), objective = best$objective,
       converged = best$convergence == 0, message = best$message, free = free)
}

# Central-difference Hessian for parameters away from the boundary.
par_se <- function(o, d) {
  p <- o$par
  use <- o$free[!(o$free <= 4 & p[o$free] < 0.02)]
  h <- pmax(abs(p), 0.1) * 1e-3
  f <- function(i, j, a, b) {
    z <- p; z[i] <- z[i] + a * h[i]; z[j] <- z[j] + b * h[j]; neg2reml(z, d)
  }
  H <- matrix(0, length(use), length(use))
  for (a in seq_along(use)) for (b in seq_len(a)) {
    i <- use[a]; j <- use[b]
    H[a, b] <- H[b, a] <- if (i == j) {
      (f(i, i, 1, 0) - 2 * o$objective + f(i, i, -1, 0)) / h[i]^2
    } else {
      (f(i, j, 1, 1) - f(i, j, 1, -1) - f(i, j, -1, 1) + f(i, j, -1, -1)) / (4 * h[i] * h[j])
    }
  }
  se <- setNames(rep(NA_real_, 8), par_names)
  V <- tryCatch(2 * solve(H), error = function(e) NULL)
  if (!is.null(V) && all(diag(V) > 0)) se[use] <- sqrt(diag(V))
  se
}

predict_effects <- function(par, d, p) {
  e <- equations(par, d)
  nf <- ncol(e$FF) - 1; f <- seq_len(nf); nb <- nrow(e$A)
  K <- rbind(cbind(as.matrix(e$A), e$C[, f, drop = FALSE]),
             cbind(t(e$C[, f, drop = FALSE]), e$FF[f, f, drop = FALSE]))
  V <- solve(K)
  s <- drop(V %*% c(e$C[, nf + 1], e$FF[f, nf + 1]))
  fx <- setNames(s[nb + f], colnames(e$FF)[f])
  Vf <- V[nb + f, nb + f, drop = FALSE]
  i <- seq_len(d$np); th <- par[["sd_theta"]]
  Lp <- matrix(0, d$np, nb + nf); Lp[cbind(i, i)] <- th
  scol <- grep("^ind\\.school:", names(fx))
  if (length(scol)) {
    Lp[, nb + scol] <- sum_code(p$school, "ind.school:")[, names(fx)[scol], drop = FALSE]
  }
  prof <- drop(Lp %*% s)
  se <- sqrt(rowSums((Lp %*% V) * Lp))
  pev <- th^2 * diag(V)[i]
  rel <- if (th > 1e-6) pmax(0, 1 - pev / th^2) else rep(0, d$np)
  # group rows
  la <- par[["lambda"]]; be <- par[["beta"]]
  g <- seq_len(d$ng); M <- as.matrix(d$M)
  Lu <- Lq <- Lw <- matrix(0, d$ng, nb + nf)
  Lu[cbind(g, d$np + d$ng + g)] <- par[["sd_quality"]]
  Lq <- Lu; Lq[, i] <- be * th * M
  Lw <- la * Lq; Lw[cbind(g, d$np + g)] <- par[["sd_influence"]]
  sefun <- function(L) sqrt(pmax(0, rowSums((L %*% V) * L)))
  list(prof = prof, se = se, rel = rel, fixed = fx, fixed_se = sqrt(diag(Vf)),
       quality = drop(Lq %*% s), quality_se = sefun(Lq), residual = drop(Lu %*% s),
       influence = drop(Lw %*% s), influence_se = sefun(Lw))
}

severity <- function(fx, se, x, part) {
  lev <- levels(factor(x))
  nm <- paste0(part, ".rater:", lev[-length(lev)])
  if (length(lev) < 2 || !all(nm %in% names(fx))) {
    return(data.frame(rater = lev, severity = NA_real_))
  }
  a <- -fx[nm]
  data.frame(rater = lev, severity = unname(c(a, -sum(a))))
}

projspeak <- function(ind, prod, ind_criteria, prod_criteria, school = NULL,
                      level = 0.95, se = TRUE) {
  p <- prepare(ind, prod, ind_criteria, prod_criteria, school)
  design <- design_check(p)
  for (w in design$warnings) warning(w, call. = FALSE)
  d <- build(p)
  st <- start_values(p); hold <- NULL
  if (max(d$nocc) < 2) {  # occasion effects are part of the rating error
    st[2] <- 0; hold <- list(index = 2, value = 0)
  }
  o <- optimise(d, st, hold)
  if (!o$converged) warning("The optimiser did not report convergence: ", o$message, call. = FALSE)
  e <- predict_effects(o$par, d, p)
  z <- qnorm(1 - (1 - level) / 2)
  mu <- e$fixed[["ind.(Intercept)"]]
  proj <- !is.na(p$icell)
  raw <- function(sel) {
    v <- tapply(p$ci$y[sel], factor(as.character(p$ind$person)[sel], levels = p$persons), mean)
    as.numeric(v)
  }
  persons <- data.frame(person = p$persons, raw_all = raw(rep(TRUE, length(proj))),
    raw_project = raw(proj), raw_solo = raw(!proj), proficiency = e$prof, se = e$se,
    lower = e$prof - z * e$se, upper = e$prof + z * e$se,
    fair_score = mu + e$prof, reliability = e$rel)
  if (!is.null(p$school)) persons <- cbind(persons[1], school = p$school, persons[-1])
  ix <- match(p$cells, p$members$cell)
  groups <- data.frame(group = p$members$group[ix], task = p$members$task[ix],
    size = as.integer(table(factor(p$members$cell, levels = p$cells))),
    raw_product = as.numeric(tapply(p$cp$y, factor(p$pcell, levels = p$cells), mean)),
    quality = e$quality, quality_se = e$quality_se, quality_residual = e$residual,
    influence = e$influence, influence_se = e$influence_se)
  structure(list(call = match.call(), par = o$par, par_se = if (se) par_se(o, d) else NULL,
    persons = persons, groups = groups,
    raters = list(individual = severity(e$fixed, e$fixed_se, p$ind$rater, "ind"),
                  product = severity(e$fixed, e$fixed_se, p$prod$rater, "prod")),
    fixed = data.frame(estimate = e$fixed, se = e$fixed_se),
    criteria = list(individual = p$ci$criteria, product = p$cp$criteria),
    s2_criterion = c(individual = p$ci$s2e, product = p$cp$s2e),
    k = c(individual = mean(p$ci$k), product = mean(p$cp$k)),
    n = c(persons = d$np, group_products = d$ng, ind_records = d$nI, prod_records = d$nP),
    neg2reml = o$objective, converged = o$converged, design = design, level = level,
    data = d, hold = hold), class = "projspeak")
}

ps_test <- function(object) {
  stopifnot(inherits(object, "projspeak"))
  s <- object$par; s[c("lambda", "sd_influence")] <- 0
  s["sd_theta"] <- max(s["sd_theta"], 0.05)
  if (is.null(object$hold)) s["sd_occasion"] <- max(s["sd_occasion"], 0.05)
  i <- c(object$hold$index, 3, 5)
  o <- optimise(object$data, unname(s), list(index = i, value = numeric(length(i))))
  x <- max(0, o$objective - object$neg2reml)
  data.frame(test = "no group influence (lambda = 0, sd_influence = 0)",
             chisq = x, df = "1:2",
             p = 0.5 * pchisq(x, 1, lower.tail = FALSE) + 0.5 * pchisq(x, 2, lower.tail = FALSE))
}
