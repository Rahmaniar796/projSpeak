# Balanced rating design. Regrouping rotates the k-th member of each group by
# (project - 1) * (k - 1) groups, so former partners are separated.
sim_design <- function(n, size, projects, solo, raters, regroup, order = seq_len(n)) {
  G <- n %/% size; n <- G * size
  id <- sprintf("s%04d", order[seq_len(n)])
  pos <- rep(seq_len(size), G); g0 <- rep(seq_len(G), each = size)
  R <- sprintf("r%d", seq_len(raters))
  ind <- prod <- NULL
  for (t in seq_len(projects)) {
    g <- if (regroup) (g0 - 1 + (t - 1) * (pos - 1)) %% G + 1 else g0
    lab <- if (regroup) sprintf("p%d-g%03d", t, g) else sprintf("g%03d", g)
    ind <- rbind(ind, data.frame(person = rep(id, raters), group = rep(lab, raters),
      task = paste0("project", t), rater = rep(R, each = n)))
    ug <- unique(lab)
    prod <- rbind(prod, data.frame(group = rep(ug, raters), task = paste0("project", t),
      rater = rep(R, each = length(ug))))
  }
  for (t in seq_len(solo)) {
    ind <- rbind(ind, data.frame(person = rep(id, raters), group = NA_character_,
      task = paste0("solo", t), rater = rep(R, each = n)))
  }
  list(ind = ind, prod = prod)
}

ps_sim <- function(n = 160, group_size = 4, projects = 1, solo_tasks = 1, raters = 3,
                   regroup = TRUE, sd_theta = 0.6, sd_occasion = 0.25, sd_influence = 0.2,
                   sd_quality = 0.5, lambda = 0.4, beta = 0.6, sd_severity = 0.25,
                   sd_halo = 0.3, sd_criterion = 0.5, n_criteria = c(5, 4), mean = 3,
                   sorting = 0, scale = NULL, missing = 0) {
  n <- (n %/% group_size) * group_size
  if (n < 2 * group_size) stop("At least two groups are needed.", call. = FALSE)
  theta <- rnorm(n, 0, sd_theta)
  # sorting = 0: random groups; sorting = 1: groups formed strictly by proficiency
  ord <- if (sorting > 0 && sd_theta > 0) {
    order(sorting * theta / sd_theta + sqrt(1 - sorting^2) * rnorm(n))
  } else seq_len(n)
  names(theta) <- sprintf("s%04d", seq_len(n))
  s <- sim_design(n, group_size, projects, solo_tasks, raters, regroup, ord)
  ind <- s$ind; prod <- s$prod
  cell <- paste(ind$group, ind$task); mem <- unique(ind[!is.na(ind$group), 1:3])
  mbar <- tapply(theta[mem$person], paste(mem$group, mem$task), base::mean)
  Q <- beta * mbar + rnorm(length(mbar), 0, sd_quality)
  W <- lambda * Q + rnorm(length(mbar), 0, sd_influence)
  R <- sprintf("r%d", seq_len(raters))
  center <- function(x) x - base::mean(x)
  sevI <- setNames(center(rnorm(raters, 0, sd_severity)), R)
  sevP <- setNames(center(rnorm(raters, 0, sd_severity)), R)
  occ <- paste(ind$person, ind$task); uo <- unique(occ)
  o <- setNames(rnorm(length(uo), 0, sd_occasion), uo)
  w <- ifelse(is.na(ind$group), 0, W[cell])
  score <- function(eta, k, prefix) {
    cr <- center(seq(-0.2, 0.2, length.out = k))
    y <- outer(eta + rnorm(length(eta), 0, sd_halo), cr, "+") +
      matrix(rnorm(length(eta) * k, 0, sd_criterion), length(eta))
    if (!is.null(scale)) y <- pmin(pmax(round(y), scale[1]), scale[2])
    if (missing > 0) y[matrix(runif(length(y)) < missing, nrow(y))] <- NA
    colnames(y) <- paste0(prefix, seq_len(k)); y
  }
  ind <- cbind(ind, score(mean + theta[ind$person] + w + o[occ] - sevI[ind$rater], n_criteria[1], "K"))
  prod <- cbind(prod, score(mean + Q[paste(prod$group, prod$task)] - sevP[prod$rater], n_criteria[2], "P"))
  rownames(ind) <- rownames(prod) <- NULL
  list(ind = ind, prod = prod, truth = list(theta = theta, quality = Q, influence = W,
       severity = sevI, severity_prod = sevP))
}
