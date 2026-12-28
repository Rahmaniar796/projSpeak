components <- function(edges) {
  # edges: two-column character matrix of a bipartite graph
  id <- unique(c(edges)); lab <- setNames(seq_along(id), id)
  repeat {
    m <- pmin(lab[edges[, 1]], lab[edges[, 2]])
    new <- tapply(c(m, m), c(edges), min)
    new <- setNames(as.integer(new), names(new))[id]
    if (all(new == lab)) break
    lab <- new
  }
  length(unique(lab))
}

design_check <- function(p) {
  solo <- is.na(p$icell); w <- character()
  persons <- as.character(p$ind$person)
  has_solo <- p$persons %in% persons[solo]
  m <- p$members
  co <- lapply(split(m$cell, as.character(m$person)), function(cc) {
    lapply(cc, function(z) sort(as.character(m$person[m$cell == z])))
  })
  regrouped <- vapply(co, function(z) length(unique(vapply(z, paste, "", collapse = "\r"))) > 1, NA)
  one_project <- all(table(as.character(m$person)) < 2)
  if (!any(solo) && one_project) {
    w <- c(w, paste("One project and no solo task: 'lambda', 'beta', and 'sd_influence' are not",
      "separately identified, and adjusted scores depend on random grouping. Add a solo task."))
  } else if (!any(solo) && !any(regrouped)) {
    w <- c(w, paste("No solo task and no regrouping: differences between groups in proficiency",
      "cannot be told apart from stable group influence except by assuming random grouping."))
  } else if (!any(solo)) {
    w <- c(w, "No solo task: separation relies only on regrouped students.")
  } else if (mean(has_solo) < 1) {
    w <- c(w, sprintf("%d of %d persons have no solo score.", sum(!has_solo), length(has_solo)))
  }
  reps_i <- table(paste(persons, p$ind$task)); reps_p <- table(p$pcell)
  if (max(reps_i) < 2) w <- c(w, "Each performance has one rater: occasion and rating error are confounded.")
  if (max(reps_p) < 2) w <- c(w, "Each product has one rater: product quality and rating error are confounded.")
  comp <- components(cbind(paste0("r:", p$ind$rater), paste0("p:", persons)))
  if (comp > 1) w <- c(w, sprintf("Raters and persons form %d disconnected subsets: severity is not comparable across them.", comp))
  if (length(p$cells) < 20) w <- c(w, sprintf("Only %d group products: group parameters will be imprecise.", length(p$cells)))
  structure(list(persons = length(p$persons), group_products = length(p$cells),
    raters = length(unique(c(as.character(p$ind$rater), as.character(p$prod$rater)))),
    ratings_per_performance = mean(reps_i), ratings_per_product = mean(reps_p),
    with_solo = sum(has_solo), regrouped = sum(regrouped), subsets = comp, warnings = w),
    class = "ps_design")
}

ps_design <- function(ind, prod, ind_criteria, prod_criteria, school = NULL) {
  design_check(prepare(ind, prod, ind_criteria, prod_criteria, school))
}

print.ps_design <- function(x, ...) {
  cat(sprintf("Persons: %d (%d with a solo task, %d regrouped)\n", x$persons, x$with_solo, x$regrouped))
  cat(sprintf("Group products: %d\nRaters: %d in %d connected subset(s)\n", x$group_products, x$raters, x$subsets))
  cat(sprintf("Ratings per performance: %.2f; per product: %.2f\n", x$ratings_per_performance, x$ratings_per_product))
  if (length(x$warnings)) cat(paste0("! ", x$warnings, "\n"), sep = "") else cat("No design problem found.\n")
  invisible(x)
}

ps_dstudy <- function(object, raters = 1:4, solo_tasks = 0:2, projects = 1,
                      group_size = 4, n_groups = 40, criteria = NULL, regroup = TRUE) {
  stopifnot(inherits(object, "projspeak"))
  grid <- expand.grid(raters = raters, solo_tasks = solo_tasks, projects = projects,
                      group_size = group_size)
  grid <- grid[grid$solo_tasks + grid$projects > 0 & grid$projects > 0, ]
  par <- object$par
  adj <- function(sd, s2e, k) {
    if (is.null(criteria) || is.na(s2e)) return(sd)
    sqrt(max(sd^2 - s2e / k, 0) + s2e / criteria)
  }
  par[["sd_rating"]] <- adj(par[["sd_rating"]], object$s2_criterion[["individual"]], object$k[["individual"]])
  par[["sd_rating_prod"]] <- adj(par[["sd_rating_prod"]], object$s2_criterion[["product"]], object$k[["product"]])
  grid$reliability <- grid$se <- NA_real_
  for (i in seq_len(nrow(grid))) {
    g <- grid[i, ]
    s <- sim_design(n_groups * g$group_size, g$group_size, g$projects, g$solo_tasks, g$raters, regroup)
    s$ind$c1 <- 0; s$prod$c1 <- 0
    p <- prepare(s$ind, s$prod, "c1", "c1", NULL)
    e <- predict_effects(par, build(p), p)
    grid$reliability[i] <- mean(e$rel); grid$se[i] <- mean(e$se)
  }
  rownames(grid) <- NULL
  grid[c("raters", "solo_tasks", "projects", "group_size", "se", "reliability")]
}
