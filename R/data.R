# Collapse criterion-level scores to one value per rating record.
# Criterion main effects are removed first, so records with a missing
# criterion remain comparable.
collapse_scores <- function(y) {
  y <- as.matrix(y)
  storage.mode(y) <- "double"
  k <- rowSums(!is.na(y))
  if (any(k == 0L)) stop("Every rating record needs at least one score.", call. = FALSE)
  ce <- colMeans(y, na.rm = TRUE)
  ce <- ce - mean(ce)
  for (it in 1:50) {
    rec <- rowMeans(sweep(y, 2, ce), na.rm = TRUE)
    new <- colMeans(y - rec, na.rm = TRUE)
    new <- new - mean(new)
    if (max(abs(new - ce)) < 1e-10) break
    ce <- new
  }
  rec <- rowMeans(sweep(y, 2, ce), na.rm = TRUE)
  res <- sweep(y, 2, ce) - rec
  df <- sum(k) - length(rec) - (ncol(y) - 1)
  list(y = rec, k = k, criteria = ce,
       s2e = if (df > 0) sum(res^2, na.rm = TRUE) / df else NA_real_)
}

need_cols <- function(d, cols, what) {
  miss <- setdiff(cols, names(d))
  if (length(miss)) {
    stop(what, " has no column: ", paste(miss, collapse = ", "), call. = FALSE)
  }
}

drop_empty <- function(d, criteria) d[rowSums(!is.na(d[criteria])) > 0, , drop = FALSE]

prepare <- function(ind, prod, ind_criteria, prod_criteria, school) {
  ind <- as.data.frame(ind); prod <- as.data.frame(prod)
  need_cols(ind, c("person", "group", "task", "rater", ind_criteria, school), "'ind'")
  need_cols(prod, c("group", "task", "rater", prod_criteria), "'prod'")
  members <- unique(ind[!is.na(ind$group), c("person", "group", "task")])
  ind <- drop_empty(ind, ind_criteria); prod <- drop_empty(prod, prod_criteria)
  if (!nrow(ind) || !nrow(prod)) stop("'ind' and 'prod' must both contain scores.", call. = FALSE)
  for (v in c("person", "task", "rater")) {
    if (anyNA(ind[[v]])) stop("'ind$", v, "' has missing values.", call. = FALSE)
  }
  for (v in c("group", "task", "rater")) {
    if (anyNA(prod[[v]])) stop("'prod$", v, "' has missing values.", call. = FALSE)
  }
  if (anyDuplicated(ind[c("person", "task", "rater")])) {
    stop("'ind' has more than one record for the same person, task, and rater.", call. = FALSE)
  }
  if (anyDuplicated(prod[c("group", "task", "rater")])) {
    stop("'prod' has more than one record for the same group, task, and rater.", call. = FALSE)
  }
  if (anyDuplicated(members[c("person", "task")])) {
    stop("A person belongs to two groups in the same task.", call. = FALSE)
  }
  members$cell <- paste(members$group, members$task, sep = " | ")
  pcell <- paste(prod$group, prod$task, sep = " | ")
  lost <- setdiff(pcell, members$cell)
  if (length(lost)) {
    stop("No members in 'ind' for product: ", paste(utils::head(lost, 5), collapse = "; "), call. = FALSE)
  }
  persons <- sort(unique(as.character(ind$person)))
  members <- members[as.character(members$person) %in% persons, ]
  cells <- sort(unique(members$cell))
  sch <- NULL
  if (!is.null(school)) {
    m <- unique(data.frame(p = as.character(ind$person), s = as.character(ind[[school]])))
    if (anyNA(m$s) || anyDuplicated(m$p)) stop("Each person needs exactly one school.", call. = FALSE)
    sch <- factor(m$s[match(persons, m$p)])
    if (nlevels(sch) < 2) sch <- NULL
  }
  list(ind = ind, prod = prod, members = members, persons = persons, cells = cells,
       school = sch, ci = collapse_scores(ind[ind_criteria]),
       cp = collapse_scores(prod[prod_criteria]),
       icell = ifelse(is.na(ind$group), NA, paste(ind$group, ind$task, sep = " | ")),
       pcell = pcell)
}

sum_code <- function(x, prefix) {
  x <- factor(x)
  if (nlevels(x) < 2) return(NULL)
  m <- contr.sum(nlevels(x))[as.integer(x), , drop = FALSE]
  colnames(m) <- paste0(prefix, levels(x)[-nlevels(x)])
  rownames(m) <- NULL
  m
}

keep_rank <- function(X) {
  q <- qr(X)
  X[, sort(q$pivot[seq_len(q$rank)]), drop = FALSE]
}

# Cross-products that are sufficient for the likelihood.
build <- function(p) {
  np <- length(p$persons); ng <- length(p$cells)
  ip <- match(as.character(p$ind$person), p$persons)
  ig <- match(p$icell, p$cells)
  pg <- match(p$pcell, p$cells)
  XI <- cbind(`(Intercept)` = rep(1, nrow(p$ind)), sum_code(p$ind$task, "task:"),
              sum_code(p$ind$rater, "rater:"))
  if (!is.null(p$school)) XI <- cbind(XI, sum_code(p$school, "school:")[ip, , drop = FALSE])
  XP <- cbind(`(Intercept)` = rep(1, nrow(p$prod)), sum_code(p$prod$task, "task:"),
              sum_code(p$prod$rater, "rater:"))
  if (!is.null(p$school)) {
    fm <- p$members[match(p$pcell, p$members$cell), "person"]
    XP <- cbind(XP, sum_code(p$school, "school:")[match(as.character(fm), p$persons), , drop = FALSE])
  }
  XI <- keep_rank(XI); XP <- keep_rank(XP)
  colnames(XI) <- paste0("ind.", colnames(XI)); colnames(XP) <- paste0("prod.", colnames(XP))
  nI <- nrow(XI); nP <- nrow(XP)
  onehot <- function(j, nc) {
    ok <- !is.na(j)
    sparseMatrix(i = which(ok), j = j[ok], x = 1, dims = c(length(j), nc))
  }
  # effect columns: person, group influence W, product quality Q
  BI <- cbind(onehot(ip, np), onehot(ig, ng), sparseMatrix(i = integer(), j = integer(), dims = c(nI, ng)))
  BP <- cbind(sparseMatrix(i = integer(), j = integer(), dims = c(nP, np + ng)), onehot(pg, ng))
  FI <- cbind(XI, matrix(0, nI, ncol(XP)), y = p$ci$y)
  FP <- cbind(matrix(0, nP, ncol(XI)), XP, y = p$cp$y)
  colnames(FI) <- colnames(FP) <- c(colnames(XI), colnames(XP), "y")
  occ <- as.integer(factor(paste(p$ind$person, p$ind$task, sep = "\r")))
  nocc <- tabulate(occ)
  O <- sparseMatrix(i = occ, j = seq_len(nI), x = 1)
  tB <- O %*% BI; tF <- as.matrix(O %*% FI)
  S <- lapply(sort(unique(nocc)), function(m) {
    r <- nocc == m
    list(m = m, n = sum(r), BB = crossprod(tB[r, , drop = FALSE]),
         BF = as.matrix(crossprod(tB[r, , drop = FALSE], tF[r, , drop = FALSE])),
         FF = crossprod(tF[r, , drop = FALSE]))
  })
  mg <- match(p$members$cell, p$cells)
  M <- sparseMatrix(i = mg, j = match(as.character(p$members$person), p$persons),
                    x = 1 / tabulate(mg, ng)[mg], dims = c(ng, np))
  list(np = np, ng = ng, nI = nI, nP = nP, S = S, M = M, XI = XI, XP = XP,
       I = list(BB = crossprod(BI), BF = as.matrix(crossprod(BI, FI)), FF = crossprod(FI)),
       P = list(BB = crossprod(BP), BF = as.matrix(crossprod(BP, FP)), FF = crossprod(FP)),
       nocc = nocc)
}
