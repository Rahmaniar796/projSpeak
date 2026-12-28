coef.projspeak <- function(object, ...) object$par

logLik.projspeak <- function(object, ...) {
  structure(-object$neg2reml / 2, df = 8 + nrow(object$fixed), class = "logLik")
}

shares <- function(object) {
  p <- object$par
  n <- mean(object$groups$size)
  th <- p[["sd_theta"]]^2
  q <- p[["beta"]]^2 * th / n + p[["sd_quality"]]^2
  v <- c(proficiency = th, `product quality` = p[["lambda"]]^2 * q,
         `other group influence` = p[["sd_influence"]]^2,
         occasion = p[["sd_occasion"]]^2, rating = p[["sd_rating"]]^2)
  data.frame(variance = v, share = v / sum(v))
}

print.projspeak <- function(x, digits = 3, ...) {
  cat("projSpeak model\n")
  cat(sprintf("%d persons, %d group products, %d individual and %d product ratings\n\n",
              x$n[1], x$n[2], x$n[3], x$n[4]))
  print(round(x$par, digits))
  cat(sprintf("\nMean reliability of adjusted proficiency: %.2f\n", mean(x$persons$reliability)))
  invisible(x)
}

summary.projspeak <- function(object, ...) {
  z <- qnorm(1 - (1 - object$level) / 2)
  s <- if (is.null(object$par_se)) rep(NA_real_, 8) else object$par_se
  structure(list(parameters = data.frame(estimate = object$par, se = s,
      lower = pmax(object$par - z * s, ifelse(grepl("^sd_", par_names), 0, -Inf)), upper = object$par + z * s),
    shares = shares(object), raters = object$raters, test = ps_test(object),
    reliability = mean(object$persons$reliability), design = object$design),
    class = "summary.projspeak")
}

print.summary.projspeak <- function(x, digits = 3, ...) {
  cat("Parameters\n"); print(round(x$parameters, digits))
  cat("\nVariance of one individual rating in a project (approximate, components only)\n")
  print(round(x$shares, digits))
  cat(sprintf("\nTest of group influence: chi-square = %.2f, p = %.4f\n", x$test$chisq, x$test$p))
  cat("\nRater severity, individual ratings\n"); print(x$raters$individual, digits = digits, row.names = FALSE)
  cat("\nRater severity, product ratings\n"); print(x$raters$product, digits = digits, row.names = FALSE)
  cat(sprintf("\nMean reliability of adjusted proficiency: %.2f\n\n", x$reliability))
  print(x$design)
  invisible(x)
}

plot.projspeak <- function(x, ...) {
  d <- x$persons[order(x$persons$proficiency), ]
  i <- seq_len(nrow(d))
  plot(i, d$proficiency, ylim = range(d$lower, d$upper), pch = 16, cex = 0.6,
       xlab = "Students, ordered by adjusted proficiency",
       ylab = "Adjusted proficiency (rubric units)", ...)
  segments(i, d$lower, i, d$upper, col = "grey60")
  points(i, d$proficiency, pch = 16, cex = 0.6)
  abline(h = 0, lty = 2)
  invisible(x)
}
