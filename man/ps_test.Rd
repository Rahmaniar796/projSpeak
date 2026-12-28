\name{ps_test}
\alias{ps_test}
\title{Test for group influence on individual ratings}
\description{Likelihood ratio test of \eqn{\lambda = 0} and no other group influence.}
\usage{
ps_test(object)
}
\arguments{
  \item{object}{A \code{projspeak} fit.}
}

\value{A one-row data frame with the statistic and its p value. The reference distribution is an equal mixture of chi-square distributions with 1 and 2 degrees of freedom, because a variance lies on its boundary.}
\examples{
set.seed(1)
s <- ps_sim(n = 60, raters = 2)
fit <- projspeak(s$ind, s$prod, paste0("K", 1:5), paste0("P", 1:4), se = FALSE)
ps_test(fit)
}
