\name{projspeak}
\alias{projspeak}
\alias{summary.projspeak}
\alias{plot.projspeak}
\title{Fit the joint model for individual and product ratings}
\description{Separates individual speaking proficiency from the influence of the group project.}
\usage{
projspeak(ind, prod, ind_criteria, prod_criteria, school = NULL,
          level = 0.95, se = TRUE)
}
\arguments{
  \item{ind}{Data frame with one row per person, task, and rater. Columns \code{person}, \code{group}, \code{task}, \code{rater}, and the criterion scores. \code{group} is \code{NA} for tasks performed alone.}
  \item{prod}{Data frame with one row per group product and rater. Columns \code{group}, \code{task}, \code{rater}, and the criterion scores.}
  \item{ind_criteria, prod_criteria}{Names of the criterion columns in \code{ind} and \code{prod}.}
  \item{school}{Optional name of a column in \code{ind} that holds each person's school. School means are then estimated as fixed effects.}
  \item{level}{Confidence level.}
  \item{se}{If \code{TRUE}, standard errors of the parameters are computed.}
}
\details{Let \eqn{\theta_i} be the proficiency of person \eqn{i}, and \eqn{Q_g = \beta\bar\theta_g + u_g} the quality of the product of group \eqn{g}. A rating of the person in a project is modelled as \eqn{\mu + \theta_i + \lambda Q_g + v_g + o + e} and in a solo task as \eqn{\mu + \theta_i + o + e}, plus fixed effects of tasks and raters. A rating of the product is \eqn{\nu + Q_g + e'}. Here \eqn{o} is a person-by-task effect. The parameter \eqn{\lambda} is the amount by which individual ratings rise when product quality rises by one unit.

Criterion scores are averaged within each rating after criterion main effects are removed. Parameters are estimated by restricted maximum likelihood, and random effects are predicted by empirical Bayes. Standard errors of person estimates include the uncertainty of the fixed effects but not that of the variance parameters. Scores are treated as continuous. If no performance has two raters, \code{sd_occasion} is fixed at 0 and its variance becomes part of the rating error. The variances assume that groups were not formed by proficiency.}
\value{An object of class \code{projspeak}. Component \code{persons} holds raw means, adjusted proficiency with standard error, interval and reliability, and \code{fair_score}, the expected rating by an average rater on an average task without group influence. Component \code{groups} holds product quality and group influence. Methods exist for \code{print}, \code{summary}, \code{plot}, \code{coef}, and \code{logLik}.}
\examples{
set.seed(1)
s <- ps_sim(n = 60, raters = 2)
fit <- projspeak(s$ind, s$prod, paste0("K", 1:5), paste0("P", 1:4))
fit
head(fit$persons)
}
