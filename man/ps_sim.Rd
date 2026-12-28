\name{ps_sim}
\alias{ps_sim}
\title{Simulate project-based speaking ratings}
\description{Generates ratings from the model with known parameters. The output is artificial and must not be reported as observed data.}
\usage{
ps_sim(n = 160, group_size = 4, projects = 1, solo_tasks = 1, raters = 3,
       regroup = TRUE, sd_theta = 0.6, sd_occasion = 0.25,
       sd_influence = 0.2, sd_quality = 0.5, lambda = 0.4, beta = 0.6,
       sd_severity = 0.25, sd_halo = 0.3, sd_criterion = 0.5,
       n_criteria = c(5, 4), mean = 3, sorting = 0, scale = NULL,
       missing = 0)
}
\arguments{
  \item{n}{Number of persons, rounded down to a multiple of \code{group_size}.}
  \item{group_size, projects, solo_tasks, raters}{Design sizes. Every rater scores every performance.}
  \item{regroup}{Whether persons change groups between projects.}
  \item{sd_theta, sd_occasion, sd_influence, sd_quality, lambda, beta}{Model parameters; see \code{\link{projspeak}}.}
  \item{sd_severity, sd_halo, sd_criterion}{Standard deviations of rater severity, rating-level error, and criterion-level error.}
  \item{n_criteria}{Number of criteria for persons and products.}
  \item{mean}{Overall mean.}
  \item{sorting}{0 forms groups at random; 1 forms them strictly by proficiency.}
  \item{scale}{Optional \code{c(min, max)}; scores are then rounded and truncated.}
  \item{missing}{Proportion of criterion scores deleted at random.}
}

\value{A list with \code{ind}, \code{prod}, and the true values in \code{truth}.}
\examples{
set.seed(1)
str(ps_sim(n = 40), max.level = 1)
}
