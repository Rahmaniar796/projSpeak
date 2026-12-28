\name{ps_dstudy}
\alias{ps_dstudy}
\title{Project reliability for planned designs}
\description{Computes the mean standard error and reliability of adjusted proficiency for new designs, using the estimated parameters.}
\usage{
ps_dstudy(object, raters = 1:4, solo_tasks = 0:2, projects = 1,
          group_size = 4, n_groups = 40, criteria = NULL, regroup = TRUE)
}
\arguments{
  \item{object}{A \code{projspeak} fit.}
  \item{raters, solo_tasks, projects, group_size}{Vectors of design values; all combinations are evaluated. Designs without a project are skipped.}
  \item{n_groups}{Number of groups in the hypothetical design.}
  \item{criteria}{Optional number of criteria per rating.}
  \item{regroup}{Whether students change groups between projects.}
}

\value{A data frame with one row per design.}
\examples{
set.seed(1)
s <- ps_sim(n = 60, raters = 2)
fit <- projspeak(s$ind, s$prod, paste0("K", 1:5), paste0("P", 1:4), se = FALSE)
ps_dstudy(fit, raters = 1:2, solo_tasks = 0:1, n_groups = 15)
}
