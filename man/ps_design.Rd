\name{ps_design}
\alias{ps_design}
\title{Check whether a rating design supports the separation}
\description{Reports solo tasks, regrouping, replication, and connectedness of raters, with warnings.}
\usage{
ps_design(ind, prod, ind_criteria, prod_criteria, school = NULL)
}
\arguments{
  \item{ind}{Data frame with one row per person, task, and rater. Columns \code{person}, \code{group}, \code{task}, \code{rater}, and the criterion scores. \code{group} is \code{NA} for tasks performed alone.}
  \item{prod}{Data frame with one row per group product and rater. Columns \code{group}, \code{task}, \code{rater}, and the criterion scores.}
  \item{ind_criteria, prod_criteria}{Names of the criterion columns in \code{ind} and \code{prod}.}
  \item{school}{Optional name of a column in \code{ind} that holds each person's school. School means are then estimated as fixed effects.}
}

\value{An object of class \code{ps_design}: a list of design counts and a character vector \code{warnings}.}
\examples{
set.seed(1)
s <- ps_sim(n = 40, solo_tasks = 0, regroup = FALSE, raters = 1)
ps_design(s$ind, s$prod, paste0("K", 1:5), paste0("P", 1:4))
}
