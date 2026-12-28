\name{ps_read_template}
\alias{ps_read_template}
\title{Read the Excel data template}
\description{Reads the data collection workbook distributed with the study (Indonesian sheet and column names) into the format used by \code{\link{projspeak}}.}
\usage{
ps_read_template(path)
}
\arguments{
  \item{path}{Path to the .xlsx file.}
}

\value{A list with \code{ind}, \code{prod}, \code{ind_criteria}, and \code{prod_criteria}.}
\examples{
f <- system.file("extdata", "template.xlsx", package = "projSpeak")
if (requireNamespace("readxl", quietly = TRUE)) {
  # the distributed template is empty, so this reports that no scores exist
  try(ps_read_template(f))
}
}
