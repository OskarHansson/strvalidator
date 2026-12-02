% Please edit documentation in R/add_size.r
\name{add_size}
\alias{add_size}
\alias{addSize}
\title{Add size information}
\usage{
add_size(data, kit, ignore_case = FALSE, debug = FALSE)
}
\arguments{
\item{data}{A data frame with columns \code{Marker} and \code{Allele}.}

\item{kit}{A data frame with columns \code{Marker}, \code{Allele}, and
\code{Size}. The optional \code{Offset} and \code{Repeat} columns allow
additional size estimates.}

\item{ignore_case}{Logical. Ignore case when matching marker names.}

\item{debug}{Logical. Print debugging information.}
}
\description{Assigns fragment sizes in base pairs from kit definitions.}
\details{
Exact kit sizes take priority. Numeric alleles missing from the size table can
be estimated from neighbouring alleles, their repeat length, or the marker
offset and repeat length. The deprecated \code{addSize()} alias accepts
\code{ignore.case}. Its former \code{bins} argument is ignored.
}
\value{A data frame with a numeric \code{Size} column. Rows with unresolved
sizes are removed.}
