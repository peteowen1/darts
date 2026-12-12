\name{t20_visit_distribution}
\alias{t20_visit_distribution}
\title{Compute conditional 3-dart visit-score distribution over the 16 symmetric T20 scores}
\usage{
t20_visit_distribution(sigma_x, sigma_y, drift_x = 0, grid = NULL)
}
\arguments{
\item{sigma_x}{Horizontal dispersion standard deviation in millimetres.}

\item{sigma_y}{Vertical dispersion standard deviation in millimetres.}

\item{drift_x}{Horizontal aim/release drift in millimetres (default \code{0}).}

\item{grid}{Optional precomputed dartboard grid.}
}
\value{
Numeric probability vector of length 16 summing to 1 over the unambiguous 20-neighbourhood visit scores.
}
\description{
Convolves single-dart bed probabilities from \code{\link[=t20_dart_probs]{t20_dart_probs()}} across 3 darts and conditions on the 16 unambiguous left/right symmetric 20-neighbourhood visit scores.
}
