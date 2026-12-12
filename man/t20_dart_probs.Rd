\name{t20_dart_probs}
\alias{t20_dart_probs}
\title{Compute 1-dart bed probabilities around T20 for (sigma_x, sigma_y, drift_x)}
\usage{
t20_dart_probs(sigma_x, sigma_y, drift_x = 0, grid = NULL)
}
\arguments{
\item{sigma_x}{Horizontal dispersion standard deviation in millimetres.}

\item{sigma_y}{Vertical dispersion standard deviation in millimetres.}

\item{drift_x}{Horizontal aim/release drift in millimetres (default \code{0}).}

\item{grid}{Optional precomputed dartboard grid.}
}
\value{
Named numeric vector of single-dart bed probabilities (\code{t20}, \code{s20}, \code{t5}, \code{s5}, \code{t1}, \code{s1}).
}
\description{
Integrates an anisotropic 2D Gaussian dispersion kernel centred at \code{(drift_x, 103)} mm over the standard dartboard T20/S20/5/1 geometry.
}
