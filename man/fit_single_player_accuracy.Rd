\name{fit_single_player_accuracy}
\alias{fit_single_player_accuracy}
\title{Fit 2D Gaussian T20 grouping parameters for one player's 16-score count vector}
\usage{
fit_single_player_accuracy(counts, grid = NULL)
}
\arguments{
\item{counts}{Numeric vector of length 16 matching the 16 unambiguous 20-neighbourhood visit scores.}

\item{grid}{Optional precomputed dartboard grid.}
}
\value{
Named list with \code{sigma_x_mm}, \code{sigma_y_mm}, \code{sigma_r_mm}, \code{drift_x_mm}, \code{p_t20_est}, and \code{exp_pts_1d}, or \code{NULL} if \code{sum(counts) < 20}.
}
\description{
Fits anisotropic horizontal spread, vertical spread, and horizontal drift parameters by L-BFGS-B maximum likelihood over a player's 16-score visit count vector.
}
