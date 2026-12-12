\name{fit_player_accuracy_table}
\alias{fit_player_accuracy_table}
\title{Fit Implied 2D Board Accuracy across all players in DartConnect visits PBP}
\usage{
fit_player_accuracy_table(visits, ratings = NULL, min_open_visits = 80L)
}
\arguments{
\item{visits}{Tibble with \code{player_key}, \code{score_before}, \code{turn_score} (and optionally \code{player_name}).}

\item{ratings}{Optional ratings tibble with \code{player_key}, \code{player_name}, \code{itg_rating}.}

\item{min_open_visits}{Minimum open scoring visits (\code{score_before >= 220}) to fit.}
}
\value{
A JS-safe tibble ready for \code{darts/player_accuracy.parquet}.
}
\description{
Fits camera-free 2D Gaussian T20 grouping parameters across all eligible players in open scoring visits (\code{score_before >= 220}).
}
