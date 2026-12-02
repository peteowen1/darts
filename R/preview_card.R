#' Auto-Generated "Tale of the Tape" SVG Match Preview Cards
#'
#' Zero-dependency SVG generator producing publication-ready dark-slate ITG
#' head-to-head matchup preview graphics with exact Model v6 win probabilities,
#' fair odds, style archetypes, skill comparison bars, and optional 501 props.
#'
#' @name preview-card
NULL

#' Escape XML special characters for safe SVG text nodes
#' @keywords internal
svg_esc <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x
}

#' Generate a publication-ready "Tale of the Tape" SVG Match Preview Card
#'
#' @param player1,player2 Character player names.
#' @param ratings Tibble from [estimate_player_ratings()].
#' @param visit_model Optional object from [fit_visit_profiles()] to include
#'   visit-by-visit 180s, exact top scorelines, and 170-checkout props.
#' @param model `"darts_leg_model"` from [fit_leg_model()].
#' @param format `"sets"` or `"legs"` (default `"sets"`).
#' @param first_to Sets or legs required to win (default `3L` for WC R1 BO5).
#' @param title Header title (default `"PDC World Championship 2027"`).
#' @param file Optional file path to save the `.svg` graphic.
#' @return Character scalar SVG markup (invisibly if `file` is provided).
#' @export
generate_match_preview_svg <- function(player1,
                                       player2,
                                       ratings,
                                       visit_model = NULL,
                                       model = fit_leg_model(),
                                       format = c("sets", "legs"),
                                       first_to = 3L,
                                       title = "PDC World Championship 2027",
                                       file = NULL) {
  format <- match.arg(format)
  first_to <- as.integer(first_to)

  k1 <- make_player_key(normalize_player_name(player1))
  k2 <- make_player_key(normalize_player_name(player2))
  r <- tibble::as_tibble(ratings) |> dplyr::distinct(player_key, .keep_all = TRUE)
  r1 <- r[r$player_key == k1, , drop = FALSE]
  r2 <- r[r$player_key == k2, , drop = FALSE]
  if (nrow(r1) == 0L) cli::cli_abort("Player 1 not found in ratings: {player1}")
  if (nrow(r2) == 0L) cli::cli_abort("Player 2 not found in ratings: {player2}")

  # Exact Model v6 prediction with long-format dampening
  lp <- predict_leg_probs(
    r1$avg_skill[1], r2$avg_skill[1],
    dplyr::coalesce(r1$bt_theta[1], 0), dplyr::coalesce(r2$bt_theta[1], 0),
    dplyr::coalesce(r1$finishing_cva[1], 0), dplyr::coalesce(r2$finishing_cva[1], 0),
    dplyr::coalesce(r1$stage_delta[1], 0), dplyr::coalesce(r2$stage_delta[1], 0),
    dplyr::coalesce(r1$major_exp[1], 0), dplyr::coalesce(r2$major_exp[1], 0),
    model = model
  )
  eta_sc <- model$eta_scale %||% 1.0
  eta_per_3da <- max(0.08, model$b_avg + 0.10 * model$b_bt) * eta_sc
  ep_sc <- model$epistemic_scale %||% 0.85
  fsd_base <- if (format == "sets") {
    (model$match_form_sd_sets %||% 0.40) * sqrt(3 / first_to)^0.35
  } else {
    (model$match_form_sd %||% 0.25)
  }
  tot_sd <- sqrt(fsd_base^2 + (ep_sc * eta_per_3da)^2 *
                   (dplyr::coalesce(r1$rating_sd[1], 1.5)^2 + dplyr::coalesce(r2$rating_sd[1], 1.5)^2))
  p1_win <- prob_match_integrated(
    lp$eta_skill, model$b0, tot_sd, format = format, first_to = first_to,
    first_to_legs = 3L, p_bull_1 = lp$p_bull_1,
    tiebreak_deciding_set = (format == "sets" && first_to >= 4L)
  )
  p2_win <- 1 - p1_win

  arch <- classify_player_archetypes(r)
  a1 <- arch$archetype[arch$player_key == k1][1]
  a2 <- arch$archetype[arch$player_key == k2][1]

  # Optional 501 visit props strip
  props_line <- "Run with visit_model to include 180s, Exact Scorelines & 170 Checkout props"
  if (!is.null(visit_model) && format == "sets" &&
      k1 %in% visit_model$profiles$player_key && k2 %in% visit_model$profiles$player_key) {
    sv <- sim_match_visits(r1$player_name[1], r2$player_name[1], visit_model,
                           first_to_sets = first_to, n_sims = 1200L, seed = 2027L)
    top2 <- utils::head(sv$scorelines, 2L)
    sc_txt <- paste(sprintf("%s (%.0f%%)", top2$scoreline, 100 * top2$prob), collapse = " | ")
    props_line <- sprintf(
      "Exp 180s: %.1f (%.1f vs %.1f)   |   Top Scorelines: %s   |   O3.5 Sets: %.2f   |   170 CO: %.1f%%",
      sv$summary$exp_180_total, sv$summary$exp_180_p1, sv$summary$exp_180_p2,
      sc_txt, 1 / max(0.01, sv$summary$p_over_35_sets), 100 * sv$summary$p_170_checkout
    )
  }

  fmt_lbl <- if (format == "sets") sprintf("Best of %d Sets (First to %d)", 2L * first_to - 1L, first_to) else sprintf("First to %d Legs", first_to)

  # Comparison metrics
  metrics <- list(
    list(lbl = "ITG Rating",      v1 = r1$itg_rating[1], v2 = r2$itg_rating[1], lo = 80, hi = 104, fmt = "%.1f"),
    list(lbl = "Opp-Adj 3DA",     v1 = r1$avg_skill[1],  v2 = r2$avg_skill[1],  lo = 80, hi = 104, fmt = "%.1f"),
    list(lbl = "Scoring (>170)",  v1 = dplyr::coalesce(r1$scoring_skill[1], r1$avg_skill[1] + 4),
         v2 = dplyr::coalesce(r2$scoring_skill[1], r2$avg_skill[1] + 4), lo = 84, hi = 114, fmt = "%.1f"),
    list(lbl = "Finishing (CVA)", v1 = 100 * dplyr::coalesce(r1$finishing_cva[1], 0),
         v2 = 100 * dplyr::coalesce(r2$finishing_cva[1], 0), lo = -6, hi = 7, fmt = "%+.1f%%"),
    list(lbl = "180 Rate / Vis",  v1 = 100 * dplyr::coalesce(r1$rate_180[1], 0.05),
         v2 = 100 * dplyr::coalesce(r2$rate_180[1], 0.05), lo = 0, hi = 13, fmt = "%.1f%%"),
    list(lbl = "Leg Hold Prob",   v1 = 100 * lp$p_hold_1, v2 = 100 * lp$p_hold_2, lo = 40, hi = 80, fmt = "%.1f%%"),
    list(lbl = "Volatility (SD)", v1 = dplyr::coalesce(r1$vol_sd_3da[1], 5.7),
         v2 = dplyr::coalesce(r2$vol_sd_3da[1], 5.7), lo = 4.0, hi = 7.5, fmt = "%.2f")
  )

  bar_rows <- character()
  y0 <- 218
  for (mi in seq_along(metrics)) {
    m <- metrics[[mi]]
    y <- y0 + (mi - 1L) * 34
    f1 <- max(0.05, min(1, (m$v1 - m$lo) / (m$hi - m$lo)))
    f2 <- max(0.05, min(1, (m$v2 - m$lo) / (m$hi - m$lo)))
    w1 <- round(f1 * 210, 1)
    w2 <- round(f2 * 210, 1)
    bar_rows <- c(bar_rows, sprintf(
      '<text x="410" y="%d" fill="#94a3b8" font-size="12" font-weight="600" text-anchor="middle">%s</text>
       <text x="112" y="%d" fill="#f8fafc" font-size="13" font-weight="700" text-anchor="end">%s</text>
       <rect x="122" y="%d" width="210" height="12" rx="6" fill="#1e293b"/>
       <rect x="%0.1f" y="%d" width="%0.1f" height="12" rx="6" fill="#38bdf8"/>
       <rect x="488" y="%d" width="210" height="12" rx="6" fill="#1e293b"/>
       <rect x="488" y="%d" width="%0.1f" height="12" rx="6" fill="#f59e0b"/>
       <text x="708" y="%d" fill="#f8fafc" font-size="13" font-weight="700" text-anchor="start">%s</text>',
      y, svg_esc(m$lbl),
      y, sprintf(m$fmt, m$v1),
      y - 10, 332 - w1, y - 10, w1,
      y - 10, y - 10, w2,
      y, sprintf(m$fmt, m$v2)
    ))
  }

  w_split <- round(p1_win * 740, 1)
  svg <- sprintf(
'<svg xmlns="http://www.w3.org/2000/svg" width="820" height="515" viewBox="0 0 820 515" style="font-family:-apple-system,BlinkMacSystemFont,Segoe UI,Inter,sans-serif;">
  <defs>
    <linearGradient id="bg" x1="0" y1="0" x2="1" y2="1">
      <stop offset="0%%" stop-color="#0b1120"/>
      <stop offset="100%%" stop-color="#111c33"/>
    </linearGradient>
  </defs>
  <rect width="820" height="515" rx="16" fill="url(#bg)" stroke="#263348" stroke-width="2"/>
  <text x="40" y="34" fill="#38bdf8" font-size="11" font-weight="700" letter-spacing="1.2">%s  &#8226;  %s</text>
  <text x="780" y="34" fill="#64748b" font-size="11" font-weight="600" text-anchor="end">IN THE GAME  &#8226;  MODEL v6</text>

  <text x="40" y="76" fill="#f8fafc" font-size="26" font-weight="800">%s</text>
  <text x="40" y="96" fill="#38bdf8" font-size="12" font-weight="600">%s  &#8226;  ITG %.1f</text>

  <text x="780" y="76" fill="#f8fafc" font-size="26" font-weight="800" text-anchor="end">%s</text>
  <text x="780" y="96" fill="#f59e0b" font-size="12" font-weight="600" text-anchor="end">%s  &#8226;  ITG %.1f</text>

  <!-- Win Probability Bar -->
  <text x="40" y="130" fill="#38bdf8" font-size="22" font-weight="800">%.1f%%</text>
  <text x="128" y="128" fill="#94a3b8" font-size="12" font-weight="600">Fair %.2f</text>
  <text x="780" y="130" fill="#f59e0b" font-size="22" font-weight="800" text-anchor="end">%.1f%%</text>
  <text x="692" y="128" fill="#94a3b8" font-size="12" font-weight="600" text-anchor="end">Fair %.2f</text>
  <rect x="40" y="142" width="740" height="16" rx="8" fill="#f59e0b"/>
  <rect x="40" y="142" width="%0.1f" height="16" rx="8" fill="#38bdf8"/>
  <line x1="410" y1="138" x2="410" y2="162" stroke="#0b1120" stroke-width="2" stroke-dasharray="3,2"/>

  <line x1="40" y1="180" x2="780" y2="180" stroke="#1e293b" stroke-width="1"/>
  %s

  <!-- Props Footer Box -->
  <rect x="36" y="452" width="748" height="40" rx="8" fill="#0f172a" stroke="#1e293b"/>
  <text x="410" y="476" fill="#cbd5e1" font-size="11.5" font-weight="600" text-anchor="middle">%s</text>
</svg>',
    svg_esc(toupper(title)), svg_esc(fmt_lbl),
    svg_esc(r1$player_name[1]), svg_esc(a1), r1$itg_rating[1],
    svg_esc(r2$player_name[1]), svg_esc(a2), r2$itg_rating[1],
    100 * p1_win, 1 / max(1e-4, p1_win),
    100 * p2_win, 1 / max(1e-4, p2_win),
    w_split,
    paste(bar_rows, collapse = "\n"),
    svg_esc(props_line)
  )

  if (!is.null(file)) {
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    writeLines(svg, file, useBytes = TRUE)
    return(invisible(svg))
  }
  svg
}
