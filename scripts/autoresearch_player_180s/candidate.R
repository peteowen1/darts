# ==============================================================================
# candidate.R (EDITABLE during Darts Individual Player 180s O/U autoresearch)
#
# baseline_v0:
#   Current Wave 3 m37c_player_vol_disp_opp_x_3da individual player marginals
#   (exp_180_1, exp_180_2) with Wave 3 m37c LTV NB dispersion (r_p1 = r_p2 = r_tot).
# ==============================================================================

fit_candidate <- function(train_df) {
  fit_180s_model_h3(train_df)
}

predict_candidate <- function(model, test_x) {
  bp <- predict_180s_h3_batch(model = model, newdata = test_x)
  data.table::data.table(
    match_id  = as.character(bp$match_id),
    exp_180_1 = as.numeric(bp$exp_180_1),
    exp_180_2 = as.numeric(bp$exp_180_2),
    r_p1      = as.numeric(bp$r_tot),
    r_p2      = as.numeric(bp$r_tot)
  )
}
