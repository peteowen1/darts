"""Unit tests for the locked-OOS Highest Checkout and Match Leg-Handicap autoresearch harness."""

from __future__ import annotations

import json
import sys
from pathlib import Path

import numpy as np
import pandas as pd

REPO_ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(REPO_ROOT / "scripts" / "autoresearch"))

import eval_checkout_and_handicap as mod  # noqa: E402


def _synthetic_match_df(n: int = 12) -> pd.DataFrame:
    rng = np.random.default_rng(42)
    return pd.DataFrame(
        {
            "match_id": [f"m{i}" for i in range(n)],
            "match_date": pd.date_range("2025-03-01", periods=n, freq="D"),
            "tournament_cluster": ["t_2025"] * n,
            "k1": [f"a_{i:02d}" for i in range(n)],
            "k2": [f"b_{i:02d}" for i in range(n)],
            "first_to": np.array([4, 5, 6, 6, 7, 10] * (n // 6), dtype=np.int32),
            "is_stage": np.array([0, 0, 1, 0, 1, 1] * (n // 6), dtype=np.int8),
            "s1": np.array([4, 3, 6, 4, 7, 10] * (n // 6), dtype=np.int32),
            "s2": np.array([2, 5, 4, 6, 5, 7] * (n // 6), dtype=np.int32),
            "avg_skill_1": rng.uniform(82.0, 102.0, size=n),
            "avg_skill_2": rng.uniform(82.0, 102.0, size=n),
            "avg_fast_1": rng.uniform(82.0, 102.0, size=n),
            "avg_fast_2": rng.uniform(82.0, 102.0, size=n),
            "avg_slow_1": rng.uniform(82.0, 102.0, size=n),
            "avg_slow_2": rng.uniform(82.0, 102.0, size=n),
            "vol_sd_1": rng.uniform(4.8, 7.2, size=n),
            "vol_sd_2": rng.uniform(4.8, 7.2, size=n),
            "stage_delta_1": rng.normal(0.0, 1.0, size=n),
            "stage_delta_2": rng.normal(0.0, 1.0, size=n),
            "elo_leg_1": rng.normal(0.0, 0.4, size=n),
            "elo_leg_2": rng.normal(0.0, 0.4, size=n),
            "eff_n_1": rng.uniform(0.0, 60.0, size=n),
            "eff_n_2": rng.uniform(0.0, 60.0, size=n),
            "pbp_wl_1": rng.uniform(0.0, 300.0, size=n),
            "pbp_wl_2": rng.uniform(0.0, 300.0, size=n),
            "cva_eb_1": rng.normal(0.0, 0.02, size=n),
            "cva_eb_2": rng.normal(0.0, 0.02, size=n),
            "ton_co_pct_eb_1": rng.uniform(0.05, 0.13, size=n),
            "ton_co_pct_eb_2": rng.uniform(0.05, 0.13, size=n),
            "q_101p_eb_1": rng.uniform(0.06, 0.14, size=n),
            "q_101p_eb_2": rng.uniform(0.06, 0.14, size=n),
            "q_121p_eb_1": rng.uniform(0.02, 0.07, size=n),
            "q_121p_eb_2": rng.uniform(0.02, 0.07, size=n),
            "land_ton_rate_eb_1": rng.uniform(0.5, 0.9, size=n),
            "land_ton_rate_eb_2": rng.uniform(0.5, 0.9, size=n),
            "skip_ton_share_eb_1": rng.uniform(0.25, 0.45, size=n),
            "skip_ton_share_eb_2": rng.uniform(0.25, 0.45, size=n),
            "press_ton_pct_eb_1": rng.uniform(0.06, 0.14, size=n),
            "press_ton_pct_eb_2": rng.uniform(0.06, 0.14, size=n),
            "unpress_layup_eb_1": rng.uniform(0.30, 0.50, size=n),
            "unpress_layup_eb_2": rng.uniform(0.30, 0.50, size=n),
            "f9_eb_1": rng.uniform(90.0, 110.0, size=n),
            "f9_eb_2": rng.uniform(90.0, 110.0, size=n),
            "ssd_eb_1": rng.uniform(31.0, 39.0, size=n),
            "ssd_eb_2": rng.uniform(31.0, 39.0, size=n),
            "r180_eb_1": rng.uniform(0.10, 0.40, size=n),
            "r180_eb_2": rng.uniform(0.10, 0.40, size=n),
            "r140_eb_1": rng.uniform(0.10, 0.25, size=n),
            "r140_eb_2": rng.uniform(0.10, 0.25, size=n),
            "dw_eb_1": rng.uniform(14.0, 17.0, size=n),
            "dw_eb_2": rng.uniform(14.0, 17.0, size=n),
            "hold_eb_1": rng.uniform(0.52, 0.70, size=n),
            "hold_eb_2": rng.uniform(0.52, 0.70, size=n),
            "break_eb_1": rng.uniform(0.30, 0.48, size=n),
            "break_eb_2": rng.uniform(0.30, 0.48, size=n),
            "match_max_co": rng.choice([88.0, 108.0, 121.0, 136.0], size=n),
            "p1_max_co": rng.choice([40.0, 88.0, 110.0, 125.0], size=n),
            "p2_max_co": rng.choice([40.0, 76.0, 104.0, 121.0], size=n),
        }
    )


def test_dp_scorelines_exact_sum_and_markov_zero_equivalence():
    ph1 = np.array([0.62, 0.71, 0.55])
    ph2 = np.array([0.62, 0.51, 0.68])
    pb1 = np.array([0.50, 0.54, 0.46])
    for ft in (4, 6, 10):
        pmf = mod.dp_leg_scorelines_batch(ph1, ph2, pb1, ft)
        assert pmf.shape == (3, 2 * ft)
        assert np.allclose(pmf.sum(axis=1), 1.0, atol=1e-12)
        # Equal players with pb1=0.5 must be symmetric around 0.5
        assert abs(pmf[0, :ft].sum() - 0.5) < 1e-12
        # Markov DP with gamma_mom=0 must match standard DP identically
        b0_1 = np.log(ph1 / (1.0 - ph1))
        b0_2 = np.log(ph2 / (1.0 - ph2))
        zeros = np.zeros_like(b0_1)
        pmf_mk = mod.dp_leg_scorelines_markov_batch(b0_1, b0_2, zeros, zeros, pb1, 0.0, ft)
        assert np.allclose(pmf, pmf_mk, atol=1e-12)


def test_checkout_ev_coherence_monotonicity_and_symmetry():
    df = _synthetic_match_df(12)
    params = {
        "mode": "ev_dp",
        "features": ["avg_own", "opp_avg"],
        "alpha_m": np.array([-2.32, -2.68, -2.93, -3.14, -3.43, -3.75, -3.89, -4.15, -4.79, -5.33]),
        "alpha_p": np.array([-2.25, -2.50, -2.95, -3.46, -3.79, -4.19]),
        "w": np.array([0.16, 0.19]),
        "tail_beta_avg": 0.08,
        "gamma_form": 0.0,
        "inv_r": 0.0,
        "b0": 0.51,
        "eta_slope": 0.0704,
        "msd": 0.25,
        "msd_sets": 0.35,
    }
    pm, p1, p2 = mod._predict_ev_checkout_probs(df, params)
    # Monotonic across thresholds
    assert np.all(np.diff(pm, axis=1) < 0.0)
    assert np.all(np.diff(p1, axis=1) < 0.0)
    assert np.all(np.diff(p2, axis=1) < 0.0)
    # Coherence at shared 116.5 threshold (match idx 2 vs player idx 2)
    assert np.all(pm[:, 2] >= np.maximum(p1[:, 2], p2[:, 2]) - 1e-3)
    # Exact player exchangeability
    err = mod.verify_checkout_symmetry(params, df)
    assert err < 1e-12


def test_handicap_markov_symmetry_and_crps():
    df = _synthetic_match_df(12)
    params = {
        "b0": 0.58,
        "slope_avg": 0.052,
        "sigma_match": 0.16,
        "b0_avg": 0.20,
        "b0_stg": 0.08,
        "b0_ft": 0.15,
        "sig_ft": -0.90,
        "sig_stg": 0.0,
        "slope_elo": 0.85,
        "slope_stg_split": 0.01,
        "slope_cva": -0.05,
        "slope_mom": 0.0,
        "b_hold_own": -0.10,
        "b_brk_opp": -0.12,
        "b0_eta_abs": 0.0,
        "sig_vol": 0.20,
        "tau_ep": 1.30,
        "gamma_mom": 0.025,
    }
    err = mod.verify_handicap_symmetry(params, df)
    assert err < 1e-12
    pmf_map = mod._predict_handicap_from_params(df, params)
    ev = mod.eval_handicap_predictions(df, pmf_map)
    assert np.isfinite(ev["joint_ll"]) and ev["joint_ll"] > 0.0
    assert np.isfinite(ev["crps"]) and ev["crps"] >= 0.0


def test_exported_json_artifacts_and_no_em_dashes():
    for rel in [
        "scripts/autoresearch/eval_checkout_and_handicap.py",
        "tests/test_checkout_and_handicap.py",
    ]:
        txt = (REPO_ROOT / rel).read_text(encoding="utf-8")
        assert "\u2014" not in txt, f"Found em dash in {rel}"

    co_json = REPO_ROOT / "data-raw" / "output" / "itg_r2" / "model_high_checkout_v1.json"
    if co_json.exists():
        spec = json.loads(co_json.read_text(encoding="utf-8"))
        assert spec["schema_version"] == 1
        assert spec["model_version"] == "co_h5_ext10_tba_w4dp"
        assert spec["dp_engine"]["b0"] == 0.51
        assert spec["dp_engine"]["eta_slope"] == 0.0704
        assert spec["dp_engine"]["match_form_sd"] == 0.25
        assert spec["dp_engine"]["match_form_sd_sets"] == 0.35
        assert spec["locked_oos_validation"]["delta_vs_baseline"] < 0.0
        assert spec["locked_oos_validation"]["cluster_bootstrap_p_vs_baseline"] < 0.05

    hc_json = REPO_ROOT / "data-raw" / "output" / "itg_r2" / "model_leg_handicap_v1.json"
    if hc_json.exists():
        spec = json.loads(hc_json.read_text(encoding="utf-8"))
        assert spec["schema_version"] == 1
        assert spec["model_version"] == "hcap_h5_markov_leg_momentum_dp"
        assert spec["locked_oos_validation"]["delta_vs_baseline"] < 0.0
        assert spec["locked_oos_validation"]["cluster_bootstrap_p_vs_baseline"] < 0.05
