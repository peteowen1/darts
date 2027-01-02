#!/usr/bin/env python3
"""
Locked-OOS Autoresearch Harness for Darts Derivative Markets:
  Target A: Match Highest Checkout O/U (100.5..159.5, core 116.5/120.5/124.5)
            & Player Highest Checkout O/U (99.5/105.5/116.5/124.5/130.5/140.5)
  Target B: Match Leg-Handicap / Exact Leg-Spread Calibration

Strict Anti-Leakage Contract:
  1. Canonical alphabetical player ordering (k1 < k2) on every match.
  2. Strictly date-batched causal features (max_feature_date <= match_date - 1d).
  3. Zero Betfair / bookmaker odds ever enter feature building, training, or CV.
  4. Chronological split: Train/CV strictly < 2025-01-01; Locked OOS 2025-01-01..2026-12-31.
  5. Exact player-exchangeability symmetry check (swap k1 <-> k2, diff < 1e-9).
  6. Tournament-clustered paired bootstrap (B = 4,000, seed = 20261216) vs BOTH
     locked baseline_v0 and running champion; gate_pass requires p < 0.05,
     strictly lower OOS primary metric, and all leakage/validity checks passing.
"""

from __future__ import annotations

import argparse
import datetime as dt
import json
import math
import os
import subprocess
import sys
import time
from pathlib import Path
from typing import Any, Dict, List, Optional, Tuple

import numpy as np
import pandas as pd
from scipy.optimize import minimize
from scipy.special import expit, gammaln, logsumexp, roots_hermite

REPO_ROOT = Path(__file__).resolve().parents[2]
CACHE_DIR = REPO_ROOT / "data-raw" / "cache"
OUT_DIR = REPO_ROOT / "data-raw" / "output"
ITG_R2_DIR = OUT_DIR / "itg_r2"
TSV_PATH = REPO_ROOT / "scripts" / "autoresearch" / "experiments.tsv"

CO_CACHE = CACHE_DIR / "autoresearch_high_co_features_v1.parquet"
HCAP_CACHE = CACHE_DIR / "autoresearch_leg_hcap_features_v1.parquet"

HOLDOUT_START = pd.Timestamp("2025-01-01")
HOLDOUT_END = pd.Timestamp("2026-12-31")

MATCH_CO_LINES = np.array(
    [100.5, 110.5, 116.5, 120.5, 124.5, 130.5, 135.5, 140.5, 150.5, 159.5],
    dtype=np.float64,
)
CORE_CO_IDX = np.array([2, 3, 4], dtype=np.int64)  # 116.5, 120.5, 124.5
PLAYER_CO_LINES = np.array(
    [99.5, 105.5, 116.5, 124.5, 130.5, 140.5],
    dtype=np.float64,
)
HCAP_LINES = np.array(
    [-5.5, -4.5, -3.5, -2.5, -1.5, -0.5, 0.5, 1.5, 2.5, 3.5, 4.5, 5.5],
    dtype=np.float64,
)

# 5-point (fast training inner loop) & 7-point (exact OOS eval) Gauss-Hermite nodes/weights
_GH_X5, _GH_W5 = roots_hermite(5)
GH_Z5 = (_GH_X5 * math.sqrt(2.0)).astype(np.float64)
GH_W5 = (_GH_W5 / math.sqrt(math.pi)).astype(np.float64)
GH_W5 /= GH_W5.sum()

_GH_X, _GH_W = roots_hermite(7)
GH_Z7 = (_GH_X * math.sqrt(2.0)).astype(np.float64)
GH_W7 = (_GH_W / math.sqrt(math.pi)).astype(np.float64)
GH_W7 /= GH_W7.sum()

_GH_X9, _GH_W9 = roots_hermite(9)
GH_Z9 = (_GH_X9 * math.sqrt(2.0)).astype(np.float64)
GH_W9 = (_GH_W9 / math.sqrt(math.pi)).astype(np.float64)
GH_W9 /= GH_W9.sum()

# 11-point nodes for smooth heavy-tail scale mixtures
_GH_X11, _GH_W11 = roots_hermite(11)
GH_Z11 = (_GH_X11 * math.sqrt(2.0)).astype(np.float64)
GH_W11 = (_GH_W11 / math.sqrt(math.pi)).astype(np.float64)
GH_W11 /= GH_W11.sum()

STAGE_TIERS = {"major_tv", "euro_tour", "world_series"}
TIER_PRIOR_3DA = {
    "major_tv": 93.0,
    "euro_tour": 91.5,
    "players_championship": 90.0,
    "world_series": 90.5,
    "qualifier": 84.5,
    "challenge_tour": 84.0,
    "development_tour": 81.5,
    "womens_series": 77.5,
    "regional": 79.0,
    "other": 82.0,
}


def clip_p(p: np.ndarray, eps: float = 1e-6) -> np.ndarray:
    return np.clip(np.asarray(p, dtype=np.float64), eps, 1.0 - eps)


def binary_ll(y: np.ndarray, p: np.ndarray) -> np.ndarray:
    pc = clip_p(p)
    yv = np.asarray(y, dtype=np.float64)
    return -(yv * np.log(pc) + (1.0 - yv) * np.log(1.0 - pc))


def cluster_bootstrap_p(
    diff_vec: np.ndarray,
    cluster_ids: np.ndarray,
    n_boot: int = 4000,
    seed: int = 20261216,
) -> Dict[str, Any]:
    d = np.asarray(diff_vec, dtype=np.float64)
    cl = np.asarray(cluster_ids, dtype=object)
    ok = np.isfinite(d) & pd.notna(cl)
    d = d[ok]
    cl = cl[ok]
    if len(d) < 5 or np.max(np.abs(d)) < 1e-12:
        return {"p_value": 1.0, "p_one_sided": 1.0, "n_clusters": int(len(np.unique(cl)))}
    codes, uniques = pd.factorize(cl)
    g_cnt = len(uniques)
    if g_cnt < 3:
        return {"p_value": 1.0, "p_one_sided": 1.0, "n_clusters": int(g_cnt)}
    cl_sum = np.bincount(codes, weights=d, minlength=g_cnt).astype(np.float64)
    cl_n = np.bincount(codes, minlength=g_cnt).astype(np.float64)
    rng = np.random.default_rng(seed)
    idx = rng.integers(0, g_cnt, size=(g_cnt, n_boot))
    boot_means = cl_sum[idx].sum(axis=0) / cl_n[idx].sum(axis=0)
    p_le = float(np.mean(boot_means <= 0.0))
    p_ge = float(np.mean(boot_means >= 0.0))
    p_two = float(min(1.0, 2.0 * min(p_le, p_ge)))
    p_one = float(p_ge)  # probability delta >= 0 (no improvement)
    return {
        "p_value": p_two,
        "p_one_sided": p_one,
        "n_clusters": int(g_cnt),
        "ci95_lo": float(np.quantile(boot_means, 0.025)),
        "ci95_hi": float(np.quantile(boot_means, 0.975)),
    }


def get_git_sha() -> str:
    try:
        out = subprocess.check_output(
            ["git", "-C", str(REPO_ROOT), "rev-parse", "--short", "HEAD"],
            text=True,
            stderr=subprocess.DEVNULL,
        )
        return out.strip()
    except Exception:
        return "unknown"


def _fmt_num(x: Optional[float], digits: int = 6) -> str:
    if x is None or not np.isfinite(x):
        return "NA"
    return f"{float(x):.{digits}f}"


def append_experiment_tsv(
    hypothesis: str,
    status: str,
    gate_pass: bool,
    primary_metric: str,
    log_loss: float,
    brier: float,
    mae: Optional[float],
    rmse: Optional[float],
    delta_ll_vs_baseline: float,
    bootstrap_p_value: float,
    oos_n: int,
    runtime_sec: float,
    notes: str,
) -> None:
    ts = dt.datetime.now(dt.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
    sha = get_git_sha()
    clean_hyp = hypothesis.replace("\t", " ").replace("\n", " ").strip()
    clean_notes = notes.replace("\t", " ").replace("\n", " ").strip()
    row = "\t".join(
        [
            ts,
            sha,
            clean_hyp,
            status,
            "true" if gate_pass else "false",
            primary_metric,
            _fmt_num(log_loss, 6),
            _fmt_num(brier, 6),
            _fmt_num(mae, 6),
            _fmt_num(rmse, 6),
            "NA",
            "NA",
            _fmt_num(delta_ll_vs_baseline, 6),
            _fmt_num(bootstrap_p_value, 6),
            str(int(oos_n)),
            _fmt_num(runtime_sec, 2),
            clean_notes,
        ]
    )
    with open(TSV_PATH, "a", encoding="utf-8", newline="\n") as f:
        f.write(row + "\n")


# ==============================================================================
# 1. STRICTLY CAUSAL DATE-BATCHED FEATURE BUILDER
# ==============================================================================
def _load_unified_matches() -> pd.DataFrame:
    am = pd.read_parquet(OUT_DIR / "all_matches.parquet")
    am["match_date"] = pd.to_datetime(am["match_date"])
    extras = []
    for fn in [
        "mastercaller_majors_2019_2021.parquet",
        "mastercaller_eurotour_2021_2024.parquet",
        "mastercaller_worldseries.parquet",
    ]:
        fp = CACHE_DIR / fn
        if fp.exists():
            df = pd.read_parquet(fp)
            df["match_date"] = pd.to_datetime(df["match_date"])
            df["source"] = "mastercaller"
            cols = [
                "match_id",
                "source",
                "tournament",
                "year",
                "tier",
                "round",
                "match_date",
                "p1_name",
                "p1_key",
                "p1_score",
                "p1_avg",
                "p2_name",
                "p2_key",
                "p2_score",
                "p2_avg",
                "is_sets",
            ]
            extras.append(df[cols])
    if extras:
        am = pd.concat([am] + extras, ignore_index=True)

    am = am[
        am["match_date"].notna()
        & am["p1_key"].notna()
        & am["p2_key"].notna()
        & am["p1_score"].notna()
        & am["p2_score"].notna()
        & (am["p1_score"] != am["p2_score"])
        & (am["p1_key"] != am["p2_key"])
    ].copy()
    am["p1_score"] = am["p1_score"].astype(np.int32)
    am["p2_score"] = am["p2_score"].astype(np.int32)
    am["is_sets"] = am["is_sets"].fillna(False).astype(bool)
    am["year"] = am["year"].fillna(am["match_date"].dt.year).astype(np.int32)
    am["tournament"] = am["tournament"].fillna("unknown").astype(str)
    am["tier"] = am["tier"].fillna("other").astype(str)
    am["round"] = am["round"].fillna("").astype(str)

    # Deduplicate prioritizing mastercaller over dartconnect when identical match exists
    am["_pri"] = np.where(am["source"] == "mastercaller", 1, 2)
    am["_klo"] = np.minimum(am["p1_key"], am["p2_key"])
    am["_khi"] = np.maximum(am["p1_key"], am["p2_key"])
    am["_shi"] = np.maximum(am["p1_score"], am["p2_score"])
    am["_slo"] = np.minimum(am["p1_score"], am["p2_score"])
    am = (
        am.sort_values(["match_date", "_pri", "match_id"])
        .drop_duplicates(subset=["match_id"], keep="first")
        .drop_duplicates(subset=["match_date", "_klo", "_khi", "_shi", "_slo"], keep="first")
        .drop(columns=["_pri", "_klo", "_khi", "_shi", "_slo"])
        .sort_values(["match_date", "match_id"])
        .reset_index(drop=True)
    )

    # Canonical alphabetical ordering k1 < k2 (eliminates 56.3% winner-in-p1 bias!)
    swap = am["p1_key"] > am["p2_key"]
    out = pd.DataFrame(
        {
            "match_id": am["match_id"].values,
            "source": am["source"].values,
            "tournament": am["tournament"].values,
            "year": am["year"].values,
            "tier": am["tier"].values,
            "round": am["round"].values,
            "match_date": am["match_date"].values,
            "is_sets": am["is_sets"].values,
            "k1": np.where(swap, am["p2_key"], am["p1_key"]),
            "k2": np.where(swap, am["p1_key"], am["p2_key"]),
            "s1": np.where(swap, am["p2_score"], am["p1_score"]).astype(np.int32),
            "s2": np.where(swap, am["p1_score"], am["p2_score"]).astype(np.int32),
            "avg1_obs": np.where(swap, am["p2_avg"], am["p1_avg"]).astype(np.float64),
            "avg2_obs": np.where(swap, am["p1_avg"], am["p2_avg"]).astype(np.float64),
        }
    )
    assert (out["k1"] < out["k2"]).all(), "Canonical alphabetical ordering failed!"
    # Pre-match scheduled format rules (no post-match tiebreak leakage)
    is_masters_sets = (out["tournament"] == "the-masters") & (out["year"] >= 2025)
    out["is_sets"] = out["is_sets"] | is_masters_sets
    ft = np.maximum(out["s1"], out["s2"]).astype(np.int32)
    is_wm = out["tournament"] == "world-matchplay"
    ft = np.where(is_wm & (out["round"] == "Last 32"), 10, ft)
    ft = np.where(is_wm & (out["round"] == "Last 16"), 11, ft)
    ft = np.where(is_wm & (out["round"] == "Quarter-finals"), 16, ft)
    ft = np.where(is_wm & (out["round"] == "Semi-finals"), 17, ft)
    ft = np.where(is_wm & (out["round"] == "Final"), 18, ft)
    out["first_to"] = ft.astype(np.int32)
    out["is_stage"] = out["tier"].isin(STAGE_TIERS).astype(np.int8)
    out["is_dido"] = (out["tournament"] == "world-grand-prix").astype(np.int8)
    out["tournament_cluster"] = out["tournament"] + "_" + out["year"].astype(str)
    return out


def _build_causal_match_ratings(am: pd.DataFrame) -> pd.DataFrame:
    """
    Strictly date-batched (< match_date) causal ratings for every match in `am`:
      - Dual-horizon 3DA (40d fast / 200d slow -> 0.35*fast + 0.65*slow)
      - 365d match-to-match 3DA volatility (vol_sd, shrunk to 5.8)
      - Stage-vs-floor 3DA delta (stage_3da_delta, harmonic EB shrunk)
      - Causal online opponent-adjusted leg-share Elo (elo_leg)
      - Effective match count (eff_n_200) and total prior matches (n_hist)
      - Exact max_hist_date_1 / max_hist_date_2 for hard leakage verification
    """
    n = len(am)
    dates_int = am["match_date"].values.astype("datetime64[D]").astype(np.int64)
    k1_arr = am["k1"].values
    k2_arr = am["k2"].values
    s1_arr = am["s1"].values
    s2_arr = am["s2"].values
    a1_arr = am["avg1_obs"].values
    a2_arr = am["avg2_obs"].values
    stg_arr = am["is_stage"].values
    dido_arr = am["is_dido"].values
    sets_arr = am["is_sets"].values
    tier_arr = am["tier"].values

    # Output arrays
    cols_p = [
        "avg_fast",
        "avg_slow",
        "avg_skill",
        "vol_sd",
        "stage_delta",
        "elo_leg",
        "eff_n",
        "n_hist",
        "max_d",
    ]
    out_arrs = {f"{c}_{p}": np.empty(n, dtype=np.float64) for c in cols_p for p in (1, 2)}

    # Player state dictionary:
    # [f_num, f_den, s_num, s_den, v_sum, v_sq, v_den, st_num, st_den, fl_num, fl_den,
    #  elo, n_tot, last_d]
    state: Dict[str, List[float]] = {}
    ln2 = math.log(2.0)

    def _read_player(pk: str, d_cur: int, prior_3da: float) -> Tuple[float, ...]:
        st = state.get(pk)
        if st is None or st[12] <= 0.0:
            return (prior_3da, prior_3da, prior_3da, 5.8, 0.0, 0.0, 0.0, 0.0, -1e9)
        gap = float(d_cur - st[13])
        df = math.exp(-ln2 * gap / 40.0)
        ds = math.exp(-ln2 * gap / 200.0)
        dv = math.exp(-ln2 * gap / 365.0)
        de = math.exp(-ln2 * gap / 365.0)
        fn = st[0] * df
        fd = st[1] * df
        sn = st[2] * ds
        sd_ = st[3] * ds
        af = (fn + 4.0 * prior_3da) / (fd + 4.0)
        as_ = (sn + 6.0 * prior_3da) / (sd_ + 6.0)
        sk = 0.35 * af + 0.65 * as_
        vd = st[6] * dv
        if vd >= 2.0:
            mu_v = (st[4] * dv) / vd
            var_v = max(4.0, (st[5] * dv) / vd - mu_v * mu_v)
            vs = math.sqrt((vd * var_v + 12.0 * 5.8 * 5.8) / (vd + 12.0))
        else:
            vs = 5.8
        std_ = st[8] * dv
        fld_ = st[10] * dv
        if std_ > 0.0 and fld_ > 0.0:
            wh = 2.0 * std_ * fld_ / (std_ + fld_)
            sdel = ((st[7] * dv) / std_ - (st[9] * dv) / fld_) * (wh / (wh + 15.0))
        else:
            sdel = 0.0
        elo_now = st[11] * de
        return (af, as_, sk, vs, sdel, elo_now, sd_, st[12], st[13])

    # Process strictly day-by-day!
    unique_dates, start_idx = np.unique(dates_int, return_index=True)
    end_idx = np.append(start_idx[1:], n)

    for b in range(len(unique_dates)):
        d_cur = int(unique_dates[b])
        i0 = int(start_idx[b])
        i1 = int(end_idx[b])

        # STEP 1: Emit strictly causal (< d_cur) ratings for ALL matches on date d_cur
        e1_cache = np.empty(i1 - i0, dtype=np.float64)
        e2_cache = np.empty(i1 - i0, dtype=np.float64)
        for idx in range(i0, i1):
            p3 = TIER_PRIOR_3DA.get(tier_arr[idx], 83.0)
            r1 = _read_player(k1_arr[idx], d_cur, p3)
            r2 = _read_player(k2_arr[idx], d_cur, p3)
            for ci, c in enumerate(cols_p):
                out_arrs[f"{c}_1"][idx] = r1[ci]
                out_arrs[f"{c}_2"][idx] = r2[ci]
            e1_cache[idx - i0] = r1[5]
            e2_cache[idx - i0] = r2[5]

        # STEP 2: After ALL date d_cur ratings are emitted, accumulate date d_cur outcomes
        # First decay each player who played today to d_cur
        today_players = set(k1_arr[i0:i1]).union(set(k2_arr[i0:i1]))
        for pk in today_players:
            st = state.get(pk)
            if st is None:
                state[pk] = [0.0] * 13 + [float(d_cur)]
            else:
                gap = float(d_cur - st[13])
                if gap > 0.0:
                    df = math.exp(-ln2 * gap / 40.0)
                    ds = math.exp(-ln2 * gap / 200.0)
                    dv = math.exp(-ln2 * gap / 365.0)
                    st[0] *= df
                    st[1] *= df
                    st[2] *= ds
                    st[3] *= ds
                    st[4] *= dv
                    st[5] *= dv
                    st[6] *= dv
                    st[7] *= dv
                    st[8] *= dv
                    st[9] *= dv
                    st[10] *= dv
                    st[11] *= dv
                    st[13] = float(d_cur)

        # Accumulate today's matches into state
        for idx in range(i0, i1):
            p1 = k1_arr[idx]
            p2 = k2_arr[idx]
            st1 = state[p1]
            st2 = state[p2]
            is_st = int(stg_arr[idx])
            dido_off = 7.8 if int(dido_arr[idx]) == 1 else 0.0
            a1 = a1_arr[idx]
            a2 = a2_arr[idx]
            if np.isfinite(a1) and 40.0 < a1 < 135.0:
                a1c = a1 + dido_off
                st1[0] += a1c
                st1[1] += 1.0
                st1[2] += a1c
                st1[3] += 1.0
                st1[4] += a1c
                st1[5] += a1c * a1c
                st1[6] += 1.0
                if is_st:
                    st1[7] += a1c
                    st1[8] += 1.0
                else:
                    st1[9] += a1c
                    st1[10] += 1.0
            if np.isfinite(a2) and 40.0 < a2 < 135.0:
                a2c = a2 + dido_off
                st2[0] += a2c
                st2[1] += 1.0
                st2[2] += a2c
                st2[3] += 1.0
                st2[4] += a2c
                st2[5] += a2c * a2c
                st2[6] += 1.0
                if is_st:
                    st2[7] += a2c
                    st2[8] += 1.0
                else:
                    st2[9] += a2c
                    st2[10] += 1.0

            # Causal opponent-adjusted leg/win share Elo update (using pre-day e1/e2!)
            e1_pre = e1_cache[idx - i0]
            e2_pre = e2_cache[idx - i0]
            sc1 = float(s1_arr[idx])
            sc2 = float(s2_arr[idx])
            tot_sc = sc1 + sc2
            if tot_sc > 0.0:
                win1 = 1.0 if sc1 > sc2 else 0.0
                share1 = sc1 / tot_sc
                target1 = 0.25 * win1 + 0.75 * share1
                exp1 = 1.0 / (1.0 + math.exp(-(e1_pre - e2_pre)))
                w_tier = 1.6 if is_st else 1.0
                w_len = math.sqrt(min(tot_sc, 20.0) / 8.0) if not bool(sets_arr[idx]) else 1.3
                k_step = 0.14 * w_tier * w_len
                delta_e = k_step * (target1 - exp1)
                st1[11] += delta_e
                st2[11] -= delta_e

            st1[12] += 1.0
            st2[12] += 1.0

    # Hard leakage assertion: every finite max_d must be strictly < match_date
    for p in (1, 2):
        md = out_arrs[f"max_d_{p}"]
        has = md > -1e8
        if np.any(has):
            max_leak = float(np.max(md[has] - dates_int[has]))
            assert max_leak <= -1.0, f"CAUSAL LEAKAGE DETECTED in match ratings p{p}: max_leak={max_leak}"

    res = pd.DataFrame(out_arrs)
    res["max_leak_3da_days"] = np.maximum(
        np.where(res["max_d_1"] > -1e8, res["max_d_1"] - dates_int, -9999.0),
        np.where(res["max_d_2"] > -1e8, res["max_d_2"] - dates_int, -9999.0),
    )
    return res.drop(columns=["max_d_1", "max_d_2"])


def _build_causal_pbp_features(
    target_df: pd.DataFrame,
) -> Tuple[pd.DataFrame, pd.DataFrame]:
    """
    Extract strictly causal (< match_date) visit-level & leg-level checkout/scoring/hold
    features from dc_pbp_visits.parquet and match_pbp_metrics.parquet, and ALSO compute
    the observed highest checkout targets (match_max_co, p1_max_co, p2_max_co) for PBP matches.
    """
    visits = pd.read_parquet(
        CACHE_DIR / "dc_pbp_visits.parquet",
        columns=[
            "match_id",
            "leg_index",
            "turn_index",
            "is_starter",
            "player_key",
            "score_before",
            "turn_score",
            "score_after",
            "is_checkout",
            "is_checkout_attempt",
        ],
    )
    pbp_m = pd.read_parquet(
        OUT_DIR / "match_pbp_metrics.parquet",
        columns=[
            "match_id",
            "player_key",
            "match_date",
            "legs_played",
            "legs_won",
            "legs_started",
            "holds",
            "legs_received",
            "breaks",
            "n_visits",
            "n_first9",
            "sum_first9",
            "n_scoring_visits",
            "scoring_sd",
            "n_180",
            "n_140_plus",
            "co_attempts",
            "co_hits",
            "exp_co_hits",
            "co_att_ton",
            "co_hit_ton",
            "avg_darts_won",
        ],
    )
    pbp_m["match_date"] = pd.to_datetime(pbp_m["match_date"])
    pbp_m = pbp_m[pbp_m["match_date"].notna() & (pbp_m["legs_played"] > 0)].copy()

    # Track opponent remaining score before every visit cleanly
    visits = visits.sort_values(
        ["match_id", "leg_index", "turn_index", "is_starter"],
        ascending=[True, True, True, False],
    ).reset_index(drop=True)
    same_leg = (visits["match_id"] == visits["match_id"].shift(1)) & (
        visits["leg_index"] == visits["leg_index"].shift(1)
    )
    opp_rem = np.where(same_leg, visits["score_after"].shift(1).fillna(501.0), 501.0)

    sb = visits["score_before"].to_numpy(dtype=np.float64)
    sa = visits["score_after"].to_numpy(dtype=np.float64)
    is_co = visits["is_checkout"].fillna(False).to_numpy(dtype=bool)
    is_ca = visits["is_checkout_attempt"].fillna(False).to_numpy(dtype=bool)

    in_ton = (sb >= 101.0) & (sb <= 170.0)
    from_above = sb > 170.0
    drop_below_100 = from_above & (sa <= 100.0)
    land_into_ton = from_above & (sa >= 101.0) & (sa <= 170.0)

    press_ton = in_ton & (opp_rem <= 100.0)
    unpress_ton = in_ton & (opp_rem > 170.0)

    v_agg_df = pd.DataFrame(
        {
            "match_id": visits["match_id"].values,
            "player_key": visits["player_key"].values,
            "co_val": np.where(is_co, sb, 0.0),
            "co_101p": (is_co & (sb >= 101.0)).astype(np.int32),
            "co_111p": (is_co & (sb >= 111.0)).astype(np.int32),
            "co_117p": (is_co & (sb >= 117.0)).astype(np.int32),
            "co_121p": (is_co & (sb >= 121.0)).astype(np.int32),
            "co_125p": (is_co & (sb >= 125.0)).astype(np.int32),
            "co_131p": (is_co & (sb >= 131.0)).astype(np.int32),
            "n_land_ton": in_ton.astype(np.int32),
            "n_drop_below_100": drop_below_100.astype(np.int32),
            "n_from_above_finish": (drop_below_100 | land_into_ton).astype(np.int32),
            "n_press_ton_att": (press_ton & is_ca).astype(np.int32),
            "n_press_ton_hit": (press_ton & is_co).astype(np.int32),
            "n_unpress_ton_att": (unpress_ton & is_ca).astype(np.int32),
            "n_unpress_ton_hit": (unpress_ton & is_co).astype(np.int32),
            "n_unpress_layup": (unpress_ton & (~is_co) & (sa <= 40.0)).astype(np.int32),
        }
    )

    per_mp = (
        v_agg_df.groupby(["match_id", "player_key"], sort=False)
        .agg(
            max_co=("co_val", "max"),
            co_101p=("co_101p", "sum"),
            co_111p=("co_111p", "sum"),
            co_117p=("co_117p", "sum"),
            co_121p=("co_121p", "sum"),
            co_125p=("co_125p", "sum"),
            co_131p=("co_131p", "sum"),
            n_land_ton=("n_land_ton", "sum"),
            n_drop_below_100=("n_drop_below_100", "sum"),
            n_from_above_finish=("n_from_above_finish", "sum"),
            n_press_ton_att=("n_press_ton_att", "sum"),
            n_press_ton_hit=("n_press_ton_hit", "sum"),
            n_unpress_ton_att=("n_unpress_ton_att", "sum"),
            n_unpress_ton_hit=("n_unpress_ton_hit", "sum"),
            n_unpress_layup=("n_unpress_layup", "sum"),
        )
        .reset_index()
    )

    pbp_full = pbp_m.merge(per_mp, on=["match_id", "player_key"], how="left")
    fill_zero_cols = [
        "max_co",
        "co_101p",
        "co_111p",
        "co_117p",
        "co_121p",
        "co_125p",
        "co_131p",
        "n_land_ton",
        "n_drop_below_100",
        "n_from_above_finish",
        "n_press_ton_att",
        "n_press_ton_hit",
        "n_unpress_ton_att",
        "n_unpress_ton_hit",
        "n_unpress_layup",
        "co_att_ton",
        "co_hit_ton",
        "co_attempts",
        "co_hits",
        "exp_co_hits",
        "n_180",
        "n_140_plus",
        "n_scoring_visits",
        "n_first9",
        "sum_first9",
        "legs_won",
        "legs_started",
        "holds",
        "legs_received",
        "breaks",
    ]
    for c in fill_zero_cols:
        pbp_full[c] = pbp_full[c].fillna(0.0).astype(np.float64)
    pbp_full["dw_sum"] = np.where(
        pbp_full["avg_darts_won"].notna() & (pbp_full["legs_won"] > 0),
        pbp_full["avg_darts_won"] * pbp_full["legs_won"],
        0.0,
    )
    pbp_full["dw_den"] = np.where(
        pbp_full["avg_darts_won"].notna() & (pbp_full["legs_won"] > 0),
        pbp_full["legs_won"],
        0.0,
    )
    pbp_full["ssd_sum"] = np.where(
        pbp_full["scoring_sd"].notna() & (pbp_full["n_scoring_visits"] > 0),
        pbp_full["scoring_sd"] * pbp_full["n_scoring_visits"],
        0.0,
    )
    pbp_full["ssd_den"] = np.where(
        pbp_full["scoring_sd"].notna() & (pbp_full["n_scoring_visits"] > 0),
        pbp_full["n_scoring_visits"],
        0.0,
    )

    # Observed checkout targets per match (canonical k1 < k2)
    co_targets = per_mp[["match_id", "player_key", "max_co"]].copy()

    # Daily player PBP aggregates for fast O(N) causal decay
    agg_cols = [
        "legs_played",
        "legs_won",
        "legs_started",
        "holds",
        "legs_received",
        "breaks",
        "co_attempts",
        "co_hits",
        "exp_co_hits",
        "co_att_ton",
        "co_hit_ton",
        "co_101p",
        "co_117p",
        "co_121p",
        "co_125p",
        "n_land_ton",
        "n_drop_below_100",
        "n_from_above_finish",
        "n_press_ton_att",
        "n_press_ton_hit",
        "n_unpress_ton_att",
        "n_unpress_ton_hit",
        "n_unpress_layup",
        "n_180",
        "n_140_plus",
        "n_scoring_visits",
        "n_first9",
        "sum_first9",
        "dw_sum",
        "dw_den",
        "ssd_sum",
        "ssd_den",
    ]
    pbp_daily = (
        pbp_full.groupby(["player_key", "match_date"], sort=True)[agg_cols]
        .sum()
        .reset_index()
    )
    pbp_daily["d_int"] = pbp_daily["match_date"].values.astype("datetime64[D]").astype(np.int64)

    # Collect unique (player_key, match_date) queries needed across target_df
    q_df = pd.concat(
        [
            target_df[["k1", "match_date"]].rename(columns={"k1": "player_key"}),
            target_df[["k2", "match_date"]].rename(columns={"k2": "player_key"}),
        ],
        ignore_index=True,
    ).drop_duplicates()
    q_df["d_int"] = q_df["match_date"].values.astype("datetime64[D]").astype(np.int64)
    q_df = q_df.sort_values(["player_key", "d_int"]).reset_index(drop=True)

    # Group daily PBP history by player_key
    hist_by_p: Dict[str, Tuple[np.ndarray, np.ndarray]] = {}
    for pk, g in pbp_daily.groupby("player_key", sort=False):
        hist_by_p[pk] = (
            g["d_int"].to_numpy(dtype=np.int64),
            g[agg_cols].to_numpy(dtype=np.float64),
        )

    feat_names = [
        "pbp_wl",
        "cva_eb",
        "ton_co_pct_eb",
        "q_101p_eb",
        "q_117p_eb",
        "q_121p_eb",
        "q_125p_eb",
        "land_ton_rate_eb",
        "skip_ton_share_eb",
        "press_ton_pct_eb",
        "unpress_layup_eb",
        "f9_eb",
        "ssd_eb",
        "r180_eb",
        "r140_eb",
        "dw_eb",
        "hold_eb",
        "break_eb",
        "max_pbp_d",
    ]
    nq = len(q_df)
    q_out = np.empty((nq, len(feat_names)), dtype=np.float64)
    ln2 = math.log(2.0)
    hl = 300.0  # 300-day structural trait decay (proven optimal for CVA/finishing)

    col_idx = {c: i for i, c in enumerate(agg_cols)}
    c_lp = col_idx["legs_played"]
    c_lw = col_idx["legs_won"]
    c_ls = col_idx["legs_started"]
    c_ho = col_idx["holds"]
    c_lr = col_idx["legs_received"]
    c_br = col_idx["breaks"]
    c_ca = col_idx["co_attempts"]
    c_ch = col_idx["co_hits"]
    c_ce = col_idx["exp_co_hits"]
    c_ta = col_idx["co_att_ton"]
    c_th = col_idx["co_hit_ton"]
    c_101 = col_idx["co_101p"]
    c_117 = col_idx["co_117p"]
    c_121 = col_idx["co_121p"]
    c_125 = col_idx["co_125p"]
    c_lt = col_idx["n_land_ton"]
    c_db = col_idx["n_drop_below_100"]
    c_fa = col_idx["n_from_above_finish"]
    c_pa = col_idx["n_press_ton_att"]
    c_ph = col_idx["n_press_ton_hit"]
    c_ua = col_idx["n_unpress_ton_att"]
    c_ul = col_idx["n_unpress_layup"]
    c_180 = col_idx["n_180"]
    c_140 = col_idx["n_140_plus"]
    c_sv = col_idx["n_scoring_visits"]
    c_nf9 = col_idx["n_first9"]
    c_sf9 = col_idx["sum_first9"]
    c_dws = col_idx["dw_sum"]
    c_dwd = col_idx["dw_den"]
    c_sds = col_idx["ssd_sum"]
    c_sdd = col_idx["ssd_den"]

    defaults = np.array(
        [
            0.0,    # pbp_wl
            0.0,    # cva_eb
            0.085,  # ton_co_pct_eb
            0.100,  # q_101p_eb
            0.056,  # q_117p_eb
            0.044,  # q_121p_eb
            0.033,  # q_125p_eb
            1.15,   # land_ton_rate_eb (per leg)
            0.35,   # skip_ton_share_eb
            0.098,  # press_ton_pct_eb
            0.395,  # unpress_layup_eb
            96.0,   # f9_eb
            35.0,   # ssd_eb
            0.22,   # r180_eb
            0.16,   # r140_eb
            15.5,   # dw_eb
            0.60,   # hold_eb
            0.40,   # break_eb
            -1e9,   # max_pbp_d
        ],
        dtype=np.float64,
    )

    # Walk each player's queries in ascending date order (strictly < d_cur)
    q_pk = q_df["player_key"].values
    q_d = q_df["d_int"].values
    p_starts = np.r_[0, np.flatnonzero(q_pk[1:] != q_pk[:-1]) + 1]
    p_ends = np.r_[p_starts[1:], nq]

    n_ac = len(agg_cols)
    for pi in range(len(p_starts)):
        s0 = int(p_starts[pi])
        s1 = int(p_ends[pi])
        pk = q_pk[s0]
        h = hist_by_p.get(pk)
        if h is None:
            q_out[s0:s1] = defaults
            continue
        hd, hm = h
        nh = len(hd)
        acc = np.zeros(n_ac, dtype=np.float64)
        has_any = False
        last_d = int(hd[0])
        max_seen = -1e9
        j = 0
        for qi in range(s0, s1):
            d_cur = int(q_d[qi])
            while j < nh and int(hd[j]) < d_cur:
                if has_any:
                    gap = float(int(hd[j]) - last_d)
                    if gap > 0.0:
                        acc *= math.exp(-ln2 * gap / hl)
                acc += hm[j]
                has_any = True
                last_d = int(hd[j])
                max_seen = float(last_d)
                j += 1
            if not has_any:
                q_out[qi] = defaults
            else:
                gap_t = float(d_cur - last_d)
                v = acc * math.exp(-ln2 * gap_t / hl) if gap_t > 0.0 else acc
                wl = v[c_lp]
                wlw = v[c_lw]
                q_out[qi, 0] = wl
                q_out[qi, 1] = (v[c_ch] - v[c_ce]) / (v[c_ca] + 100.0)
                q_out[qi, 2] = (v[c_th] + 25.0 * 0.085) / (v[c_ta] + 25.0)
                q_out[qi, 3] = (v[c_101] + 40.0 * 0.100) / (wlw + 40.0)
                q_out[qi, 4] = (v[c_117] + 50.0 * 0.056) / (wlw + 50.0)
                q_out[qi, 5] = (v[c_121] + 50.0 * 0.044) / (wlw + 50.0)
                q_out[qi, 6] = (v[c_125] + 50.0 * 0.033) / (wlw + 50.0)
                q_out[qi, 7] = (v[c_lt] + 25.0 * 1.15) / (wl + 25.0)
                q_out[qi, 8] = (v[c_db] + 25.0 * 0.35) / (v[c_fa] + 25.0)
                q_out[qi, 9] = (v[c_ph] + 20.0 * 0.098) / (v[c_pa] + 20.0)
                q_out[qi, 10] = (v[c_ul] + 20.0 * 0.395) / (v[c_ua] + 20.0)
                q_out[qi, 11] = (v[c_sf9] + 30.0 * 96.0) / (v[c_nf9] + 30.0)
                q_out[qi, 12] = (v[c_sds] + 80.0 * 35.0) / (v[c_sdd] + 80.0)
                q_out[qi, 13] = (v[c_180] + 50.0 * 0.22) / (wl + 50.0)
                q_out[qi, 14] = (v[c_140] + 80.0 * 0.16) / (v[c_sv] + 80.0)
                q_out[qi, 15] = (v[c_dws] + 25.0 * 15.5) / (v[c_dwd] + 25.0)
                q_out[qi, 16] = (v[c_ho] + 30.0 * 0.60) / (v[c_ls] + 30.0)
                q_out[qi, 17] = (v[c_br] + 30.0 * 0.40) / (v[c_lr] + 30.0)
                q_out[qi, 18] = max_seen

    # Hard leakage assertion on PBP features
    has_p = q_out[:, 18] > -1e8
    if np.any(has_p):
        max_pbp_leak = float(np.max(q_out[has_p, 18] - q_d[has_p]))
        assert max_pbp_leak <= -1.0, f"CAUSAL LEAKAGE DETECTED in PBP features: max_leak={max_pbp_leak}"

    q_feat = pd.DataFrame(q_out[:, :18], columns=feat_names[:18])
    q_feat["player_key"] = q_df["player_key"].values
    q_feat["match_date"] = q_df["match_date"].values
    q_feat["max_pbp_leak_d"] = np.where(has_p, q_out[:, 18] - q_d, -9999.0)
    return q_feat, co_targets


def build_and_cache_datasets(force: bool = False) -> Tuple[pd.DataFrame, pd.DataFrame]:
    if not force and CO_CACHE.exists() and HCAP_CACHE.exists():
        return pd.read_parquet(CO_CACHE), pd.read_parquet(HCAP_CACHE)

    t0 = time.time()
    print("[build] Loading unified match archive (2018-2026)...")
    am = _load_unified_matches()
    print(f"[build] Unified matches: {len(am):,} (canonical k1 < k2 verified)")

    print("[build] Computing strictly date-batched causal 3DA/Elo/volatility ratings...")
    rat = _build_causal_match_ratings(am)
    full = pd.concat([am, rat], axis=1)

    # Filter to valid leg-format window for Target B (2022-01-01..2026-12-31, first_to >= 4)
    # Exclude World Matchplay matches that went into win-by-2 overtime beyond scheduled first_to
    # (only ~15 matches) so every match has exact terminal states in 2 * first_to
    hcap_df = full[
        (~full["is_sets"])
        & (full["match_date"] >= pd.Timestamp("2022-01-01"))
        & (full["match_date"] <= HOLDOUT_END)
        & (full["first_to"] >= 4)
        & (full["first_to"] <= 18)
        & (np.maximum(full["s1"], full["s2"]) == full["first_to"])
        & (np.minimum(full["s1"], full["s2"]) < full["first_to"])
    ].copy().reset_index(drop=True)

    # Extract causal PBP features + observed checkout targets
    print("[build] Computing strictly date-batched causal PBP visit & checkout-pressure features...")
    # Query PBP features for all matches in 2024..2026 (where PBP history exists)
    pbp_query_df = full[
        (full["match_date"] >= pd.Timestamp("2024-01-01"))
        & (full["match_date"] <= HOLDOUT_END)
    ][["k1", "k2", "match_date"]].copy()
    q_feat, co_targets = _build_causal_pbp_features(pbp_query_df)

    # Merge PBP features into hcap_df (left join; pre-2024 matches get clean defaults)
    p1_cols = {c: f"{c}_1" for c in q_feat.columns if c not in ("player_key", "match_date")}
    p2_cols = {c: f"{c}_2" for c in q_feat.columns if c not in ("player_key", "match_date")}

    def _attach_pbp(df: pd.DataFrame) -> pd.DataFrame:
        m = df.merge(
            q_feat.rename(columns={"player_key": "k1", **p1_cols}),
            on=["k1", "match_date"],
            how="left",
        ).merge(
            q_feat.rename(columns={"player_key": "k2", **p2_cols}),
            on=["k2", "match_date"],
            how="left",
        )
        defaults_map = {
            "pbp_wl": 0.0,
            "cva_eb": 0.0,
            "ton_co_pct_eb": 0.085,
            "q_101p_eb": 0.100,
            "q_117p_eb": 0.056,
            "q_121p_eb": 0.044,
            "q_125p_eb": 0.033,
            "land_ton_rate_eb": 1.15,
            "skip_ton_share_eb": 0.35,
            "press_ton_pct_eb": 0.098,
            "unpress_layup_eb": 0.395,
            "f9_eb": 96.0,
            "ssd_eb": 35.0,
            "r180_eb": 0.22,
            "r140_eb": 0.16,
            "dw_eb": 15.5,
            "hold_eb": 0.60,
            "break_eb": 0.40,
            "max_pbp_leak_d": -9999.0,
        }
        for base, val in defaults_map.items():
            for p in (1, 2):
                col = f"{base}_{p}"
                m[col] = m[col].fillna(val).astype(np.float64)
        return m

    hcap_df = _attach_pbp(hcap_df)

    # Target A dataset: all PBP matches with exact observed checkouts (2024..2026, first_to >= 3)
    co_m = (
        co_targets.groupby("match_id", sort=False)["max_co"]
        .max()
        .rename("match_max_co")
        .reset_index()
    )
    co_df = (
        full[
            (~full["is_sets"])
            & (full["match_date"] >= pd.Timestamp("2024-01-01"))
            & (full["match_date"] <= HOLDOUT_END)
            & (full["first_to"] >= 3)
            & (full["first_to"] <= 18)
            & (np.maximum(full["s1"], full["s2"]) == full["first_to"])
        ]
        .merge(co_m, on="match_id", how="inner")
        .merge(
            co_targets.rename(columns={"player_key": "k1", "max_co": "p1_max_co"}),
            on=["match_id", "k1"],
            how="left",
        )
        .merge(
            co_targets.rename(columns={"player_key": "k2", "max_co": "p2_max_co"}),
            on=["match_id", "k2"],
            how="left",
        )
    )
    co_df["p1_max_co"] = co_df["p1_max_co"].fillna(0.0).astype(np.float64)
    co_df["p2_max_co"] = co_df["p2_max_co"].fillna(0.0).astype(np.float64)
    co_df["match_max_co"] = np.maximum(
        co_df["match_max_co"].astype(np.float64),
        np.maximum(co_df["p1_max_co"], co_df["p2_max_co"]),
    )
    co_df = _attach_pbp(co_df).sort_values(["match_date", "match_id"]).reset_index(drop=True)

    # Final leakage assertions
    assert (co_df["k1"] < co_df["k2"]).all()
    assert (hcap_df["k1"] < hcap_df["k2"]).all()
    assert float(co_df["max_leak_3da_days"].max()) <= -1.0
    assert float(co_df["max_pbp_leak_d_1"].max()) <= -1.0
    assert float(co_df["max_pbp_leak_d_2"].max()) <= -1.0
    assert float(hcap_df["max_leak_3da_days"].max()) <= -1.0
    assert float(hcap_df["max_pbp_leak_d_1"].max()) <= -1.0
    assert float(hcap_df["max_pbp_leak_d_2"].max()) <= -1.0

    # Drop observed post-match 3DA so no model can ever touch them
    drop_obs = ["avg1_obs", "avg2_obs"]
    co_df = co_df.drop(columns=drop_obs)
    hcap_df = hcap_df.drop(columns=drop_obs)

    co_df.to_parquet(CO_CACHE, index=False)
    hcap_df.to_parquet(HCAP_CACHE, index=False)
    print(
        f"[build] Done in {time.time() - t0:.1f}s | "
        f"Target A (CO): {len(co_df):,} matches "
        f"(train={int((co_df['match_date'] < HOLDOUT_START).sum()):,}, "
        f"oos={int((co_df['match_date'] >= HOLDOUT_START).sum()):,}) | "
        f"Target B (HCAP): {len(hcap_df):,} matches "
        f"(train={int((hcap_df['match_date'] < HOLDOUT_START).sum()):,}, "
        f"oos={int((hcap_df['match_date'] >= HOLDOUT_START).sum()):,})"
    )
    return co_df, hcap_df


# ==============================================================================
# 2. EXACT VECTORIZED DP LEG-SCORELINE & MARKOV MOMENTUM ENGINES
# ==============================================================================
def dp_leg_scorelines_batch(
    ph1: np.ndarray,
    ph2: np.ndarray,
    pb1: np.ndarray,
    first_to: int,
) -> np.ndarray:
    """
    Exact forward DP for alternating-throw first-to-F leg race.
    Returns shape (N, 2*F):
      columns 0..F-1   : P1 wins (F, 0), (F, 1), ..., (F, F-1)
      columns F..2*F-1 : P2 wins (0, F), (1, F), ..., (F-1, F)
    """
    F = int(first_to)
    n = len(ph1)
    p_brk1 = 1.0 - ph2

    def _solve(p1_starts: bool) -> np.ndarray:
        dp = np.zeros((F + 1, F + 1, n), dtype=np.float64)
        dp[0, 0] = 1.0
        for l1 in range(F):
            for l2 in range(F):
                mass = dp[l1, l2]
                if ((l1 + l2) % 2 == 0) == p1_starts:
                    p = ph1
                else:
                    p = p_brk1
                dp[l1 + 1, l2] += mass * p
                dp[l1, l2 + 1] += mass * (1.0 - p)
        out = np.empty((n, 2 * F), dtype=np.float64)
        for l in range(F):
            out[:, l] = dp[F, l]
            out[:, F + l] = dp[l, F]
        return out

    res = pb1[:, None] * _solve(True) + (1.0 - pb1[:, None]) * _solve(False)
    res = np.maximum(res, 1e-15)
    res /= res.sum(axis=1, keepdims=True)
    return res


def dp_leg_scorelines_markov_batch(
    b0_1: np.ndarray,
    b0_2: np.ndarray,
    eta_1: np.ndarray,
    eta_2: np.ndarray,
    pb1: np.ndarray,
    gamma_mom: float,
    first_to: int,
) -> np.ndarray:
    """
    Exact 2-state Markov leg-momentum forward DP for first-to-F leg race.
    State tracks (l1, l2, prev_winner in {1, 2}):
      - If P1 won previous leg: leg logit shifts by +gamma_mom
      - If P2 won previous leg: leg logit shifts by -gamma_mom
    """
    F = int(first_to)
    n = len(eta_1)
    ph1_0 = expit(b0_1 + eta_1)
    pb1_0 = 1.0 - expit(b0_2 - eta_2)

    ph1_w1 = expit(b0_1 + eta_1 + gamma_mom)
    pb1_w1 = 1.0 - expit(b0_2 - eta_2 - gamma_mom)

    ph1_w2 = expit(b0_1 + eta_1 - gamma_mom)
    pb1_w2 = 1.0 - expit(b0_2 - eta_2 + gamma_mom)

    def _solve(p1_starts: bool) -> np.ndarray:
        dp1 = np.zeros((F + 1, F + 1, n), dtype=np.float64)  # prev winner = P1
        dp2 = np.zeros((F + 1, F + 1, n), dtype=np.float64)  # prev winner = P2
        p0 = ph1_0 if p1_starts else pb1_0
        dp1[1, 0] = p0
        dp2[0, 1] = 1.0 - p0
        for l1 in range(F):
            for l2 in range(F):
                if l1 == 0 and l2 == 0:
                    continue
                p1_srv = ((l1 + l2) % 2 == 0) == p1_starts
                m1 = dp1[l1, l2]
                m2 = dp2[l1, l2]
                pw1 = ph1_w1 if p1_srv else pb1_w1
                pw2 = ph1_w2 if p1_srv else pb1_w2
                dp1[l1 + 1, l2] += m1 * pw1 + m2 * pw2
                dp2[l1, l2 + 1] += m1 * (1.0 - pw1) + m2 * (1.0 - pw2)
        out = np.empty((n, 2 * F), dtype=np.float64)
        for l in range(F):
            out[:, l] = dp1[F, l] + dp2[F, l]
            out[:, F + l] = dp1[l, F] + dp2[l, F]
        return out

    res = pb1[:, None] * _solve(True) + (1.0 - pb1[:, None]) * _solve(False)
    res = np.maximum(res, 1e-15)
    res /= res.sum(axis=1, keepdims=True)
    return res


def predict_scorelines_by_ft(
    ft_arr: np.ndarray,
    b0_1: np.ndarray,
    b0_2: np.ndarray,
    eta_hold1: np.ndarray,
    eta_hold2: np.ndarray,
    sigma_match: np.ndarray,
    bull_slope: float = 0.0,
    gamma_mom: float = 0.0,
    tail_mix_w: float = 0.0,
    tail_scale: float = 1.8,
) -> Dict[int, Tuple[np.ndarray, np.ndarray]]:
    """
    Compute exact Gauss-Hermite integrated scoreline PMFs grouped by first_to.
    Supports:
      - Asymmetric hold/break predictors (b0_1, b0_2, eta_hold1, eta_hold2)
      - Heteroscedastic per-match sigma_match
      - Optional 2-state Markov leg momentum (gamma_mom != 0)
      - Optional heavy-tailed 2-component normal scale mixture (tail_mix_w > 0)
      - Optional skill-tilted bull-off probability (bull_slope != 0)
    Returns dict: ft -> (row_indices, probs [n_ft, 2*ft])
    """
    out: Dict[int, Tuple[np.ndarray, np.ndarray]] = {}
    unique_fts = np.unique(ft_arr)

    if tail_mix_w > 1e-6:
        # Preserve total variance while adding heavy tails:
        # (1 - w) * s1^2 + w * (tail_scale * s1)^2 = 1
        s_core = 1.0 / math.sqrt((1.0 - tail_mix_w) + tail_mix_w * (tail_scale**2))
        s_tail = tail_scale * s_core
        z_nodes = np.concatenate([GH_Z7 * s_core, GH_Z7 * s_tail])
        w_nodes = np.concatenate([GH_W7 * (1.0 - tail_mix_w), GH_W7 * tail_mix_w])
    else:
        z_nodes = GH_Z7
        w_nodes = GH_W7

    k_gh = len(z_nodes)
    use_gh = bool(np.any(sigma_match > 1e-6))

    for ft in unique_fts:
        idx = np.flatnonzero(ft_arr == ft)
        n_f = len(idx)
        if not use_gh:
            e1 = eta_hold1[idx]
            e2 = eta_hold2[idx]
            b1 = b0_1[idx]
            b2 = b0_2[idx]
            pb = (
                np.clip(expit(bull_slope * 0.5 * (e1 + e2)), 0.40, 0.60)
                if abs(bull_slope) > 1e-8
                else np.full(n_f, 0.5, dtype=np.float64)
            )
            if abs(gamma_mom) > 1e-6:
                pmf = dp_leg_scorelines_markov_batch(b1, b2, e1, e2, pb, gamma_mom, int(ft))
            else:
                pmf = dp_leg_scorelines_batch(expit(b1 + e1), expit(b2 - e2), pb, int(ft))
            out[int(ft)] = (idx, pmf)
            continue

        # Vectorize across (k_gh, n_f)
        b1_rep = np.tile(b0_1[idx], k_gh)
        b2_rep = np.tile(b0_2[idx], k_gh)
        sig_rep = np.tile(sigma_match[idx], k_gh)
        z_rep = np.repeat(z_nodes, n_f)
        shock = sig_rep * z_rep
        e1_rep = np.tile(eta_hold1[idx], k_gh) + shock
        e2_rep = np.tile(eta_hold2[idx], k_gh) + shock
        pb_rep = (
            np.clip(expit(bull_slope * 0.5 * (e1_rep + e2_rep)), 0.40, 0.60)
            if abs(bull_slope) > 1e-8
            else np.full(n_f * k_gh, 0.5, dtype=np.float64)
        )
        if abs(gamma_mom) > 1e-6:
            pmf_all = dp_leg_scorelines_markov_batch(
                b1_rep, b2_rep, e1_rep, e2_rep, pb_rep, gamma_mom, int(ft)
            )
        else:
            pmf_all = dp_leg_scorelines_batch(
                expit(b1_rep + e1_rep), expit(b2_rep - e2_rep), pb_rep, int(ft)
            )
        pmf_3d = pmf_all.reshape(k_gh, n_f, 2 * int(ft))
        pmf = np.tensordot(w_nodes, pmf_3d, axes=(0, 0))
        pmf = np.maximum(pmf, 1e-15)
        pmf /= pmf.sum(axis=1, keepdims=True)
        out[int(ft)] = (idx, pmf)
    return out


# ==============================================================================
# 3. TARGET A: HIGHEST CHECKOUT O/U EVALUATION & HYPOTHESES
# ==============================================================================
def eval_checkout_predictions(
    df: pd.DataFrame,
    p_match: np.ndarray,
    p_p1: np.ndarray,
    p_p2: np.ndarray,
) -> Dict[str, Any]:
    """
    Evaluate Target A predictions:
      p_match: (N, 10) for MATCH_CO_LINES [100.5, 110.5, 116.5, 120.5, 124.5, 130.5, 135.5, 140.5, 150.5, 159.5]
      p_p1   : (N, 6) for PLAYER_CO_LINES [99.5, 105.5, 116.5, 124.5, 130.5, 140.5]
      p_p2   : (N, 6) for PLAYER_CO_LINES [99.5, 105.5, 116.5, 124.5, 130.5, 140.5]
    Strictly proper primary metric:
      high_co_joint_ll = mean_match_ou_ll + mean_player_ou_ll
    """
    n = len(df)
    assert p_match.shape == (n, len(MATCH_CO_LINES))
    assert p_p1.shape == (n, len(PLAYER_CO_LINES))
    assert p_p2.shape == (n, len(PLAYER_CO_LINES))
    assert np.all(np.isfinite(p_match)) and np.all((p_match > 0.0) & (p_match < 1.0))
    assert np.all(np.isfinite(p_p1)) and np.all((p_p1 > 0.0) & (p_p1 < 1.0))
    assert np.all(np.isfinite(p_p2)) and np.all((p_p2 > 0.0) & (p_p2 < 1.0))
    # Monotonicity check across thresholds
    assert np.all(np.diff(p_match, axis=1) <= 1e-9), "Non-monotonic match checkout O/U probs!"
    assert np.all(np.diff(p_p1, axis=1) <= 1e-9), "Non-monotonic P1 checkout O/U probs!"
    assert np.all(np.diff(p_p2, axis=1) <= 1e-9), "Non-monotonic P2 checkout O/U probs!"

    y_m = (df["match_max_co"].to_numpy()[:, None] > MATCH_CO_LINES[None, :]).astype(np.float64)
    y_1 = (df["p1_max_co"].to_numpy()[:, None] > PLAYER_CO_LINES[None, :]).astype(np.float64)
    y_2 = (df["p2_max_co"].to_numpy()[:, None] > PLAYER_CO_LINES[None, :]).astype(np.float64)

    ll_m_mat = binary_ll(y_m, p_match)
    ll_1_mat = binary_ll(y_1, p_p1)
    ll_2_mat = binary_ll(y_2, p_p2)

    ll_m_per_row = ll_m_mat.mean(axis=1)
    ll_p_per_row = 0.5 * (ll_1_mat.mean(axis=1) + ll_2_mat.mean(axis=1))
    joint_per_row = ll_m_per_row + ll_p_per_row

    core_ll_per_row = ll_m_mat[:, CORE_CO_IDX].mean(axis=1)
    brier_m = ((p_match - y_m) ** 2).mean()
    brier_p = 0.5 * (((p_p1 - y_1) ** 2).mean() + ((p_p2 - y_2) ** 2).mean())

    # Per-line LL diagnostics
    line_lls = {f"{MATCH_CO_LINES[j]:.1f}": float(ll_m_mat[:, j].mean()) for j in range(len(MATCH_CO_LINES))}

    return {
        "joint_ll": float(joint_per_row.mean()),
        "match_ou_ll": float(ll_m_per_row.mean()),
        "core_ou_ll": float(core_ll_per_row.mean()),
        "player_ou_ll": float(ll_p_per_row.mean()),
        "brier": float(0.5 * (brier_m + brier_p)),
        "joint_per_row": joint_per_row,
        "match_per_row": ll_m_per_row,
        "core_per_row": core_ll_per_row,
        "player_per_row": ll_p_per_row,
        "line_lls": line_lls,
    }


def _swap_df_players(df: pd.DataFrame) -> pd.DataFrame:
    """Swap all *_1 and *_2 columns (plus k1/k2, s1/s2) to test exact player symmetry."""
    sw = df.copy()
    cols = list(df.columns)
    for c in cols:
        if c.endswith("_1") and (c[:-2] + "_2") in df.columns:
            c2 = c[:-2] + "_2"
            sw[c] = df[c2].values
            sw[c2] = df[c].values
    if "p1_max_co" in df.columns and "p2_max_co" in df.columns:
        sw["p1_max_co"] = df["p2_max_co"].values
        sw["p2_max_co"] = df["p1_max_co"].values
    if "s1" in df.columns and "s2" in df.columns:
        sw["s1"] = df["s2"].values
        sw["s2"] = df["s1"].values
    if "k1" in df.columns and "k2" in df.columns:
        sw["k1"] = df["k2"].values
        sw["k2"] = df["k1"].values
    return sw


def _compute_co_feature_matrices(df: pd.DataFrame, feat_spec: List[str]) -> Tuple[np.ndarray, np.ndarray]:
    """Build symmetric player-1 and player-2 feature matrices (N, P) for Target A."""
    n = len(df)
    avg1 = df["avg_skill_1"].to_numpy()
    avg2 = df["avg_skill_2"].to_numpy()
    eta = 0.088 * (avg1 - avg2)
    is_stg = df["is_stage"].to_numpy(dtype=np.float64)
    log_ft = np.log(np.maximum(df["first_to"].to_numpy(dtype=np.float64), 3.0) / 6.0)
    ev1 = df["pbp_wl_1"].to_numpy() / (df["pbp_wl_1"].to_numpy() + 30.0)
    ev2 = df["pbp_wl_2"].to_numpy() / (df["pbp_wl_2"].to_numpy() + 30.0)

    def _side(i: int) -> np.ndarray:
        j = 2 if i == 1 else 1
        ai = df[f"avg_skill_{i}"].to_numpy()
        aj = df[f"avg_skill_{j}"].to_numpy()
        evi = ev1 if i == 1 else ev2
        evj = ev2 if i == 1 else ev1
        etai = eta if i == 1 else -eta
        cols = []
        for nm in feat_spec:
            if nm == "avg_own":
                cols.append((ai - 88.0) / 8.0)
            elif nm == "avg_own_sq":
                z = np.clip((ai - 88.0) / 8.0, -3.5, 3.5)
                cols.append(z * z - 1.0)
            elif nm == "cva_own":
                cols.append(evi * df[f"cva_eb_{i}"].to_numpy() / 0.03)
            elif nm == "ton_co_pct_own":
                cols.append(evi * (df[f"ton_co_pct_eb_{i}"].to_numpy() - 0.085) / 0.025)
            elif nm == "q101_own":
                cols.append(evi * (np.log(np.maximum(df[f"q_101p_eb_{i}"].to_numpy(), 0.01)) - math.log(0.100)) / 0.35)
            elif nm == "q121_own":
                cols.append(evi * (np.log(np.maximum(df[f"q_121p_eb_{i}"].to_numpy(), 0.005)) - math.log(0.044)) / 0.35)
            elif nm == "land_ton_own":
                cols.append(evi * (df[f"land_ton_rate_eb_{i}"].to_numpy() - 0.69) / 0.14)
            elif nm == "skip_ton_own":
                cols.append(evi * (df[f"skip_ton_share_eb_{i}"].to_numpy() - 0.35) / 0.08)
            elif nm == "f9_gap_own":
                cols.append(evi * ((df[f"f9_eb_{i}"].to_numpy() - ai) - 8.0) / 4.0)
            elif nm == "r140_own":
                cols.append(evi * (df[f"r140_eb_{i}"].to_numpy() - 0.16) / 0.05)
            elif nm == "r180_own":
                cols.append(evi * (df[f"r180_eb_{i}"].to_numpy() - 0.22) / 0.10)
            elif nm == "ssd_own":
                cols.append(evi * (df[f"ssd_eb_{i}"].to_numpy() - 35.0) / 3.0)
            elif nm == "dw_own":
                cols.append(evi * (df[f"dw_eb_{i}"].to_numpy() - 15.5) / 1.0)
            elif nm == "opp_avg":
                cols.append((aj - 88.0) / 8.0)
            elif nm == "opp_dw":
                cols.append(evj * (df[f"dw_eb_{j}"].to_numpy() - 15.5) / 1.0)
            elif nm == "opp_f9":
                cols.append(evj * (df[f"f9_eb_{j}"].to_numpy() - 96.0) / 8.0)
            elif nm == "opp_cva":
                cols.append(evj * df[f"cva_eb_{j}"].to_numpy() / 0.03)
            elif nm == "press_ton_own":
                cols.append(evi * (df[f"press_ton_pct_eb_{i}"].to_numpy() - 0.098) / 0.03)
            elif nm == "unpress_layup_own":
                cols.append(evi * (df[f"unpress_layup_eb_{i}"].to_numpy() - 0.395) / 0.06)
            elif nm == "eta_signed":
                cols.append(np.clip(etai, -3.0, 3.0))
            elif nm == "eta_abs":
                cols.append(np.minimum(np.abs(etai), 3.0))
            elif nm == "is_stage":
                cols.append(is_stg)
            elif nm == "log_ft":
                cols.append(log_ft)
            elif nm == "vol_own":
                cols.append((df[f"vol_sd_{i}"].to_numpy() - 5.8) / 1.0)
            else:
                raise ValueError(f"Unknown checkout feature: {nm}")
        return np.column_stack(cols) if cols else np.zeros((n, 0), dtype=np.float64)

    return _side(1), _side(2)


def _predict_ev_checkout_probs(
    df: pd.DataFrame,
    params: Dict[str, Any],
    dp_cache: Optional[Dict[int, Tuple[np.ndarray, np.ndarray, np.ndarray, np.ndarray]]] = None,
) -> Tuple[np.ndarray, np.ndarray, np.ndarray]:
    """
    Exact Extreme-Value PGF Checkout Model:
      For each threshold T, per-leg-won hazard h_p(T) = exp(alpha_T + X_p @ w + tail_slope_T * Z_p)
      Exact survival over DP scoreline distribution P(L1, L2 | node k):
        P(Match Max CO <= T) = sum_k w_k * sum_s P(L1_s, L2_s | k) * S(h1(T, k)*L1_s + h2(T, k)*L2_s)
        P(P1 Max CO <= T)    = sum_k w_k * sum_s P(L1_s, L2_s | k) * S(h1(T, k)*L1_s)
      where S(x) = exp(-x) (exact Poisson/EV) or (1 + x / r)^(-r) (Gamma-frailty dispersion).
    """
    n = len(df)
    mode = params["mode"]

    if mode == "pooled_ev_baseline":
        # Format-only equal-player DP expected legs E[L0(FT)] with constant q0(T)
        ft_arr = df["first_to"].to_numpy(dtype=np.int32)
        h_m = np.exp(params["alpha_m"])  # (6,)
        h_p = np.exp(params["alpha_p"])  # (3,)
        el_map = params["el0_map"]
        el_tot = np.array([el_map[int(f)] for f in ft_arr], dtype=np.float64)
        p_m = 1.0 - np.exp(-el_tot[:, None] * h_m[None, :])
        p_1 = 1.0 - np.exp(-(0.5 * el_tot)[:, None] * h_p[None, :])
        p_2 = p_1.copy()
        return clip_p(p_m), clip_p(p_1), clip_p(p_2)

    feat_spec = params["features"]
    w = np.asarray(params["w"], dtype=np.float64)
    # Parameterize threshold intercepts with guaranteed monotonic decrease:
    # alpha_m[0] = a0, alpha_m[j] = alpha_m[j-1] - exp(d_j)
    alpha_m = np.asarray(params["alpha_m"], dtype=np.float64)  # (6,)
    alpha_p = np.asarray(params["alpha_p"], dtype=np.float64)  # (3,)

    # Optional threshold-varying slope on avg_own (non-proportional tail slope)
    tail_beta_avg = float(params.get("tail_beta_avg", 0.0))
    gamma_form = float(params.get("gamma_form", 0.0))
    inv_r = float(params.get("inv_r", 0.0))  # 1/r >= 0; 0 => exact exp(-x)

    X1, X2 = _compute_co_feature_matrices(df, feat_spec)
    lin1 = X1 @ w if len(w) > 0 else np.zeros(n, dtype=np.float64)
    lin2 = X2 @ w if len(w) > 0 else np.zeros(n, dtype=np.float64)

    avg1_z = (df["avg_skill_1"].to_numpy() - 88.0) / 8.0
    avg2_z = (df["avg_skill_2"].to_numpy() - 88.0) / 8.0
    t_m_z = (MATCH_CO_LINES - 116.5) / 15.0  # (6,)
    t_p_z = (PLAYER_CO_LINES - 105.5) / 15.0  # (3,)

    # Build or reuse DP scoreline distribution per GH node
    b0 = float(params.get("b0", 0.45))
    eta_slope = float(params.get("eta_slope", 0.088))
    msd = float(params.get("msd", 0.25))

    if dp_cache is None:
        ft_arr = df["first_to"].to_numpy(dtype=np.int32)
        eta_v = eta_slope * (df["avg_skill_1"].to_numpy() - df["avg_skill_2"].to_numpy())
        dp_cache = {}
        k_gh = len(GH_Z7)
        for ft in np.unique(ft_arr):
            idx = np.flatnonzero(ft_arr == ft)
            nf = len(idx)
            e_rep = np.tile(eta_v[idx], k_gh) + msd * np.repeat(GH_Z7, nf)
            ph1 = expit(b0 + e_rep)
            ph2 = expit(b0 - e_rep)
            pb1 = np.full(nf * k_gh, 0.5, dtype=np.float64)
            pmf_all = dp_leg_scorelines_batch(ph1, ph2, pb1, int(ft)).reshape(k_gh, nf, 2 * int(ft))
            l1_s = np.concatenate([np.full(int(ft), int(ft)), np.arange(int(ft))]).astype(np.float64)
            l2_s = np.concatenate([np.arange(int(ft)), np.full(int(ft), int(ft))]).astype(np.float64)
            dp_cache[int(ft)] = (idx, pmf_all, l1_s, l2_s)

    p_m = np.empty((n, len(MATCH_CO_LINES)), dtype=np.float64)
    p_1 = np.empty((n, len(PLAYER_CO_LINES)), dtype=np.float64)
    p_2 = np.empty((n, len(PLAYER_CO_LINES)), dtype=np.float64)

    def _surv(x: np.ndarray) -> np.ndarray:
        if inv_r <= 1e-6:
            return np.exp(-x)
        return np.power(1.0 + inv_r * x, -1.0 / inv_r)

    k_gh = len(GH_Z7)
    for ft, (idx, pmf_all, l1_s, l2_s) in dp_cache.items():
        # pmf_all: (K, nf, S)
        # Base log-hazards: (nf, T)
        lh1_m = alpha_m[None, :] + lin1[idx, None] + tail_beta_avg * avg1_z[idx, None] * t_m_z[None, :]
        lh2_m = alpha_m[None, :] + lin2[idx, None] + tail_beta_avg * avg2_z[idx, None] * t_m_z[None, :]
        lh1_p = alpha_p[None, :] + lin1[idx, None] + tail_beta_avg * avg1_z[idx, None] * t_p_z[None, :]
        lh2_p = alpha_p[None, :] + lin2[idx, None] + tail_beta_avg * avg2_z[idx, None] * t_p_z[None, :]

        if abs(gamma_form) <= 1e-7:
            # Marginalize over GH nodes first -> (nf, S)
            pmf_avg = np.tensordot(GH_W7, pmf_all, axes=(0, 0))  # (nf, S)
            h1_m = np.exp(np.clip(lh1_m, -9.0, 2.0))  # (nf, Tm)
            h2_m = np.exp(np.clip(lh2_m, -9.0, 2.0))
            h1_p = np.exp(np.clip(lh1_p, -9.0, 2.0))  # (nf, Tp)
            h2_p = np.exp(np.clip(lh2_p, -9.0, 2.0))

            # (nf, S, T)
            cum_m = h1_m[:, None, :] * l1_s[None, :, None] + h2_m[:, None, :] * l2_s[None, :, None]
            s_m = np.einsum("ns,nst->nt", pmf_avg, _surv(cum_m))
            p_m[idx] = 1.0 - s_m

            cum_1 = h1_p[:, None, :] * l1_s[None, :, None]
            cum_2 = h2_p[:, None, :] * l2_s[None, :, None]
            p_1[idx] = 1.0 - np.einsum("ns,nst->nt", pmf_avg, _surv(cum_1))
            p_2[idx] = 1.0 - np.einsum("ns,nst->nt", pmf_avg, _surv(cum_2))
        else:
            # Coupled match-day form shock: node k shifts P1 hazard by +gamma_form*z_k, P2 by -gamma_form*z_k
            nf = len(idx)
            sm_acc = np.zeros((nf, len(MATCH_CO_LINES)), dtype=np.float64)
            s1_acc = np.zeros((nf, len(PLAYER_CO_LINES)), dtype=np.float64)
            s2_acc = np.zeros((nf, len(PLAYER_CO_LINES)), dtype=np.float64)
            for k in range(k_gh):
                dz = gamma_form * GH_Z7[k]
                h1_m = np.exp(np.clip(lh1_m + dz, -9.0, 2.0))
                h2_m = np.exp(np.clip(lh2_m - dz, -9.0, 2.0))
                h1_p = np.exp(np.clip(lh1_p + dz, -9.0, 2.0))
                h2_p = np.exp(np.clip(lh2_p - dz, -9.0, 2.0))
                pk = pmf_all[k]  # (nf, S)
                cum_m = h1_m[:, None, :] * l1_s[None, :, None] + h2_m[:, None, :] * l2_s[None, :, None]
                sm_acc += GH_W7[k] * np.einsum("ns,nst->nt", pk, _surv(cum_m))
                s1_acc += GH_W7[k] * np.einsum("ns,nst->nt", pk, _surv(h1_p[:, None, :] * l1_s[None, :, None]))
                s2_acc += GH_W7[k] * np.einsum("ns,nst->nt", pk, _surv(h2_p[:, None, :] * l2_s[None, :, None]))
            p_m[idx] = 1.0 - sm_acc
            p_1[idx] = 1.0 - s1_acc
            p_2[idx] = 1.0 - s2_acc

    return clip_p(p_m), clip_p(p_1), clip_p(p_2)


def _precompute_co_dp_cache(
    df: pd.DataFrame, b0: float = 0.45, eta_slope: float = 0.088, msd: float = 0.25
) -> Dict[int, Tuple[np.ndarray, np.ndarray, np.ndarray, np.ndarray]]:
    ft_arr = df["first_to"].to_numpy(dtype=np.int32)
    eta_v = eta_slope * (df["avg_skill_1"].to_numpy() - df["avg_skill_2"].to_numpy())
    k_gh = len(GH_Z7)
    cache = {}
    for ft in np.unique(ft_arr):
        idx = np.flatnonzero(ft_arr == ft)
        nf = len(idx)
        e_rep = np.tile(eta_v[idx], k_gh) + msd * np.repeat(GH_Z7, nf)
        ph1 = expit(b0 + e_rep)
        ph2 = expit(b0 - e_rep)
        pb1 = np.full(nf * k_gh, 0.5, dtype=np.float64)
        pmf_all = dp_leg_scorelines_batch(ph1, ph2, pb1, int(ft)).reshape(k_gh, nf, 2 * int(ft))
        l1_s = np.concatenate([np.full(int(ft), int(ft)), np.arange(int(ft))]).astype(np.float64)
        l2_s = np.concatenate([np.arange(int(ft)), np.full(int(ft), int(ft))]).astype(np.float64)
        cache[int(ft)] = (idx, pmf_all, l1_s, l2_s)
    return cache


def _fit_co_ev_model(
    train_df: pd.DataFrame,
    feat_spec: List[str],
    l2_grid: List[float],
    fit_tail_slope: bool = False,
    fit_form_coupling: bool = False,
    fit_frailty: bool = False,
    b0: float = 0.45,
    eta_slope: float = 0.088,
    msd: float = 0.25,
    msd_sets: float = 0.35,
) -> Dict[str, Any]:
    """
    Fit EV checkout hazard model strictly on train_df (< 2025-01-01) using 4-fold
    tournament-blocked CV to select L2 penalty (zero holdout peeking).
    """
    n_m = len(MATCH_CO_LINES)
    n_p = len(PLAYER_CO_LINES)
    n_f = len(feat_spec)

    # Create 4 deterministic tournament-blocked folds inside train_df
    cl = train_df["tournament_cluster"].values
    u_cl = np.unique(cl)
    cl_to_fold = {c: i % 4 for i, c in enumerate(u_cl)}
    fold_ids = np.array([cl_to_fold[c] for c in cl], dtype=np.int32)

    def _unpack(theta: np.ndarray) -> Dict[str, Any]:
        # Monotonic alpha_m: a0, a0 - exp(d1), ...
        am = np.empty(n_m, dtype=np.float64)
        am[0] = theta[0]
        for j in range(1, n_m):
            am[j] = am[j - 1] - math.exp(np.clip(theta[j], -12.0, 4.0))
        ap = np.empty(n_p, dtype=np.float64)
        ap[0] = theta[n_m]
        for j in range(1, n_p):
            ap[j] = ap[j - 1] - math.exp(np.clip(theta[n_m + j], -12.0, 4.0))
        pos = n_m + n_p
        w = theta[pos : pos + n_f]
        pos += n_f
        tb = float(theta[pos]) if fit_tail_slope else 0.0
        if fit_tail_slope:
            pos += 1
        gf = float(theta[pos]) if fit_form_coupling else 0.0
        if fit_form_coupling:
            pos += 1
        ir = math.exp(np.clip(float(theta[pos]), -10.0, 2.0)) if fit_frailty else 0.0
        return {
            "mode": "ev_dp",
            "features": feat_spec,
            "alpha_m": am,
            "alpha_p": ap,
            "w": w,
            "tail_beta_avg": tb,
            "gamma_form": gf,
            "inv_r": ir,
            "b0": b0,
            "eta_slope": eta_slope,
            "msd": msd,
            "msd_sets": msd_sets,
        }

    def _fit_single(
        sub_df: pd.DataFrame, l2: float, dp_c: Dict[int, Any], th_init: Optional[np.ndarray] = None
    ) -> Tuple[np.ndarray, Dict[str, Any]]:
        y_m = (sub_df["match_max_co"].to_numpy()[:, None] > MATCH_CO_LINES[None, :]).astype(np.float64)
        y_1 = (sub_df["p1_max_co"].to_numpy()[:, None] > PLAYER_CO_LINES[None, :]).astype(np.float64)
        y_2 = (sub_df["p2_max_co"].to_numpy()[:, None] > PLAYER_CO_LINES[None, :]).astype(np.float64)
        n_sub = float(len(sub_df))

        X1, X2 = _compute_co_feature_matrices(sub_df, feat_spec)
        avg1_z = (sub_df["avg_skill_1"].to_numpy() - 88.0) / 8.0
        avg2_z = (sub_df["avg_skill_2"].to_numpy() - 88.0) / 8.0
        t_m_z = (MATCH_CO_LINES - 116.5) / 15.0
        t_p_z = (PLAYER_CO_LINES - 105.5) / 15.0

        # Precompute GH-marginalized PMFs per first_to for fast evaluation
        pmf_avg_map = {
            ft: (idx, np.tensordot(GH_W7, pmf_all, axes=(0, 0)), l1_s, l2_s)
            for ft, (idx, pmf_all, l1_s, l2_s) in dp_c.items()
        }

        n_extra = int(fit_tail_slope) + int(fit_form_coupling) + int(fit_frailty)
        if th_init is not None and len(th_init) == n_m + n_p + n_f + n_extra:
            th0 = th_init.copy()
        else:
            th0 = np.zeros(n_m + n_p + n_f + n_extra, dtype=np.float64)
            th0[0] = -2.35
            th0[1:n_m] = -1.2
            th0[n_m] = -2.25
            th0[n_m + 1 : n_m + n_p] = -1.1
            if fit_frailty:
                th0[-1] = -3.0

        if not fit_form_coupling and not fit_frailty:
            inv_nm = 1.0 / (n_sub * n_m)
            inv_np = 0.5 / (n_sub * n_p)

            def _obj_and_grad(th: np.ndarray) -> Tuple[float, np.ndarray]:
                pr = _unpack(th)
                am = pr["alpha_m"]
                ap = pr["alpha_p"]
                w = pr["w"]
                tb = pr["tail_beta_avg"]
                lin1 = X1 @ w if n_f > 0 else np.zeros(len(sub_df), dtype=np.float64)
                lin2 = X2 @ w if n_f > 0 else np.zeros(len(sub_df), dtype=np.float64)

                loss = 0.0
                g_am = np.zeros(n_m, dtype=np.float64)
                g_ap = np.zeros(n_p, dtype=np.float64)
                g_lin1 = np.zeros(len(sub_df), dtype=np.float64)
                g_lin2 = np.zeros(len(sub_df), dtype=np.float64)
                g_tb = 0.0

                for ft, (idx, pmf_avg, l1_s, l2_s) in pmf_avg_map.items():
                    a1z = avg1_z[idx]
                    a2z = avg2_z[idx]
                    lh1_m = np.clip(am[None, :] + lin1[idx, None] + tb * a1z[:, None] * t_m_z[None, :], -9.0, 2.0)
                    lh2_m = np.clip(am[None, :] + lin2[idx, None] + tb * a2z[:, None] * t_m_z[None, :], -9.0, 2.0)
                    h1_m = np.exp(lh1_m)
                    h2_m = np.exp(lh2_m)

                    em = pmf_avg[:, :, None] * np.exp(-(h1_m[:, None, :] * l1_s[None, :, None] + h2_m[:, None, :] * l2_s[None, :, None]))
                    sm = em.sum(axis=1)
                    pm = np.clip(1.0 - sm, 1e-6, 1.0 - 1e-6)
                    ym = y_m[idx]
                    loss += float(-(ym * np.log(pm) + (1.0 - ym) * np.log(1.0 - pm)).sum()) * inv_nm

                    d_pm = ((pm - ym) / (pm * (1.0 - pm))) * inv_nm
                    d_lh1_m = d_pm * h1_m * np.einsum("nst,s->nt", em, l1_s)
                    d_lh2_m = d_pm * h2_m * np.einsum("nst,s->nt", em, l2_s)
                    g_am += (d_lh1_m + d_lh2_m).sum(axis=0)
                    g_lin1[idx] += d_lh1_m.sum(axis=1)
                    g_lin2[idx] += d_lh2_m.sum(axis=1)
                    if fit_tail_slope:
                        g_tb += float(np.sum(d_lh1_m * (a1z[:, None] * t_m_z[None, :]) + d_lh2_m * (a2z[:, None] * t_m_z[None, :])))

                    lh1_p = np.clip(ap[None, :] + lin1[idx, None] + tb * a1z[:, None] * t_p_z[None, :], -9.0, 2.0)
                    lh2_p = np.clip(ap[None, :] + lin2[idx, None] + tb * a2z[:, None] * t_p_z[None, :], -9.0, 2.0)
                    h1_p = np.exp(lh1_p)
                    h2_p = np.exp(lh2_p)

                    e1 = pmf_avg[:, :, None] * np.exp(-(h1_p[:, None, :] * l1_s[None, :, None]))
                    e2 = pmf_avg[:, :, None] * np.exp(-(h2_p[:, None, :] * l2_s[None, :, None]))
                    p1 = np.clip(1.0 - e1.sum(axis=1), 1e-6, 1.0 - 1e-6)
                    p2 = np.clip(1.0 - e2.sum(axis=1), 1e-6, 1.0 - 1e-6)
                    y1i = y_1[idx]
                    y2i = y_2[idx]
                    loss += float(
                        -(y1i * np.log(p1) + (1.0 - y1i) * np.log(1.0 - p1)).sum()
                        -(y2i * np.log(p2) + (1.0 - y2i) * np.log(1.0 - p2)).sum()
                    ) * inv_np

                    d_p1 = ((p1 - y1i) / (p1 * (1.0 - p1))) * inv_np
                    d_p2 = ((p2 - y2i) / (p2 * (1.0 - p2))) * inv_np
                    d_lh1_p = d_p1 * h1_p * np.einsum("nst,s->nt", e1, l1_s)
                    d_lh2_p = d_p2 * h2_p * np.einsum("nst,s->nt", e2, l2_s)
                    g_ap += (d_lh1_p + d_lh2_p).sum(axis=0)
                    g_lin1[idx] += d_lh1_p.sum(axis=1)
                    g_lin2[idx] += d_lh2_p.sum(axis=1)
                    if fit_tail_slope:
                        g_tb += float(np.sum(d_lh1_p * (a1z[:, None] * t_p_z[None, :]) + d_lh2_p * (a2z[:, None] * t_p_z[None, :])))

                # L2 penalty: keep core physical 3DA / opponent-pressure spine unpenalized;
                # apply L2 shrinkage strictly to noisy PBP/secondary residual features!
                lam = l2 / n_sub
                pen_w = np.ones(n_f, dtype=np.float64)
                for fi, fnm in enumerate(feat_spec):
                    if fnm in ("avg_own", "opp_avg"):
                        pen_w[fi] = 0.0
                loss += 0.5 * lam * float(np.sum(pen_w * w * w))
                if fit_tail_slope:
                    loss += 0.5 * lam * (tb * tb)

                grad = np.zeros_like(th)
                # Chain rule through monotonic alpha_m / alpha_p
                cum_gm = np.cumsum(g_am[::-1])[::-1]
                grad[0] = cum_gm[0]
                for j in range(1, n_m):
                    grad[j] = -cum_gm[j] * math.exp(np.clip(th[j], -12.0, 4.0))
                cum_gp = np.cumsum(g_ap[::-1])[::-1]
                grad[n_m] = cum_gp[0]
                for j in range(1, n_p):
                    grad[n_m + j] = -cum_gp[j] * math.exp(np.clip(th[n_m + j], -12.0, 4.0))
                if n_f > 0:
                    grad[n_m + n_p : n_m + n_p + n_f] = X1.T @ g_lin1 + X2.T @ g_lin2 + lam * pen_w * w
                if fit_tail_slope:
                    grad[n_m + n_p + n_f] = g_tb + lam * tb
                return float(loss), grad

            res = minimize(_obj_and_grad, th0, jac=True, method="L-BFGS-B", options={"maxiter": 180, "ftol": 1e-11})
            return res.x, _unpack(res.x)

        # Fast warm-started path for H6 (coupled GH form shock + Gamma frailty):
        # First fit base analytic spine (gf=0, ir=0), then optimize 4D (d_am, d_ap, gf, log_ir)
        base_pr = _fit_co_ev_model(
            sub_df,
            feat_spec=feat_spec,
            l2_grid=[l2],
            fit_tail_slope=fit_tail_slope,
            fit_form_coupling=False,
            fit_frailty=False,
            b0=b0,
            eta_slope=eta_slope,
            msd=msd,
            msd_sets=msd_sets,
        )
        am_base = base_pr["alpha_m"].copy()
        ap_base = base_pr["alpha_p"].copy()
        w_base = base_pr["w"].copy()
        tb_base = float(base_pr["tail_beta_avg"])
        lin1_b = X1 @ w_base if n_f > 0 else np.zeros(len(sub_df), dtype=np.float64)
        lin2_b = X2 @ w_base if n_f > 0 else np.zeros(len(sub_df), dtype=np.float64)

        def _obj_4d(u: np.ndarray) -> float:
            dam, dap, gf, log_ir = float(u[0]), float(u[1]), float(u[2]), float(u[3])
            ir = math.exp(np.clip(log_ir, -10.0, 2.0)) if fit_frailty else 0.0
            gf_v = gf if fit_form_coupling else 0.0
            am = am_base + dam
            ap = ap_base + dap
            loss_m_sum = 0.0
            loss_p_sum = 0.0
            k_gh = len(GH_Z7)
            for ft, (idx, pmf_all, l1_s, l2_s) in dp_c.items():
                nf = len(idx)
                a1z = avg1_z[idx]
                a2z = avg2_z[idx]
                lh1_m = am[None, :] + lin1_b[idx, None] + tb_base * a1z[:, None] * t_m_z[None, :]
                lh2_m = am[None, :] + lin2_b[idx, None] + tb_base * a2z[:, None] * t_m_z[None, :]
                lh1_p = ap[None, :] + lin1_b[idx, None] + tb_base * a1z[:, None] * t_p_z[None, :]
                lh2_p = ap[None, :] + lin2_b[idx, None] + tb_base * a2z[:, None] * t_p_z[None, :]
                sm_acc = np.zeros((nf, n_m), dtype=np.float64)
                s1_acc = np.zeros((nf, n_p), dtype=np.float64)
                s2_acc = np.zeros((nf, n_p), dtype=np.float64)
                for k in range(k_gh):
                    dz = gf_v * GH_Z7[k]
                    h1_m = np.exp(np.clip(lh1_m + dz, -9.0, 2.0))
                    h2_m = np.exp(np.clip(lh2_m - dz, -9.0, 2.0))
                    h1_p = np.exp(np.clip(lh1_p + dz, -9.0, 2.0))
                    h2_p = np.exp(np.clip(lh2_p - dz, -9.0, 2.0))
                    pk = pmf_all[k]
                    cm = h1_m[:, None, :] * l1_s[None, :, None] + h2_m[:, None, :] * l2_s[None, :, None]
                    c1 = h1_p[:, None, :] * l1_s[None, :, None]
                    c2 = h2_p[:, None, :] * l2_s[None, :, None]
                    if ir <= 1e-6:
                        sm_acc += GH_W7[k] * np.einsum("ns,nst->nt", pk, np.exp(-cm))
                        s1_acc += GH_W7[k] * np.einsum("ns,nst->nt", pk, np.exp(-c1))
                        s2_acc += GH_W7[k] * np.einsum("ns,nst->nt", pk, np.exp(-c2))
                    else:
                        inv_ir = -1.0 / ir
                        sm_acc += GH_W7[k] * np.einsum("ns,nst->nt", pk, np.power(1.0 + ir * cm, inv_ir))
                        s1_acc += GH_W7[k] * np.einsum("ns,nst->nt", pk, np.power(1.0 + ir * c1, inv_ir))
                        s2_acc += GH_W7[k] * np.einsum("ns,nst->nt", pk, np.power(1.0 + ir * c2, inv_ir))
                pm = np.clip(1.0 - sm_acc, 1e-6, 1.0 - 1e-6)
                p1 = np.clip(1.0 - s1_acc, 1e-6, 1.0 - 1e-6)
                p2 = np.clip(1.0 - s2_acc, 1e-6, 1.0 - 1e-6)
                ym = y_m[idx]
                y1i = y_1[idx]
                y2i = y_2[idx]
                loss_m_sum += float(-(ym * np.log(pm) + (1.0 - ym) * np.log(1.0 - pm)).sum())
                loss_p_sum += float(
                    -(y1i * np.log(p1) + (1.0 - y1i) * np.log(1.0 - p1)).sum()
                    -(y2i * np.log(p2) + (1.0 - y2i) * np.log(1.0 - p2)).sum()
                )
            loss_m = loss_m_sum / (n_sub * n_m)
            loss_p = 0.5 * loss_p_sum / (n_sub * n_p)
            pen = 0.5 * (20.0 / n_sub) * (gf_v * gf_v) + 0.5 * (10.0 / n_sub) * (ir * ir)
            return float(loss_m + loss_p + pen)

        res4 = minimize(
            _obj_4d,
            np.array([0.0, 0.0, 0.05, -3.0]),
            method="Nelder-Mead",
            options={"maxiter": 160, "xatol": 1e-3, "fatol": 1e-6},
        )
        dam, dap, gf, log_ir = [float(x) for x in res4.x]
        out_pr = dict(base_pr)
        out_pr["alpha_m"] = am_base + dam
        out_pr["alpha_p"] = ap_base + dap
        out_pr["gamma_form"] = gf if fit_form_coupling else 0.0
        out_pr["inv_r"] = math.exp(np.clip(log_ir, -10.0, 2.0)) if fit_frailty else 0.0
        return res4.x, out_pr

    if len(l2_grid) == 1:
        best_l2 = l2_grid[0]
        best_cv = float("nan")
    else:
        # Tournament-blocked 4-fold CV strictly inside < 2025 train_df
        fold_caches = []
        for f in range(4):
            tr_f = train_df[fold_ids != f].reset_index(drop=True)
            va_f = train_df[fold_ids == f].reset_index(drop=True)
            fold_caches.append(
                (
                    tr_f,
                    va_f,
                    _precompute_co_dp_cache(tr_f, b0, eta_slope, msd),
                    _precompute_co_dp_cache(va_f, b0, eta_slope, msd),
                )
            )
        best_l2 = l2_grid[0]
        best_cv = 1e9
        for l2 in l2_grid:
            cv_lls = []
            for tr_f, va_f, dc_tr, dc_va in fold_caches:
                _, pr_f = _fit_single(tr_f, l2, dc_tr)
                pm, p1, p2 = _predict_ev_checkout_probs(va_f, pr_f, dp_cache=dc_va)
                ev = eval_checkout_predictions(va_f, pm, p1, p2)
                cv_lls.append(ev["joint_ll"] * len(va_f))
            mean_cv = sum(cv_lls) / len(train_df)
            if mean_cv < best_cv:
                best_cv = mean_cv
                best_l2 = l2

    full_cache = _precompute_co_dp_cache(train_df, b0, eta_slope, msd)
    _, best_params = _fit_single(train_df, best_l2, full_cache)
    best_params["best_l2"] = float(best_l2)
    best_params["cv_joint_ll"] = float(best_cv)
    return best_params


def fit_checkout_hypothesis(hyp_id: str, train_df: pd.DataFrame) -> Dict[str, Any]:
    if hyp_id == "co_baseline_v0":
        # Format-only pooled EV baseline: equal-player DP E[L0(FT)], constant hazard q0(T)
        el0_map = {}
        for ft in range(3, 19):
            pmf = dp_leg_scorelines_batch(
                np.array([0.60]), np.array([0.60]), np.array([0.50]), ft
            )[0]
            l_tot = np.concatenate([ft + np.arange(ft), ft + np.arange(ft)]).astype(np.float64)
            el0_map[ft] = float(np.sum(pmf * l_tot))
        ft_tr = train_df["first_to"].to_numpy(dtype=np.int32)
        el_tr = np.array([el0_map[int(f)] for f in ft_tr], dtype=np.float64)
        y_m = (train_df["match_max_co"].to_numpy()[:, None] > MATCH_CO_LINES[None, :]).astype(np.float64)
        y_1 = (train_df["p1_max_co"].to_numpy()[:, None] > PLAYER_CO_LINES[None, :]).astype(np.float64)
        y_2 = (train_df["p2_max_co"].to_numpy()[:, None] > PLAYER_CO_LINES[None, :]).astype(np.float64)

        alpha_m = np.empty(len(MATCH_CO_LINES), dtype=np.float64)
        for j in range(len(MATCH_CO_LINES)):
            def _f(a: np.ndarray) -> float:
                p = 1.0 - np.exp(-el_tr * math.exp(float(a[0])))
                return float(binary_ll(y_m[:, j], p).mean())
            alpha_m[j] = float(minimize(_f, np.array([-2.5]), method="BFGS").x[0])
        alpha_m = np.minimum.accumulate(alpha_m)

        alpha_p = np.empty(len(PLAYER_CO_LINES), dtype=np.float64)
        for j in range(len(PLAYER_CO_LINES)):
            def _fp(a: np.ndarray) -> float:
                p = 1.0 - np.exp(-0.5 * el_tr * math.exp(float(a[0])))
                return float(0.5 * (binary_ll(y_1[:, j], p).mean() + binary_ll(y_2[:, j], p).mean()))
            alpha_p[j] = float(minimize(_fp, np.array([-2.4]), method="BFGS").x[0])
        alpha_p = np.minimum.accumulate(alpha_p)

        return {
            "mode": "pooled_ev_baseline",
            "alpha_m": alpha_m,
            "alpha_p": alpha_p,
            "el0_map": el0_map,
            "features": [],
            "w": np.array([]),
        }

    if hyp_id == "co_h1_exact_dp_legs_ev":
        return _fit_co_ev_model(
            train_df,
            feat_spec=["avg_own"],
            l2_grid=[0.0],
        )
    if hyp_id == "co_h2_cva_ton_efficiency":
        return _fit_co_ev_model(
            train_df,
            feat_spec=["avg_own", "cva_own", "ton_co_pct_own", "q101_own", "q121_own"],
            l2_grid=[20.0, 60.0, 150.0, 400.0, 1000.0],
        )
    if hyp_id == "co_h3_scoring_pace_zone_landing":
        # Tested cleanly on top of kept H1 (after reverting H2)
        return _fit_co_ev_model(
            train_df,
            feat_spec=[
                "avg_own",
                "land_ton_own",
                "skip_ton_own",
                "f9_gap_own",
                "r140_own",
                "r180_own",
                "dw_own",
            ],
            l2_grid=[40.0, 120.0, 300.0, 800.0, 2000.0],
        )
    if hyp_id == "co_h4_opponent_pressure_spine":
        # Clean opponent-pressure physics directly on kept H1 (both avg_own and opp_avg unpenalized)
        return _fit_co_ev_model(
            train_df,
            feat_spec=["avg_own", "opp_avg"],
            l2_grid=[0.0],
        )
    if hyp_id == "co_h5_ext10_tba_w4dp":
        # Wave 5 Slice 3: Extended 10-line match / 6-line player tail grid + tail_beta_avg on clean H4 spine
        return _fit_co_ev_model(
            train_df,
            feat_spec=["avg_own", "opp_avg"],
            l2_grid=[5.0],
            fit_tail_slope=True,
            b0=0.51,
            eta_slope=0.0704,
            msd=0.25,
            msd_sets=0.35,
        )
    if hyp_id == "co_h5_pressure_pbp_and_tail_slope":
        # Penalized PBP finishing/zone/pressure residuals + non-proportional tail slope on kept H4
        return _fit_co_ev_model(
            train_df,
            feat_spec=[
                "avg_own",
                "opp_avg",
                "cva_own",
                "ton_co_pct_own",
                "land_ton_own",
                "opp_dw",
                "press_ton_own",
                "unpress_layup_own",
                "eta_abs",
                "log_ft",
            ],
            l2_grid=[80.0, 250.0, 700.0, 2000.0, 5000.0],
            fit_tail_slope=True,
        )
    if hyp_id == "co_h6_gh_form_coupling_and_frailty":
        # Coupled GH match-day form-hazard shock + Gamma frailty on clean H4 opponent-pressure spine
        return _fit_co_ev_model(
            train_df,
            feat_spec=["avg_own", "opp_avg"],
            l2_grid=[0.0],
            fit_tail_slope=False,
            fit_form_coupling=True,
            fit_frailty=True,
        )
    raise ValueError(f"Unknown Target A hypothesis: {hyp_id}")


# ==============================================================================
# 4. TARGET B: MATCH LEG-HANDICAP & EXACT LEG-SPREAD CALIBRATION
# ==============================================================================
def eval_handicap_predictions(
    df: pd.DataFrame,
    pmf_by_ft: Dict[int, Tuple[np.ndarray, np.ndarray]],
) -> Dict[str, Any]:
    """
    Evaluate Target B exact leg-scoreline PMFs:
      Primary metric: leg_hcap_joint_ll = 0.5 * scoreline_nll + 0.5 * handicap_ou_mean_ll
      Companions: scoreline_nll, handicap_ou_mean_ll, match_win_ll, brier, crps, mae,
                  plus TV/Euro Stage slice joint_ll.
    """
    n = len(df)
    s1 = df["s1"].to_numpy(dtype=np.int32)
    s2 = df["s2"].to_numpy(dtype=np.int32)
    margin_obs = (s1 - s2).astype(np.float64)
    is_stage = df["is_stage"].to_numpy(dtype=np.int8)

    sc_nll = np.empty(n, dtype=np.float64)
    hcap_ll = np.empty(n, dtype=np.float64)
    hcap_brier = np.empty(n, dtype=np.float64)
    win_ll = np.empty(n, dtype=np.float64)
    crps_v = np.empty(n, dtype=np.float64)
    abs_err = np.empty(n, dtype=np.float64)
    seen = np.zeros(n, dtype=bool)

    for ft, (idx, pmf) in pmf_by_ft.items():
        assert pmf.shape == (len(idx), 2 * ft)
        assert np.all(np.isfinite(pmf)) and np.all(pmf > 0.0)
        assert np.max(np.abs(pmf.sum(axis=1) - 1.0)) < 1e-7
        seen[idx] = True

        # Terminal margins for columns 0..F-1: +(F - l), for F..2F-1: -(F - l)
        margins = np.concatenate([ft - np.arange(ft), -(ft - np.arange(ft))]).astype(np.float64)
        # Observed scoreline column index
        s1_i = s1[idx]
        s2_i = s2[idx]
        obs_col = np.where(s1_i == ft, s2_i, ft + s1_i)
        p_obs = clip_p(pmf[np.arange(len(idx)), obs_col])
        sc_nll[idx] = -np.log(p_obs)

        # Match win probability P(margin > 0) = sum of first ft cols
        p_win = clip_p(pmf[:, :ft].sum(axis=1))
        y_win = (s1_i > s2_i).astype(np.float64)
        win_ll[idx] = binary_ll(y_win, p_win)

        # Active half-line handicaps |h| < ft
        act_h = HCAP_LINES[np.abs(HCAP_LINES) < ft]
        # Mask (2*ft, n_h): margin > h
        gt_mask = (margins[:, None] > act_h[None, :]).astype(np.float64)
        p_over = clip_p(pmf @ gt_mask)  # (nf, n_h)
        y_over = (margin_obs[idx, None] > act_h[None, :]).astype(np.float64)
        hcap_ll[idx] = binary_ll(y_over, p_over).mean(axis=1)
        hcap_brier[idx] = ((p_over - y_over) ** 2).mean(axis=1)

        # Exact discrete CRPS on leg margin sorted in ascending order
        # Margins possible: -ft, -(ft-1), ..., -1, +1, ..., +(ft-1), +ft
        order = np.argsort(margins)
        m_sorted = margins[order]
        p_sorted = pmf[:, order]
        cdf = np.cumsum(p_sorted, axis=1)  # (nf, 2*ft)
        # Step widths between consecutive discrete margins (note gap of 2 across -1 -> +1)
        widths = np.diff(m_sorted)  # (2*ft - 1,)
        ind = (margin_obs[idx, None] <= m_sorted[None, :-1]).astype(np.float64)
        crps_v[idx] = np.sum(((cdf[:, :-1] - ind) ** 2) * widths[None, :], axis=1)

        exp_margin = pmf @ margins
        abs_err[idx] = np.abs(exp_margin - margin_obs[idx])

    assert np.all(seen), "Missing predictions for some matches in Target B!"
    joint_per_row = 0.5 * sc_nll + 0.5 * hcap_ll
    stg_mask = is_stage == 1

    return {
        "joint_ll": float(joint_per_row.mean()),
        "scoreline_nll": float(sc_nll.mean()),
        "hcap_ou_ll": float(hcap_ll.mean()),
        "match_win_ll": float(win_ll.mean()),
        "brier": float(hcap_brier.mean()),
        "crps": float(crps_v.mean()),
        "mae": float(abs_err.mean()),
        "stage_joint_ll": float(joint_per_row[stg_mask].mean()) if np.any(stg_mask) else float("nan"),
        "stage_n": int(np.sum(stg_mask)),
        "joint_per_row": joint_per_row,
        "sc_nll_per_row": sc_nll,
        "hcap_ll_per_row": hcap_ll,
        "crps_per_row": crps_v,
    }


def _predict_handicap_from_params(
    df: pd.DataFrame, params: Dict[str, Any]
) -> Dict[int, Tuple[np.ndarray, np.ndarray]]:
    n = len(df)
    ft = df["first_to"].to_numpy(dtype=np.int32)
    avg1 = df["avg_skill_1"].to_numpy()
    avg2 = df["avg_skill_2"].to_numpy()
    mean_avg_z = (0.5 * (avg1 + avg2) - 85.0) / 8.0
    d_avg = avg1 - avg2
    log_ft = np.log(np.maximum(ft.astype(np.float64), 4.0) / 6.0)
    is_stg = df["is_stage"].to_numpy(dtype=np.float64)

    # Base hold logit b0_1, b0_2
    b0_base = float(params["b0"])
    b0_avg = float(params.get("b0_avg", 0.0))
    b0_stg = float(params.get("b0_stg", 0.0))
    b0_ft = float(params.get("b0_ft", 0.0))
    b0_match = b0_base + b0_avg * mean_avg_z + b0_stg * is_stg + b0_ft * log_ft

    # Asymmetric player hold/break shifts (if enabled)
    ev1 = df["pbp_wl_1"].to_numpy() / (df["pbp_wl_1"].to_numpy() + 30.0)
    ev2 = df["pbp_wl_2"].to_numpy() / (df["pbp_wl_2"].to_numpy() + 30.0)
    h1_z = ev1 * (df["hold_eb_1"].to_numpy() - 0.60) / 0.06
    h2_z = ev2 * (df["hold_eb_2"].to_numpy() - 0.60) / 0.06
    b1_z = ev1 * (df["break_eb_1"].to_numpy() - 0.40) / 0.06
    b2_z = ev2 * (df["break_eb_2"].to_numpy() - 0.40) / 0.06

    b_hold_own = float(params.get("b_hold_own", 0.0))
    b_brk_opp = float(params.get("b_brk_opp", 0.0))
    b0_1 = b0_match + b_hold_own * h1_z - b_brk_opp * b2_z
    b0_2 = b0_match + b_hold_own * h2_z - b_brk_opp * b1_z

    # Skill differential eta
    slope_avg = float(params["slope_avg"])
    slope_elo = float(params.get("slope_elo", 0.0))
    slope_stg_split = float(params.get("slope_stg_split", 0.0))
    slope_cva = float(params.get("slope_cva", 0.0))
    slope_mom = float(params.get("slope_mom", 0.0))
    brk_asym = float(params.get("brk_asym", 0.0))

    d_elo = df["elo_leg_1"].to_numpy() - df["elo_leg_2"].to_numpy()
    d_stg = is_stg * (df["stage_delta_1"].to_numpy() - df["stage_delta_2"].to_numpy())
    d_cva = (ev1 * df["cva_eb_1"].to_numpy() - ev2 * df["cva_eb_2"].to_numpy()) / 0.03
    d_mom = (df["avg_fast_1"].to_numpy() - df["avg_slow_1"].to_numpy()) - (
        df["avg_fast_2"].to_numpy() - df["avg_slow_2"].to_numpy()
    )

    eta_sym = (
        slope_avg * d_avg
        + slope_elo * d_elo
        + slope_stg_split * d_stg
        + slope_cva * d_cva
        + slope_mom * d_mom
    )
    # Break-vs-hold skill asymmetry:
    # When P1 serves: logit = b0_1 + (1 + brk_asym)*eta_sym
    # When P2 serves: logit(P2 holds) = b0_2 - (1 - brk_asym)*eta_sym -> wait!
    # For exact player symmetry (swap 1 <-> 2):
    # P1 hold logit = b0_1 + eta_hold1, P2 hold logit = b0_2 - eta_hold2
    # Swapping 1 <-> 2 flips eta_sym -> -eta_sym, so we need:
    #   eta_hold1(s1, s2) = +eta_sym + brk_asym * (avg1 + avg2 - 170)/16? No, that's b0_avg!
    # Wait: true hold-vs-break asymmetry in a leg is:
    #   P1 hold logit = b0_1 + b_own * skill_1 - b_opp * skill_2
    #   P2 hold logit = b0_2 + b_own * skill_2 - b_opp * skill_1
    # Notice: b_own*s1 - b_opp*s2 = 0.5*(b_own + b_opp)*(s1 - s2) + 0.5*(b_own - b_opp)*(s1 + s2)!
    # That means ANY linear hold-vs-break skill asymmetry equals symmetric slope*(s1-s2) PLUS
    # mean-skill shift in b0! And for nonlinear asymmetry, |eta| shifts b0 (blowout hold/break)!
    b0_eta_abs = float(params.get("b0_eta_abs", 0.0))
    if abs(b0_eta_abs) > 1e-8:
        eta_a = np.minimum(np.abs(eta_sym), 3.0)
        b0_1 = b0_1 + b0_eta_abs * eta_a
        b0_2 = b0_2 + b0_eta_abs * eta_a

    # Also allow asymmetric CVA on hold vs break: CVA helps more on hold or break?
    cva_sum = (ev1 * df["cva_eb_1"].to_numpy() + ev2 * df["cva_eb_2"].to_numpy()) / 0.03
    b0_cva_sum = float(params.get("b0_cva_sum", 0.0))
    if abs(b0_cva_sum) > 1e-8:
        b0_1 = b0_1 + b0_cva_sum * cva_sum
        b0_2 = b0_2 + b0_cva_sum * cva_sum

    # Physically grounded darts leg-hold logit clamp [0.22, 0.78] (~55.5%..68.6% hold rate,
    # matching empirical 130,458-leg DartConnect PBP hold rates across Women's..Major TV)
    b0_1 = np.clip(b0_1, 0.22, 0.78)
    b0_2 = np.clip(b0_2, 0.22, 0.78)

    eta_hold1 = eta_sym
    eta_hold2 = eta_sym

    # Match-day form variance sigma_match:
    # Exact Bayesian additive variance decomposition:
    #   sigma_total^2 = sigma_form(ft, stage, player_vol)^2 + tau_ep^2 * (1/(en1 + 2) + 1/(en2 + 2))
    sig_base = float(params.get("sigma_match", 0.0))
    tau_ep = float(params.get("tau_ep", 0.0))
    if sig_base <= 1e-7 and tau_ep <= 1e-7:
        sig_v = np.zeros(n, dtype=np.float64)
    else:
        log_sig = np.full(n, math.log(max(sig_base, 1e-4)), dtype=np.float64)
        sig_ft = float(params.get("sig_ft", 0.0))
        sig_stg = float(params.get("sig_stg", 0.0))
        sig_vol = float(params.get("sig_vol", 0.0))
        if abs(sig_ft) > 1e-8:
            log_sig += sig_ft * log_ft
        if abs(sig_stg) > 1e-8:
            log_sig += sig_stg * is_stg
        if abs(sig_vol) > 1e-8:
            v1 = df["vol_sd_1"].to_numpy()
            v2 = df["vol_sd_2"].to_numpy()
            vol_z = (np.sqrt(0.5 * (v1 * v1 + v2 * v2)) - 5.8) / 1.0
            log_sig += sig_vol * np.clip(vol_z, -3.0, 3.0)
        sig_form = np.exp(np.clip(log_sig, -4.0, 0.5))
        if tau_ep > 1e-7:
            en1 = df["eff_n_1"].to_numpy()
            en2 = df["eff_n_2"].to_numpy()
            ep_var = (tau_ep * tau_ep) * (1.0 / (en1 + 2.0) + 1.0 / (en2 + 2.0))
            sig_v = np.sqrt(sig_form * sig_form + ep_var)
        else:
            sig_v = sig_form
        sig_v = np.clip(sig_v, 0.0, 2.5)

    return predict_scorelines_by_ft(
        ft_arr=ft,
        b0_1=b0_1,
        b0_2=b0_2,
        eta_hold1=eta_hold1,
        eta_hold2=eta_hold2,
        sigma_match=sig_v,
        bull_slope=float(params.get("bull_slope", 0.0)),
        gamma_mom=float(params.get("gamma_mom", 0.0)),
        tail_mix_w=float(params.get("tail_mix_w", 0.0)),
        tail_scale=float(params.get("tail_scale", 1.8)),
    )


def _preextract_hcap_arrays(df: pd.DataFrame) -> Dict[str, Any]:
    ft = df["first_to"].to_numpy(dtype=np.int32)
    avg1 = df["avg_skill_1"].to_numpy(dtype=np.float64)
    avg2 = df["avg_skill_2"].to_numpy(dtype=np.float64)
    ev1 = df["pbp_wl_1"].to_numpy(dtype=np.float64) / (df["pbp_wl_1"].to_numpy(dtype=np.float64) + 30.0)
    ev2 = df["pbp_wl_2"].to_numpy(dtype=np.float64) / (df["pbp_wl_2"].to_numpy(dtype=np.float64) + 30.0)
    is_stg = df["is_stage"].to_numpy(dtype=np.float64)
    s1 = df["s1"].to_numpy(dtype=np.int32)
    s2 = df["s2"].to_numpy(dtype=np.int32)
    margin_obs = (s1 - s2).astype(np.float64)
    v1 = df["vol_sd_1"].to_numpy(dtype=np.float64)
    v2 = df["vol_sd_2"].to_numpy(dtype=np.float64)
    en1 = df["eff_n_1"].to_numpy(dtype=np.float64)
    en2 = df["eff_n_2"].to_numpy(dtype=np.float64)

    groups = []
    for f_val in np.unique(ft):
        idx = np.flatnonzero(ft == f_val)
        f_int = int(f_val)
        margins = np.concatenate([f_int - np.arange(f_int), -(f_int - np.arange(f_int))]).astype(np.float64)
        obs_col = np.where(s1[idx] == f_int, s2[idx], f_int + s1[idx])
        act_h = HCAP_LINES[np.abs(HCAP_LINES) < f_int]
        gt_mask = (margins[:, None] > act_h[None, :]).astype(np.float64)
        y_over = (margin_obs[idx, None] > act_h[None, :]).astype(np.float64)
        groups.append((f_int, idx, obs_col, gt_mask, y_over))

    return {
        "n": len(df),
        "ft": ft,
        "mean_avg_z": (0.5 * (avg1 + avg2) - 85.0) / 8.0,
        "d_avg": avg1 - avg2,
        "log_ft": np.log(np.maximum(ft.astype(np.float64), 4.0) / 6.0),
        "is_stg": is_stg,
        "h1_z": ev1 * (df["hold_eb_1"].to_numpy(dtype=np.float64) - 0.60) / 0.06,
        "h2_z": ev2 * (df["hold_eb_2"].to_numpy(dtype=np.float64) - 0.60) / 0.06,
        "b1_z": ev1 * (df["break_eb_1"].to_numpy(dtype=np.float64) - 0.40) / 0.06,
        "b2_z": ev2 * (df["break_eb_2"].to_numpy(dtype=np.float64) - 0.40) / 0.06,
        "d_elo": df["elo_leg_1"].to_numpy(dtype=np.float64) - df["elo_leg_2"].to_numpy(dtype=np.float64),
        "d_stg": is_stg * (df["stage_delta_1"].to_numpy(dtype=np.float64) - df["stage_delta_2"].to_numpy(dtype=np.float64)),
        "d_cva": (ev1 * df["cva_eb_1"].to_numpy(dtype=np.float64) - ev2 * df["cva_eb_2"].to_numpy(dtype=np.float64)) / 0.03,
        "d_mom": (df["avg_fast_1"].to_numpy(dtype=np.float64) - df["avg_slow_1"].to_numpy(dtype=np.float64))
        - (df["avg_fast_2"].to_numpy(dtype=np.float64) - df["avg_slow_2"].to_numpy(dtype=np.float64)),
        "vol_z": np.clip((np.sqrt(0.5 * (v1 * v1 + v2 * v2)) - 5.8) / 1.0, -3.0, 3.0),
        "ep_inv_n": 1.0 / (en1 + 2.0) + 1.0 / (en2 + 2.0),
        "groups": groups,
    }


def _fast_hcap_joint_ll(arrs: Dict[str, Any], params: Dict[str, Any], use_gh5: bool = True) -> float:
    n = arrs["n"]
    b0_match = (
        float(params["b0"])
        + float(params.get("b0_avg", 0.0)) * arrs["mean_avg_z"]
        + float(params.get("b0_stg", 0.0)) * arrs["is_stg"]
        + float(params.get("b0_ft", 0.0)) * arrs["log_ft"]
    )
    b_hold_own = float(params.get("b_hold_own", 0.0))
    b_brk_opp = float(params.get("b_brk_opp", 0.0))
    b0_1 = b0_match + b_hold_own * arrs["h1_z"] - b_brk_opp * arrs["b2_z"]
    b0_2 = b0_match + b_hold_own * arrs["h2_z"] - b_brk_opp * arrs["b1_z"]

    eta_sym = (
        float(params["slope_avg"]) * arrs["d_avg"]
        + float(params.get("slope_elo", 0.0)) * arrs["d_elo"]
        + float(params.get("slope_stg_split", 0.0)) * arrs["d_stg"]
        + float(params.get("slope_cva", 0.0)) * arrs["d_cva"]
        + float(params.get("slope_mom", 0.0)) * arrs["d_mom"]
    )
    b0_eta_abs = float(params.get("b0_eta_abs", 0.0))
    if abs(b0_eta_abs) > 1e-8:
        ea = np.minimum(np.abs(eta_sym), 3.0)
        b0_1 = b0_1 + b0_eta_abs * ea
        b0_2 = b0_2 + b0_eta_abs * ea

    b0_1 = np.clip(b0_1, 0.22, 0.78)
    b0_2 = np.clip(b0_2, 0.22, 0.78)

    sig_base = float(params.get("sigma_match", 0.0))
    tau_ep = float(params.get("tau_ep", 0.0))
    use_gh = (sig_base > 1e-7) or (tau_ep > 1e-7)
    if use_gh:
        log_sig = np.full(n, math.log(max(sig_base, 1e-4)), dtype=np.float64)
        if abs(float(params.get("sig_ft", 0.0))) > 1e-8:
            log_sig += float(params["sig_ft"]) * arrs["log_ft"]
        if abs(float(params.get("sig_stg", 0.0))) > 1e-8:
            log_sig += float(params["sig_stg"]) * arrs["is_stg"]
        if abs(float(params.get("sig_vol", 0.0))) > 1e-8:
            log_sig += float(params["sig_vol"]) * arrs["vol_z"]
        sig_form = np.exp(np.clip(log_sig, -4.0, 0.5))
        if tau_ep > 1e-7:
            sig_v = np.sqrt(sig_form * sig_form + (tau_ep * tau_ep) * arrs["ep_inv_n"])
        else:
            sig_v = sig_form
        sig_v = np.clip(sig_v, 0.0, 2.5)
    else:
        sig_v = np.zeros(n, dtype=np.float64)

    bull_slope = float(params.get("bull_slope", 0.0))
    gamma_mom = float(params.get("gamma_mom", 0.0))
    tail_mix_w = float(params.get("tail_mix_w", 0.0))
    tail_scale = float(params.get("tail_scale", 1.8))

    z_base = GH_Z5 if use_gh5 else GH_Z7
    w_base = GH_W5 if use_gh5 else GH_W7
    if tail_mix_w > 1e-6:
        s_core = 1.0 / math.sqrt((1.0 - tail_mix_w) + tail_mix_w * (tail_scale**2))
        s_tail = tail_scale * s_core
        z_nodes = np.concatenate([z_base * s_core, z_base * s_tail])
        w_nodes = np.concatenate([w_base * (1.0 - tail_mix_w), w_base * tail_mix_w])
    else:
        z_nodes = z_base
        w_nodes = w_base
    k_gh = len(z_nodes)

    total_loss = 0.0
    for f_int, idx, obs_col, gt_mask, y_over in arrs["groups"]:
        nf = len(idx)
        if not use_gh:
            e = eta_sym[idx]
            b1 = b0_1[idx]
            b2 = b0_2[idx]
            pb = np.clip(expit(bull_slope * e), 0.40, 0.60) if abs(bull_slope) > 1e-8 else np.full(nf, 0.5)
            pmf = (
                dp_leg_scorelines_markov_batch(b1, b2, e, e, pb, gamma_mom, f_int)
                if abs(gamma_mom) > 1e-6
                else dp_leg_scorelines_batch(expit(b1 + e), expit(b2 - e), pb, f_int)
            )
        else:
            b1_r = np.tile(b0_1[idx], k_gh)
            b2_r = np.tile(b0_2[idx], k_gh)
            e_r = np.tile(eta_sym[idx], k_gh) + np.tile(sig_v[idx], k_gh) * np.repeat(z_nodes, nf)
            pb_r = np.clip(expit(bull_slope * e_r), 0.40, 0.60) if abs(bull_slope) > 1e-8 else np.full(nf * k_gh, 0.5)
            pmf_all = (
                dp_leg_scorelines_markov_batch(b1_r, b2_r, e_r, e_r, pb_r, gamma_mom, f_int)
                if abs(gamma_mom) > 1e-6
                else dp_leg_scorelines_batch(expit(b1_r + e_r), expit(b2_r - e_r), pb_r, f_int)
            )
            pmf = np.tensordot(w_nodes, pmf_all.reshape(k_gh, nf, 2 * f_int), axes=(0, 0))
            pmf = np.maximum(pmf, 1e-15)
            pmf /= pmf.sum(axis=1, keepdims=True)

        p_obs = np.clip(pmf[np.arange(nf), obs_col], 1e-6, 1.0 - 1e-6)
        sc_sum = float(-np.log(p_obs).sum())
        p_over = np.clip(pmf @ gt_mask, 1e-6, 1.0 - 1e-6)
        hc_sum = float((-(y_over * np.log(p_over) + (1.0 - y_over) * np.log(1.0 - p_over))).mean(axis=1).sum())
        total_loss += 0.5 * (sc_sum + hc_sum)
    return total_loss / float(n)


def fit_handicap_hypothesis(
    hyp_id: str,
    train_df: pd.DataFrame,
    warm_params: Optional[Dict[str, Any]] = None,
    train_arrs: Optional[Dict[str, Any]] = None,
) -> Dict[str, Any]:
    """Fit Target B parameters strictly on train_df (< 2025-01-01)."""
    arrs = train_arrs if train_arrs is not None else _preextract_hcap_arrays(train_df)
    wp = warm_params or {}

    if hyp_id == "hcap_baseline_v0":
        def _unpack(th: np.ndarray) -> Dict[str, Any]:
            return {"b0": 0.405, "slope_avg": float(th[0]), "sigma_match": 0.0}
        th0 = np.array([0.088])
    elif hyp_id == "hcap_h1_gh_match_form_overdispersion":
        def _unpack(th: np.ndarray) -> Dict[str, Any]:
            return {
                "b0": float(th[0]),
                "slope_avg": float(th[1]),
                "sigma_match": math.exp(np.clip(float(th[2]), -4.0, 0.3)),
            }
        th0 = np.array([wp.get("b0", 0.405), wp.get("slope_avg", 0.095), math.log(max(wp.get("sigma_match", 0.28), 0.05))])
    elif hyp_id == "hcap_h2_format_tier_b0_and_sigma":
        def _unpack(th: np.ndarray) -> Dict[str, Any]:
            return {
                "b0": float(th[0]),
                "slope_avg": float(th[1]),
                "sigma_match": math.exp(np.clip(float(th[2]), -4.0, 0.3)),
                "b0_avg": float(th[3]),
                "b0_stg": float(th[4]),
                "b0_ft": float(th[5]),
                "sig_ft": float(th[6]),
                "sig_stg": float(th[7]),
            }
        th0 = np.array([
            wp.get("b0", 0.405), wp.get("slope_avg", 0.095), math.log(max(wp.get("sigma_match", 0.28), 0.05)),
            0.10, 0.05, 0.0, -0.1, 0.0
        ])
    elif hyp_id == "hcap_h3_multi_signal_skill_and_break_asym":
        def _unpack(th: np.ndarray) -> Dict[str, Any]:
            return {
                "b0": float(th[0]),
                "slope_avg": float(th[1]),
                "sigma_match": math.exp(np.clip(float(th[2]), -4.0, 0.3)),
                "b0_avg": float(th[3]),
                "b0_stg": float(th[4]),
                "b0_ft": float(th[5]),
                "sig_ft": float(th[6]),
                "sig_stg": float(th[7]),
                "slope_elo": float(th[8]),
                "slope_stg_split": float(th[9]),
                "slope_cva": float(th[10]),
                "slope_mom": float(th[11]),
                "b_hold_own": float(th[12]),
                "b_brk_opp": float(th[13]),
                "b0_eta_abs": float(th[14]),
            }
        th0 = np.array([
            wp.get("b0", 0.405), wp.get("slope_avg", 0.090), math.log(max(wp.get("sigma_match", 0.28), 0.05)),
            wp.get("b0_avg", 0.10), wp.get("b0_stg", 0.05), wp.get("b0_ft", 0.0),
            wp.get("sig_ft", -0.1), wp.get("sig_stg", 0.0),
            0.15, 0.02, 0.04, 0.0, 0.03, 0.03, 0.0,
        ])
    elif hyp_id == "hcap_h4_heteroscedastic_vol_epistemic_sigma":
        def _unpack(th: np.ndarray) -> Dict[str, Any]:
            return {
                "b0": float(np.clip(th[0], 0.28, 0.72)),
                "slope_avg": float(th[1]),
                "sigma_match": math.exp(np.clip(float(th[2]), -4.0, 0.3)),
                "b0_avg": float(np.clip(th[3], -0.20, 0.20)),
                "b0_stg": float(np.clip(th[4], -0.20, 0.20)),
                "b0_ft": float(np.clip(th[5], -0.15, 0.15)),
                "sig_ft": float(th[6]),
                "sig_stg": float(th[7]),
                "slope_elo": float(th[8]),
                "slope_stg_split": float(th[9]),
                "slope_cva": float(th[10]),
                "slope_mom": float(th[11]),
                "b_hold_own": float(np.clip(th[12], -0.20, 0.20)),
                "b_brk_opp": float(np.clip(th[13], -0.20, 0.20)),
                "b0_eta_abs": float(np.clip(th[14], -0.15, 0.15)),
                "sig_vol": float(th[15]),
                "tau_ep": math.exp(np.clip(float(th[16]), -5.0, 1.5)),
            }
        th0 = np.array([
            np.clip(wp.get("b0", 0.50), 0.30, 0.70), wp.get("slope_avg", 0.075), math.log(max(wp.get("sigma_match", 0.30), 0.05)),
            np.clip(wp.get("b0_avg", 0.08), -0.15, 0.15), np.clip(wp.get("b0_stg", 0.06), -0.15, 0.15), np.clip(wp.get("b0_ft", 0.0), -0.10, 0.10),
            wp.get("sig_ft", -0.15), wp.get("sig_stg", -0.10),
            wp.get("slope_elo", 0.40), wp.get("slope_stg_split", 0.03), wp.get("slope_cva", 0.03),
            wp.get("slope_mom", 0.0), np.clip(wp.get("b_hold_own", 0.02), -0.15, 0.15), np.clip(wp.get("b_brk_opp", 0.02), -0.15, 0.15),
            0.0, 0.05, math.log(0.90),
        ])
    elif hyp_id == "hcap_h5_markov_leg_momentum_dp":
        base_p = dict(wp) if "tau_ep" in wp else fit_handicap_hypothesis("hcap_h4_heteroscedastic_vol_epistemic_sigma", train_df, train_arrs=arrs)
        def _unpack(th: np.ndarray) -> Dict[str, Any]:
            p = dict(base_p)
            p["b0"] = float(np.clip(th[0], 0.28, 0.72))
            p["sigma_match"] = math.exp(np.clip(float(th[1]), -4.0, 0.3))
            p["gamma_mom"] = float(np.clip(th[2], -0.35, 0.35))
            return p
        th0 = np.array([base_p["b0"], math.log(max(base_p["sigma_match"], 0.05)), 0.02])
    elif hyp_id == "hcap_h6_heavy_tail_t_shock_and_bull_tilt":
        base_p = dict(wp) if "tau_ep" in wp else fit_handicap_hypothesis("hcap_h4_heteroscedastic_vol_epistemic_sigma", train_df, train_arrs=arrs)
        def _unpack(th: np.ndarray) -> Dict[str, Any]:
            p = dict(base_p)
            p["sigma_match"] = math.exp(np.clip(float(th[0]), -4.0, 0.3))
            p["bull_slope"] = float(np.clip(th[1], -0.8, 0.8))
            p["tail_mix_w"] = float(expit(th[2]) * 0.45)
            p["tail_scale"] = float(1.1 + 1.9 * expit(th[3]))
            return p
        th0 = np.array([math.log(max(base_p["sigma_match"], 0.05)), 0.20, -1.5, 0.0])
    else:
        raise ValueError(f"Unknown Target B hypothesis: {hyp_id}")

    n_tr = float(len(train_df))
    l2_pen = 5.0

    def _obj(th: np.ndarray) -> float:
        pr = _unpack(th)
        loss = _fast_hcap_joint_ll(arrs, pr, use_gh5=True)
        pen = 0.0
        if hyp_id not in ("hcap_h5_markov_leg_momentum_dp", "hcap_h6_heavy_tail_t_shock_and_bull_tilt") and len(th) > 3:
            pen = 0.5 * (l2_pen / n_tr) * float(np.sum(th[3:] ** 2))
        return float(loss + pen)

    res = minimize(_obj, th0, method="L-BFGS-B", options={"maxiter": 45, "ftol": 1e-8})
    out = _unpack(res.x)
    out["train_joint_ll"] = float(res.fun)
    return out


# ==============================================================================
# 5. SYMMETRY VERIFICATION, RUNNER & JSON ARTIFACT EXPORT
# ==============================================================================
def verify_checkout_symmetry(params: Dict[str, Any], sample_df: pd.DataFrame) -> float:
    sub = sample_df.iloc[:100].reset_index(drop=True)
    sw = _swap_df_players(sub)
    pm, p1, p2 = _predict_ev_checkout_probs(sub, params)
    pm_s, p1_s, p2_s = _predict_ev_checkout_probs(sw, params)
    err = max(
        float(np.max(np.abs(pm - pm_s))),
        float(np.max(np.abs(p1 - p2_s))),
        float(np.max(np.abs(p2 - p1_s))),
    )
    assert err < 1e-9, f"Checkout player-exchangeability symmetry failed: max_err={err}"
    return err


def verify_handicap_symmetry(params: Dict[str, Any], sample_df: pd.DataFrame) -> float:
    sub = sample_df.iloc[:150].reset_index(drop=True)
    sw = _swap_df_players(sub)
    pmf_a = _predict_handicap_from_params(sub, params)
    pmf_b = _predict_handicap_from_params(sw, params)
    max_err = 0.0
    for ft, (idx_a, pa) in pmf_a.items():
        idx_b, pb = pmf_b[ft]
        assert np.array_equal(idx_a, idx_b)
        # Swapping P1 <-> P2 swaps cols 0..F-1 with cols F..2F-1
        pb_flipped = np.concatenate([pb[:, ft:], pb[:, :ft]], axis=1)
        max_err = max(max_err, float(np.max(np.abs(pa - pb_flipped))))
    assert max_err < 1e-9, f"Handicap player-exchangeability symmetry failed: max_err={max_err}"
    return max_err


def run_target_a(co_df: pd.DataFrame, log_tsv: bool = False) -> Tuple[List[Dict[str, Any]], Dict[str, Any]]:
    tr = co_df[co_df["match_date"] < HOLDOUT_START].reset_index(drop=True)
    te = co_df[co_df["match_date"] >= HOLDOUT_START].reset_index(drop=True)
    cl_te = te["tournament_cluster"].values

    hyps = [
        ("co_baseline_v0", "Pooled equal-legs EV baseline (constant per-leg hazard q0(T))"),
        ("co_h1_exact_dp_legs_ev", "Exact EV PGF over GH-integrated DP scorelines + 3DA skill hazard"),
        ("co_h2_cva_ton_efficiency", "+ Causal CVA, 100+ CO%, empirical 101+/121+ leg-hazard priors on H1"),
        ("co_h3_scoring_pace_zone_landing", "+ Scoring pace (F9/140+/180/DW) & 101-170 zone-landing vs skip on H1"),
        ("co_h4_opponent_pressure_spine", "+ Opponent pressure 3DA (opp_avg forces 100+ attempts vs layup) on H1"),
        ("co_h5_pressure_pbp_and_tail_slope", "+ Penalized PBP finishing/pressure/zone + non-proportional tail slope on H4"),
        ("co_h6_gh_form_coupling_and_frailty", "+ GH match-day form-hazard coupling & Gamma frailty survival on H4"),
    ]

    dp_te_cache = _precompute_co_dp_cache(te)
    results = []
    base_row_ll = None
    champ_row_ll = None
    champ_ll = float("inf")
    champ_info = None

    print(f"\n================ TARGET A: HIGHEST CHECKOUT O/U (Train n={len(tr):,}, Locked OOS n={len(te):,}) ================")
    for hid, desc in hyps:
        t0 = time.time()
        params = fit_checkout_hypothesis(hid, tr)
        sym_err = verify_checkout_symmetry(params, te)
        pm, p1, p2 = _predict_ev_checkout_probs(
            te, params, dp_cache=None if hid == "co_baseline_v0" else dp_te_cache
        )
        ev = eval_checkout_predictions(te, pm, p1, p2)
        rt = time.time() - t0

        if hid == "co_baseline_v0":
            base_row_ll = ev["joint_per_row"]
            champ_row_ll = ev["joint_per_row"]
            champ_ll = ev["joint_ll"]
            status = "BASELINE"
            gate_pass = False
            delta_base = 0.0
            p_base = 1.0
            p_champ = 1.0
            champ_info = {"hyp_id": hid, "params": params, "eval": ev}
        else:
            diff_base = ev["joint_per_row"] - base_row_ll
            diff_champ = ev["joint_per_row"] - champ_row_ll
            b_base = cluster_bootstrap_p(diff_base, cl_te)
            b_champ = cluster_bootstrap_p(diff_champ, cl_te)
            delta_base = float(ev["joint_ll"] - float(base_row_ll.mean()))
            delta_champ = float(ev["joint_ll"] - champ_ll)
            p_base = b_base["p_value"]
            p_champ = b_champ["p_value"]
            gate_pass = (
                (delta_base < -1e-6)
                and (delta_champ < -1e-6)
                and (p_base < 0.05)
                and (p_champ < 0.05)
                and (sym_err < 1e-9)
            )
            status = "KEEP" if gate_pass else "DISCARD"
            if gate_pass:
                champ_ll = ev["joint_ll"]
                champ_row_ll = ev["joint_per_row"]
                champ_info = {"hyp_id": hid, "params": params, "eval": ev}

        notes = (
            f"target=high_checkout | match_ll={ev['match_ou_ll']:.6f} core116_124_ll={ev['core_ou_ll']:.6f} "
            f"player_ll={ev['player_ou_ll']:.6f} | p_champ={p_champ:.5f} | "
            f"116.5={ev['line_lls']['116.5']:.5f} 120.5={ev['line_lls']['120.5']:.5f} 124.5={ev['line_lls']['124.5']:.5f}"
        )
        print(
            f"  {hid:36s} | JointLL={ev['joint_ll']:.6f} (Match={ev['match_ou_ll']:.6f}, Core={ev['core_ou_ll']:.6f}, "
            f"Player={ev['player_ou_ll']:.6f}, Brier={ev['brier']:.6f}) | dBase={delta_base:+.6f} "
            f"p_base={p_base:.5f} p_champ={p_champ:.5f} | {status} ({rt:.1f}s)",
            flush=True,
        )
        if log_tsv:
            append_experiment_tsv(
                hypothesis=f"{hid}: {desc}",
                status=status,
                gate_pass=gate_pass,
                primary_metric="high_co_joint_ll",
                log_loss=ev["joint_ll"],
                brier=ev["brier"],
                mae=None,
                rmse=None,
                delta_ll_vs_baseline=delta_base,
                bootstrap_p_value=p_champ if hid != "co_baseline_v0" else 1.0,
                oos_n=len(te),
                runtime_sec=rt,
                notes=notes,
            )
        results.append(
            {
                "hyp_id": hid,
                "desc": desc,
                "target": "Highest Checkout O/U",
                "joint_ll": ev["joint_ll"],
                "match_ou_ll": ev["match_ou_ll"],
                "core_ou_ll": ev["core_ou_ll"],
                "player_ou_ll": ev["player_ou_ll"],
                "brier": ev["brier"],
                "delta_vs_base": delta_base,
                "p_vs_base": p_base,
                "p_vs_champ": p_champ,
                "status": status,
                "gate_pass": gate_pass,
                "params": params,
            }
        )
    return results, champ_info


def run_target_b(hcap_df: pd.DataFrame, log_tsv: bool = False) -> Tuple[List[Dict[str, Any]], Dict[str, Any]]:
    tr = hcap_df[hcap_df["match_date"] < HOLDOUT_START].reset_index(drop=True)
    te = hcap_df[hcap_df["match_date"] >= HOLDOUT_START].reset_index(drop=True)
    cl_te = te["tournament_cluster"].values

    hyps = [
        ("hcap_baseline_v0", "i.i.d. alternating-throw DP (b0=0.405, sigma_match=0, 3DA slope only)"),
        ("hcap_h1_gh_match_form_overdispersion", "+ Gauss-Hermite match-day form variance sigma_match > 0 + fitted b0"),
        ("hcap_h2_format_tier_b0_and_sigma", "+ Skill/stage/format-adaptive hold advantage b0 & format/stage sigma_match"),
        ("hcap_h3_multi_signal_skill_and_break_asym", "+ Causal leg-share Elo, stage-split, CVA, momentum, hold/break asymmetry"),
        ("hcap_h4_heteroscedastic_vol_epistemic_sigma", "+ Player-pair 3DA volatility & epistemic uncertainty in sigma_match"),
        ("hcap_h5_markov_leg_momentum_dp", "+ Exact 2-state Markov leg-to-leg momentum DP on top of GH sigma_match"),
        ("hcap_h6_heavy_tail_t_shock_and_bull_tilt", "+ Heavy-tailed normal scale-mixture shocks & skill-tilted bull-off"),
    ]

    results = []
    base_row_ll = None
    champ_row_ll = None
    champ_ll = float("inf")
    champ_info = None

    print(f"\n================ TARGET B: MATCH LEG-HANDICAP / SPREAD (Train n={len(tr):,}, Locked OOS n={len(te):,}) ================", flush=True)
    tr_arrs = _preextract_hcap_arrays(tr)
    last_good_params: Optional[Dict[str, Any]] = None
    for hid, desc in hyps:
        t0 = time.time()
        params = fit_handicap_hypothesis(hid, tr, warm_params=last_good_params, train_arrs=tr_arrs)
        sym_err = verify_handicap_symmetry(params, te)
        pmf_te = _predict_handicap_from_params(te, params)
        ev = eval_handicap_predictions(te, pmf_te)
        rt = time.time() - t0
        if hid in (
            "hcap_h1_gh_match_form_overdispersion",
            "hcap_h2_format_tier_b0_and_sigma",
            "hcap_h3_multi_signal_skill_and_break_asym",
            "hcap_h4_heteroscedastic_vol_epistemic_sigma",
        ):
            last_good_params = params

        if hid == "hcap_baseline_v0":
            base_row_ll = ev["joint_per_row"]
            champ_row_ll = ev["joint_per_row"]
            champ_ll = ev["joint_ll"]
            status = "BASELINE"
            gate_pass = False
            delta_base = 0.0
            p_base = 1.0
            p_champ = 1.0
            champ_info = {"hyp_id": hid, "params": params, "eval": ev}
        else:
            diff_base = ev["joint_per_row"] - base_row_ll
            diff_champ = ev["joint_per_row"] - champ_row_ll
            b_base = cluster_bootstrap_p(diff_base, cl_te)
            b_champ = cluster_bootstrap_p(diff_champ, cl_te)
            delta_base = float(ev["joint_ll"] - float(base_row_ll.mean()))
            delta_champ = float(ev["joint_ll"] - champ_ll)
            p_base = b_base["p_value"]
            p_champ = b_champ["p_value"]
            gate_pass = (
                (delta_base < -1e-6)
                and (delta_champ < -1e-6)
                and (p_base < 0.05)
                and (p_champ < 0.05)
                and (sym_err < 1e-9)
            )
            status = "KEEP" if gate_pass else "DISCARD"
            if gate_pass:
                champ_ll = ev["joint_ll"]
                champ_row_ll = ev["joint_per_row"]
                champ_info = {"hyp_id": hid, "params": params, "eval": ev}

        notes = (
            f"target=leg_handicap | sc_nll={ev['scoreline_nll']:.6f} hcap_ll={ev['hcap_ou_ll']:.6f} "
            f"win_ll={ev['match_win_ll']:.6f} crps={ev['crps']:.5f} stage_ll={ev['stage_joint_ll']:.5f} "
            f"sig={params.get('sigma_match', 0.0):.4f} | p_champ={p_champ:.5f}"
        )
        print(
            f"  {hid:42s} | JointLL={ev['joint_ll']:.6f} (ScNLL={ev['scoreline_nll']:.6f}, "
            f"HcapLL={ev['hcap_ou_ll']:.6f}, CRPS={ev['crps']:.5f}, StageLL={ev['stage_joint_ll']:.5f}) | "
            f"dBase={delta_base:+.6f} p_base={p_base:.5f} p_champ={p_champ:.5f} | {status} ({rt:.1f}s)",
            flush=True,
        )
        if log_tsv:
            append_experiment_tsv(
                hypothesis=f"{hid}: {desc}",
                status=status,
                gate_pass=gate_pass,
                primary_metric="leg_hcap_joint_ll",
                log_loss=ev["joint_ll"],
                brier=ev["brier"],
                mae=ev["mae"],
                rmse=ev["crps"],  # log CRPS in rmse slot for compactness + in notes
                delta_ll_vs_baseline=delta_base,
                bootstrap_p_value=p_champ if hid != "hcap_baseline_v0" else 1.0,
                oos_n=len(te),
                runtime_sec=rt,
                notes=notes,
            )
        results.append(
            {
                "hyp_id": hid,
                "desc": desc,
                "target": "Match Leg-Handicap",
                "joint_ll": ev["joint_ll"],
                "scoreline_nll": ev["scoreline_nll"],
                "hcap_ou_ll": ev["hcap_ou_ll"],
                "match_win_ll": ev["match_win_ll"],
                "crps": ev["crps"],
                "brier": ev["brier"],
                "mae": ev["mae"],
                "stage_joint_ll": ev["stage_joint_ll"],
                "delta_vs_base": delta_base,
                "p_vs_base": p_base,
                "p_vs_champ": p_champ,
                "status": status,
                "gate_pass": gate_pass,
                "params": params,
            }
        )
    return results, champ_info


def export_promoted_json_artifacts(
    co_df: pd.DataFrame,
    hcap_df: pd.DataFrame,
    co_champ: Optional[Dict[str, Any]],
    hcap_champ: Optional[Dict[str, Any]],
    co_results: List[Dict[str, Any]],
    hcap_results: List[Dict[str, Any]],
) -> List[Path]:
    """
    Refit promoted champion architectures on all available causal data (up to 2026-12-31)
    and write compact, versioned JSON specs to data-raw/output/itg_r2/.
    """
    ITG_R2_DIR.mkdir(parents=True, exist_ok=True)
    written: List[Path] = []
    now_utc = dt.datetime.now(dt.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")

    if co_champ is not None and co_champ["hyp_id"] != "co_baseline_v0":
        hid = co_champ["hyp_id"]
        print(f"\n[export] Refitting Target A champion ({hid}) on full 2024-2026 causal PBP (n={len(co_df):,})...")
        full_params = fit_checkout_hypothesis(hid, co_df)
        verify_checkout_symmetry(full_params, co_df)
        oos_ev = co_champ["eval"]
        base_r = co_results[0]
        champ_r = [r for r in co_results if r["hyp_id"] == hid][0]
        spec = {
            "schema_version": 1,
            "model_version": hid,
            "market": "highest_checkout_ou",
            "fitted_at_utc": now_utc,
            "n_train_full": int(len(co_df)),
            "train_date_min": str(co_df["match_date"].min().date()),
            "train_date_max": str(co_df["match_date"].max().date()),
            "locked_oos_validation": {
                "oos_window": "2025-01-01..2026-12-31",
                "oos_n_matches": int((co_df["match_date"] >= HOLDOUT_START).sum()),
                "primary_metric": "high_co_joint_ll",
                "baseline_joint_ll": round(float(base_r["joint_ll"]), 6),
                "champion_joint_ll": round(float(oos_ev["joint_ll"]), 6),
                "delta_vs_baseline": round(float(champ_r["delta_vs_base"]), 6),
                "cluster_bootstrap_p_vs_baseline": round(float(champ_r["p_vs_base"]), 6),
                "match_ou_ll": round(float(oos_ev["match_ou_ll"]), 6),
                "core_116_124_ou_ll": round(float(oos_ev["core_ou_ll"]), 6),
                "player_ou_ll": round(float(oos_ev["player_ou_ll"]), 6),
                "brier": round(float(oos_ev["brier"]), 6),
                "line_lls": {k: round(float(v), 6) for k, v in oos_ev["line_lls"].items()},
            },
            "thresholds": {
                "match_lines": [float(x) for x in MATCH_CO_LINES],
                "player_lines": [float(x) for x in PLAYER_CO_LINES],
            },
            "hazard_model": {
                "alpha_match": [round(float(x), 8) for x in full_params["alpha_m"]],
                "alpha_player": [round(float(x), 8) for x in full_params["alpha_p"]],
                "features": list(full_params["features"]),
                "weights": [round(float(x), 8) for x in full_params["w"]],
                "tail_beta_avg": round(float(full_params.get("tail_beta_avg", 0.0)), 8),
                "gamma_form": round(float(full_params.get("gamma_form", 0.0)), 8),
                "inv_r_frailty": round(float(full_params.get("inv_r", 0.0)), 8),
                "best_l2": float(full_params.get("best_l2", 0.0)),
            },
            "dp_engine": {
                "b0": float(full_params.get("b0", 0.45)),
                "eta_slope": float(full_params.get("eta_slope", 0.088)),
                "match_form_sd": float(full_params.get("msd", 0.25)),
                "match_form_sd_sets": float(full_params.get("msd_sets", 0.35)),
                "gh_z": [round(float(x), 8) for x in GH_Z7],
                "gh_w": [round(float(x), 10) for x in GH_W7],
            },
            "feature_centers": {
                "avg_center": 88.0,
                "avg_scale": 8.0,
                "cva_scale": 0.03,
                "ton_co_pct_center": 0.085,
                "ton_co_pct_scale": 0.025,
                "q101_prior": 0.100,
                "q121_prior": 0.044,
                "land_ton_center": 0.69,
                "land_ton_scale": 0.14,
                "skip_ton_center": 0.35,
                "skip_ton_scale": 0.08,
                "f9_gap_center": 8.0,
                "f9_gap_scale": 4.0,
                "r140_center": 0.16,
                "r140_scale": 0.05,
                "r180_center": 0.22,
                "r180_scale": 0.10,
                "dw_center": 15.5,
                "dw_scale": 1.0,
                "f9_center": 96.0,
                "f9_scale": 8.0,
                "press_ton_center": 0.098,
                "press_ton_scale": 0.03,
                "unpress_layup_center": 0.395,
                "unpress_layup_scale": 0.06,
                "pbp_evidence_prior_legs": 30.0,
            },
        }
        fp = ITG_R2_DIR / "model_high_checkout_v1.json"
        with open(fp, "w", encoding="utf-8", newline="\n") as f:
            json.dump(spec, f, indent=2)
            f.write("\n")
        written.append(fp)
        print(f"[export] Wrote {fp} ({fp.stat().st_size:,} bytes)")

    if hcap_champ is not None and hcap_champ["hyp_id"] != "hcap_baseline_v0":
        hid = hcap_champ["hyp_id"]
        print(f"\n[export] Refitting Target B champion ({hid}) on full 2022-2026 leg archive (n={len(hcap_df):,})...", flush=True)
        full_arrs = _preextract_hcap_arrays(hcap_df)
        if hid in ("hcap_h5_markov_leg_momentum_dp", "hcap_h6_heavy_tail_t_shock_and_bull_tilt"):
            h4_full = fit_handicap_hypothesis(
                "hcap_h4_heteroscedastic_vol_epistemic_sigma",
                hcap_df,
                warm_params=hcap_champ["params"],
                train_arrs=full_arrs,
            )
            full_params = fit_handicap_hypothesis(hid, hcap_df, warm_params=h4_full, train_arrs=full_arrs)
        else:
            full_params = fit_handicap_hypothesis(hid, hcap_df, warm_params=hcap_champ["params"], train_arrs=full_arrs)
        verify_handicap_symmetry(full_params, hcap_df)
        oos_ev = hcap_champ["eval"]
        base_r = hcap_results[0]
        champ_r = [r for r in hcap_results if r["hyp_id"] == hid][0]
        spec = {
            "schema_version": 1,
            "model_version": hid,
            "market": "match_leg_handicap_spread",
            "fitted_at_utc": now_utc,
            "n_train_full": int(len(hcap_df)),
            "train_date_min": str(hcap_df["match_date"].min().date()),
            "train_date_max": str(hcap_df["match_date"].max().date()),
            "locked_oos_validation": {
                "oos_window": "2025-01-01..2026-12-31",
                "oos_n_matches": int((hcap_df["match_date"] >= HOLDOUT_START).sum()),
                "oos_stage_n_matches": int(oos_ev["stage_n"]),
                "primary_metric": "leg_hcap_joint_ll",
                "baseline_joint_ll": round(float(base_r["joint_ll"]), 6),
                "champion_joint_ll": round(float(oos_ev["joint_ll"]), 6),
                "delta_vs_baseline": round(float(champ_r["delta_vs_base"]), 6),
                "cluster_bootstrap_p_vs_baseline": round(float(champ_r["p_vs_base"]), 6),
                "scoreline_nll": round(float(oos_ev["scoreline_nll"]), 6),
                "handicap_ou_ll": round(float(oos_ev["hcap_ou_ll"]), 6),
                "match_win_ll": round(float(oos_ev["match_win_ll"]), 6),
                "crps": round(float(oos_ev["crps"]), 6),
                "brier": round(float(oos_ev["brier"]), 6),
                "mae": round(float(oos_ev["mae"]), 6),
                "stage_joint_ll": round(float(oos_ev["stage_joint_ll"]), 6),
            },
            "parameters": {
                k: round(float(v), 8)
                for k, v in full_params.items()
                if k != "train_joint_ll"
            },
            "quadrature": {
                "gh_z": [round(float(x), 8) for x in GH_Z7],
                "gh_w": [round(float(x), 10) for x in GH_W7],
            },
            "feature_centers": {
                "mean_avg_center": 85.0,
                "mean_avg_scale": 8.0,
                "ft_ref": 6.0,
                "hold_center": 0.60,
                "hold_scale": 0.06,
                "break_center": 0.40,
                "break_scale": 0.06,
                "cva_scale": 0.03,
                "vol_center": 5.8,
                "vol_scale": 1.0,
                "epistemic_offset": 2.0,
                "b0_clamp": [0.22, 0.78],
                "pbp_evidence_prior_legs": 30.0,
            },
        }
        fp = ITG_R2_DIR / "model_leg_handicap_v1.json"
        with open(fp, "w", encoding="utf-8", newline="\n") as f:
            json.dump(spec, f, indent=2)
            f.write("\n")
        written.append(fp)
        print(f"[export] Wrote {fp} ({fp.stat().st_size:,} bytes)")

    return written


def main() -> None:
    parser = argparse.ArgumentParser(description="Locked-OOS Darts Checkout & Leg-Handicap Autoresearch")
    parser.add_argument("--rebuild-cache", action="store_true", help="Force rebuild of causal feature caches")
    parser.add_argument("--target", choices=["checkout", "handicap", "both"], default="both")
    parser.add_argument("--log", action="store_true", help="Append all trials to scripts/autoresearch/experiments.tsv")
    parser.add_argument("--export-models", action="store_true", help="Export winning models to data-raw/output/itg_r2/")
    args = parser.parse_args()

    co_df, hcap_df = build_and_cache_datasets(force=args.rebuild_cache)

    co_results: List[Dict[str, Any]] = []
    hcap_results: List[Dict[str, Any]] = []
    co_champ = None
    hcap_champ = None

    if args.target in ("checkout", "both"):
        co_results, co_champ = run_target_a(co_df, log_tsv=args.log)

    if args.target in ("handicap", "both"):
        hcap_results, hcap_champ = run_target_b(hcap_df, log_tsv=args.log)

    if args.export_models:
        export_promoted_json_artifacts(co_df, hcap_df, co_champ, hcap_champ, co_results, hcap_results)


if __name__ == "__main__":
    main()
