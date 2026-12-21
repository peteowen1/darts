#!/usr/bin/env python3
"""
11_build_wc2027_explorer.py
Build the WC 2027 Multi-Level Darts Explorer Data Pipeline.

Fetches all completed WC 2027 matches with play-by-play from the live ITG worker,
computes exact per-dart Leg / Set / Match / Title-Leverage WPA matching
darts/match.qmd (createLegSolver, buildPlayerMidVisitModel, solveMidVisitLegProb,
solveMatchState, calibrateHoldRates, placeDartInBed), and exports 6 compact
browser-safe (hyparquet: ZERO int64, ZERO NaN/Inf, Snappy) Parquet tables into
data-raw/output/itg_r2/.
"""

from __future__ import annotations

import concurrent.futures
import json
import math
import os
import re
import sys
import time
import unicodedata
import urllib.error
import urllib.request
from pathlib import Path
from typing import Any

import numpy as np
import pyarrow as pa
import pyarrow.parquet as pq

# ---------------------------------------------------------------------------
# Constants & Paths
# ---------------------------------------------------------------------------
REPO_ROOT = Path(__file__).resolve().parents[1]
ITG_R2_DIR = REPO_ROOT / "data-raw" / "output" / "itg_r2"
LIVE_API_URL = "https://inthegame-api.pete-owen1.workers.dev/darts/wc2027/live"
PBP_API_URL = "https://inthegame-api.pete-owen1.workers.dev/darts/wc2027/pbp?id="
R2_BASE_URL = "https://data.inthegame.blog/darts/"
USER_AGENT = "InTheGame-DartsPipeline/1.0"

BOGEY_SCORES = frozenset([159, 162, 163, 165, 166, 168, 169])
TWO_DART_BULL_OUTS = frozenset([101, 104, 107, 110])

STUDIO_SEG_ORDER = [20, 1, 18, 4, 13, 6, 10, 15, 2, 17, 3, 19, 7, 16, 8, 11, 14, 9, 12, 5]
STUDIO_SEG_IDX = {s: i for i, s in enumerate(STUDIO_SEG_ORDER)}

BOARD_BULL_INNER = 6.35
BOARD_BULL_OUTER = 15.9
BOARD_TREBLE_IN = 99.0
BOARD_TREBLE_OUT = 107.0
BOARD_DOUBLE_IN = 162.0
BOARD_DOUBLE_OUT = 170.0


# ---------------------------------------------------------------------------
# Helpers & Key Normalization (matches match.qmd)
# ---------------------------------------------------------------------------
def norm_key(s: Any) -> str:
    text = str(s or "")
    text = unicodedata.normalize("NFD", text)
    text = "".join(ch for ch in text if unicodedata.category(ch) != "Mn")
    text = re.sub(r"[^a-z0-9]+", " ", text.lower()).strip()
    return "frederick krueger" if text == "fred krueger" else text


def short_name(name: str) -> str:
    parts = str(name or "").strip().split()
    return parts[-1] if len(parts) > 1 else (parts[0] if parts else "")


def is_finite(x: Any) -> bool:
    try:
        v = float(x)
        return math.isfinite(v)
    except (TypeError, ValueError):
        return False


def safe_float(x: Any, default: float = 0.0) -> float:
    try:
        v = float(x)
        return v if math.isfinite(v) else default
    except (TypeError, ValueError):
        return default


def safe_int(x: Any, default: int = 0) -> int:
    try:
        v = float(x)
        return int(round(v)) if math.isfinite(v) else default
    except (TypeError, ValueError):
        return default


def clamp(v: float, lo: float = 1e-6, hi: float = 1.0 - 1e-6) -> float:
    return lo if v < lo else (hi if v > hi else v)


def logit(p: float) -> float:
    c = clamp(p)
    return math.log(c / (1.0 - c))


def sig(x: float) -> float:
    if x >= 0:
        z = math.exp(-x)
        return 1.0 / (1.0 + z)
    z = math.exp(x)
    return z / (1.0 + z)


# ---------------------------------------------------------------------------
# HTTP & Reference Parquet Loaders
# ---------------------------------------------------------------------------
def http_get_bytes(url: str, timeout: int = 25, retries: int = 3) -> bytes:
    last_err: Exception | None = None
    for attempt in range(retries):
        req = urllib.request.Request(url, headers={"User-Agent": USER_AGENT})
        try:
            with urllib.request.urlopen(req, timeout=timeout) as resp:
                return resp.read()
        except Exception as exc:
            last_err = exc
            if attempt < retries - 1:
                time.sleep(0.5 * (attempt + 1))
    raise RuntimeError(f"Failed GET {url}: {last_err}")


def fetch_json(url: str, timeout: int = 25, retries: int = 3) -> Any:
    return json.loads(http_get_bytes(url, timeout=timeout, retries=retries).decode("utf-8"))


def load_ref_parquet(filename: str) -> list[dict[str, Any]]:
    local_path = ITG_R2_DIR / filename
    if local_path.exists():
        tbl = pq.read_table(local_path)
        return tbl.to_pylist()
    # Fallback to live R2 (e.g. in GitHub Actions if partial build)
    raw = http_get_bytes(R2_BASE_URL + filename, timeout=30, retries=3)
    tbl = pq.read_table(pa.BufferReader(raw))
    return tbl.to_pylist()


# ---------------------------------------------------------------------------
# Exact PDC Set / Match Markov DP Engine (matches match.qmd lines 667-771)
# ---------------------------------------------------------------------------
def prob_win_set(
    p_hold1: float,
    p_hold2: float,
    l1: int,
    l2: int,
    leg_starter: int,
    is_decider: bool,
) -> float:
    memo: dict[tuple[int, int, int], float] = {}
    p1_throw = p_hold1
    p1_recv = 1.0 - p_hold2

    def dp(a: int, b: int, st: int) -> float:
        if not is_decider:
            if a >= 3:
                return 1.0
            if b >= 3:
                return 0.0
        else:
            if a >= 3 and a - b >= 2:
                return 1.0
            if b >= 3 and b - a >= 2:
                return 0.0
            if a == 6:
                return 1.0
            if b == 6:
                return 0.0
            if a == 5 and b == 5:
                # Sudden-death 11th leg is decided by a fresh bull-off (50/50 throw)
                return 0.5 * p1_throw + 0.5 * p1_recv
        key = (a, b, st)
        if key in memo:
            return memo[key]
        p_leg = p1_throw if st == 1 else p1_recv
        next_st = 2 if st == 1 else 1
        val = p_leg * dp(a + 1, b, next_st) + (1.0 - p_leg) * dp(a, b + 1, next_st)
        memo[key] = val
        return val

    return dp(l1, l2, leg_starter)


def solve_match_state(
    p_hold1: float,
    p_hold2: float,
    best_of_sets: int,
    s1: int,
    s2: int,
    l1: int,
    l2: int,
    set_starter: int,
    leg_starter: int,
) -> float:
    target = math.ceil(best_of_sets / 2)
    if s1 >= target:
        return 1.0
    if s2 >= target:
        return 0.0

    p_set_norm1 = prob_win_set(p_hold1, p_hold2, 0, 0, 1, False)
    p_set_norm2 = prob_win_set(p_hold1, p_hold2, 0, 0, 2, False)
    p_set_dec1 = prob_win_set(p_hold1, p_hold2, 0, 0, 1, True)
    p_set_dec2 = prob_win_set(p_hold1, p_hold2, 0, 0, 2, True)

    is_cur_decider = s1 == target - 1 and s2 == target - 1
    p_cur_set = prob_win_set(p_hold1, p_hold2, l1, l2, leg_starter, is_cur_decider)

    dist: dict[tuple[int, int, int], float] = {}

    def add_prob(a: int, b: int, st: int, prob: float) -> None:
        if prob <= 0.0:
            return
        k = (a, b, st)
        dist[k] = dist.get(k, 0.0) + prob

    next_set_starter = 2 if set_starter == 1 else 1
    add_prob(s1 + 1, s2, next_set_starter, p_cur_set)
    add_prob(s1, s2 + 1, next_set_starter, 1.0 - p_cur_set)

    p1_win = 0.0
    for total_played in range(s1 + s2 + 1, best_of_sets + 1):
        layer = [(a, b, st, prob) for (a, b, st), prob in dist.items() if a + b == total_played]
        for a, b, st, prob in layer:
            if a >= target or b >= target:
                if a > b:
                    p1_win += prob
                continue
            dec = a == target - 1 and b == target - 1
            if dec:
                p_win_next = p_set_dec1 if st == 1 else p_set_dec2
            else:
                p_win_next = p_set_norm1 if st == 1 else p_set_norm2
            nst = 2 if st == 1 else 1
            add_prob(a + 1, b, nst, prob * p_win_next)
            add_prob(a, b + 1, nst, prob * (1.0 - p_win_next))

    return p1_win


def calibrate_hold_rates(
    p_hold1: float,
    p_hold2: float,
    best_of_sets: int,
    target_p1: float,
    first_set_starter: int = 1,
) -> tuple[float, float]:
    if not is_finite(target_p1) or target_p1 <= 0.001 or target_p1 >= 0.999:
        return (p_hold1, p_hold2)
    c_logit = lambda p: math.log(clamp(p, 0.02, 0.98) / (1.0 - clamp(p, 0.02, 0.98)))
    avg_hold = 0.5 * (c_logit(p_hold1) + c_logit(p_hold2))
    lo, hi = -3.0, 3.0
    for _ in range(42):
        mid = 0.5 * (lo + hi)
        w = solve_match_state(
            sig(avg_hold + mid),
            sig(avg_hold - mid),
            best_of_sets,
            0,
            0,
            0,
            0,
            first_set_starter,
            first_set_starter,
        )
        if w < target_p1:
            lo = mid
        else:
            hi = mid
    d = 0.5 * (lo + hi)
    return (sig(avg_hold + d), sig(avg_hold - d))


# ---------------------------------------------------------------------------
# Exact Discrete 501 Leg & Mid-Visit Markov DP Solver (matches match.qmd 895-1331)
# ---------------------------------------------------------------------------
def build_checkout_curve(rows: list[dict[str, Any]] | None) -> np.ndarray:
    arr = np.zeros(171, dtype=np.float64)
    for r in range(2, 171):
        if r in BOGEY_SCORES:
            arr[r] = 0.0
            continue
        if r <= 40 and r % 2 == 0:
            arr[r] = 0.56 if r == 2 else (0.76 if r in (32, 16) else 0.72)
        elif r <= 40:
            arr[r] = 0.58
        elif r == 50:
            arr[r] = 0.58
        elif r <= 60:
            arr[r] = 0.54
        elif r <= 80:
            arr[r] = 0.44 - (r - 60) * 0.005
        elif r <= 100:
            arr[r] = 0.34 - (r - 80) * 0.003
        elif r <= 130:
            arr[r] = 0.22 - (r - 100) * 0.004
        else:
            arr[r] = max(0.025, 0.09 - (r - 130) * 0.0016)
    for row in rows or []:
        sc_raw = row.get("score_before")
        if sc_raw is None:
            sc_raw = row.get("score_rem")
        pr_raw = row.get("exp_checkout_prob")
        if pr_raw is None:
            pr_raw = row.get("raw_prob")
        if sc_raw is None or pr_raw is None:
            continue
        sc = int(sc_raw)
        pr = float(pr_raw)
        if 2 <= sc <= 170 and math.isfinite(pr) and 0.0 < pr < 1.0 and sc not in BOGEY_SCORES:
            arr[sc] = pr
    return arr


def _extract_visit_probs(prof: dict[str, Any] | None) -> tuple[float, float, float, float, float, float]:
    prof = prof or {}
    avg = safe_float(prof.get("avg_skill") or prof.get("itg_rating"), 92.0)
    raw_vals = [
        prof.get("p_visit_180"),
        prof.get("p_visit_140"),
        prof.get("p_visit_100"),
        prof.get("p_visit_60"),
        prof.get("p_visit_sub60"),
    ]
    f_vals = [float(v) if (v is not None and is_finite(v)) else float("nan") for v in raw_vals]
    p180, p140, p100, p60, p_sub = f_vals
    sum_raw = sum(v for v in f_vals if math.isfinite(v))
    if sum_raw > 0.5 and all(math.isfinite(v) for v in (p180, p140, p100, p60)):
        sub_use = p_sub if math.isfinite(p_sub) else max(0.0, 1.0 - p180 - p140 - p100 - p60)
        s = max(1e-6, p180 + p140 + p100 + p60 + sub_use)
        p180 /= s
        p140 /= s
        p100 /= s
        p60 /= s
        p_sub = max(0.0, 1.0 - p180 - p140 - p100 - p60)
    else:
        z = max(-2.5, min(2.5, (avg - 92.0) / 6.0))
        p180 = clamp(0.055 + 0.02 * z, 0.01, 0.16)
        p140 = clamp(0.155 + 0.04 * z, 0.05, 0.30)
        p100 = clamp(0.275 + 0.02 * z, 0.15, 0.38)
        p60 = clamp(0.32 - 0.04 * z, 0.18, 0.45)
        p_sub = max(0.03, 1.0 - p180 - p140 - p100 - p60)
        s = p180 + p140 + p100 + p60 + p_sub
        p180 /= s
        p140 /= s
        p100 /= s
        p60 /= s
        p_sub /= s
    cva_raw = prof.get("finishing_cva")
    cva = float(cva_raw) if (cva_raw is not None and is_finite(cva_raw)) else 0.0
    return p180, p140, p100, p60, p_sub, cva


def build_player_visit_cdf(
    prof: dict[str, Any] | None,
    base_co_curve: np.ndarray,
    max_visits: int = 18,
) -> np.ndarray:
    p180, p140, p100, p60, p_sub, cva = _extract_visit_probs(prof)
    open_scores = [180, 140, 160, 100, 125, 134, 60, 81, 95, 41, 45, 55]
    open_wts = [
        p180,
        p140 * 0.72,
        p140 * 0.28,
        p100 * 0.55,
        p100 * 0.25,
        p100 * 0.20,
        p60 * 0.35,
        p60 * 0.35,
        p60 * 0.30,
        p_sub * 0.45,
        p_sub * 0.35,
        p_sub * 0.20,
    ]
    cva_shift = cva * 4.0

    co_prob = np.zeros(502, dtype=np.float64)
    trans: list[list[tuple[int, float]]] = [[] for _ in range(502)]

    for r in range(2, 502):
        if r > 170:
            co_prob[r] = 0.0
            row_t: list[tuple[int, float]] = []
            for j in range(12):
                wt = open_wts[j]
                if wt <= 0.0:
                    continue
                nr = r - open_scores[j]
                if nr <= 1:
                    nr = 32 if r >= 172 else 40
                row_t.append((nr, wt))
            trans[r] = row_t
        elif r in BOGEY_SCORES:
            co_prob[r] = 0.0
            trans[r] = [(32, 0.45), (40, 0.30), (60, 0.25)]
        else:
            p_base = float(base_co_curve[r]) if base_co_curve[r] > 0.0 else 0.05
            p_co = clamp(sig(logit(p_base) + cva_shift), 0.005, 0.96)
            co_prob[r] = p_co
            miss = 1.0 - p_co
            if r <= 40 and r % 2 == 0:
                if r == 2:
                    trans[r] = [(2, miss)]
                elif r == 4:
                    trans[r] = [(4, miss * 0.50), (2, miss * 0.50)]
                else:
                    half = r >> 1
                    quarter = (half >> 1) if (half % 2 == 0 and half >= 4) else max(2, half - (half % 2))
                    trans[r] = [(r, miss * 0.35), (half, miss * 0.45), (quarter, miss * 0.20)]
            elif r <= 40:
                even_top = max(2, r - 1)
                even_half = max(2, (even_top >> 1) - ((even_top >> 1) % 2))
                trans[r] = [(even_top, miss * 0.50), (even_half, miss * 0.30), (r, miss * 0.20)]
            elif r <= 99:
                d1 = 32 if r >= 52 else 16
                d2 = 40 if r >= 60 else 20
                high = max(2, r - 20)
                trans[r] = [(d1, miss * 0.50), (d2, miss * 0.32), (high, miss * 0.18)]
            else:
                mid_leave = max(32, r - 75)
                hi_leave = max(40, r - 50)
                trans[r] = [
                    (32, miss * 0.30),
                    (40, miss * 0.22),
                    (mid_leave, miss * 0.28),
                    (hi_leave, miss * 0.20),
                ]

    F = np.zeros((max_visits + 1, 502), dtype=np.float64)
    F[0, 0] = 1.0
    for k in range(1, max_visits + 1):
        prev = F[k - 1]
        cur = F[k]
        cur[0] = 1.0
        for r in range(2, 502):
            acc = co_prob[r]
            for nr, wt in trans[r]:
                acc += wt * prev[nr]
            cur[r] = 1.0 if acc > 1.0 else acc
    return F


def build_player_mid_visit_model(
    prof: dict[str, Any] | None,
    base_co_curve: np.ndarray,
) -> dict[str, Any]:
    p180, p140, p100, p60, p_sub, cva = _extract_visit_probs(prof)
    open_scores = [180, 140, 160, 100, 125, 134, 60, 81, 95, 41, 45, 55]
    open_wts = [
        p180,
        p140 * 0.72,
        p140 * 0.28,
        p100 * 0.55,
        p100 * 0.25,
        p100 * 0.20,
        p60 * 0.35,
        p60 * 0.35,
        p60 * 0.30,
        p_sub * 0.45,
        p_sub * 0.35,
        p_sub * 0.20,
    ]
    open_mean = sum(sc * wt for sc, wt in zip(open_scores, open_wts))
    dart_mean = open_mean / 3.0

    p_wing = clamp(0.14 - (dart_mean - 31.0) * 0.008, 0.06, 0.24)
    p5 = p_wing * 0.55
    p1 = p_wing * 0.45
    p_t20 = clamp((dart_mean - 20.0 * (1.0 - p_wing) - 5.0 * p5 - 1.0 * p1) / 40.0, 0.12, 0.62)
    p_s20 = max(0.05, 1.0 - p_wing - p_t20)
    d1_open_pts = [60, 20, 5, 1]
    d1_open_wts = [p_t20, p_s20, p5, p1]
    d2_map: dict[int, float] = {}
    for a in range(4):
        for b in range(4):
            sc = d1_open_pts[a] + d1_open_pts[b]
            d2_map[sc] = d2_map.get(sc, 0.0) + d1_open_wts[a] * d1_open_wts[b]
    d2_open_pts = list(d2_map.keys())
    d2_open_wts = [d2_map[k] for k in d2_open_pts]

    cva_shift = cva * 4.0
    p_d = np.zeros(51, dtype=np.float64)
    for r in range(2, 41, 2):
        p_base = float(base_co_curve[r]) if base_co_curve[r] > 0.0 else 0.65
        p3 = clamp(sig(logit(p_base) + cva_shift), 0.01, 0.96)
        p_d[r] = clamp(1.0 - math.pow(1.0 - p3, 0.41), 0.16, 0.58)
    p_bull = clamp(sig(logit(0.255) + cva_shift), 0.12, 0.42)
    p_d[50] = p_bull
    p_setup = clamp(0.89 + cva * 0.5, 0.82, 0.94)
    p_treble = clamp(p_t20 * 0.96 + cva * 0.5, 0.22, 0.48)

    def best_single_double(r: int) -> int:
        if 53 <= r <= 60:
            return 40
        if 33 <= r <= 52:
            return 32
        if 17 <= r <= 31:
            return 16
        if 9 <= r <= 15:
            return 8
        if 5 <= r <= 7:
            return 4
        return max(2, r - 1)

    def treble_double_target(r: int) -> tuple[int, int] | None:
        for t in (20, 19, 18, 17, 16, 15, 14, 13, 12, 11, 10):
            rem = r - 3 * t
            if 2 <= rem <= 40 and rem % 2 == 0:
                return (t, rem)
        return None

    def step1(r: int, d_rem: int) -> tuple[float, list[tuple[int, float]], bool]:
        if r <= 40 and r % 2 == 0:
            hit = float(p_d[r])
            miss = 1.0 - hit
            if r == 2:
                return (hit, [(2, miss)], True)
            return (hit, [(r, miss * 0.55), (r >> 1, miss * 0.45)], False)
        if r == 50:
            if d_rem == 1:
                miss = 1.0 - p_bull
                return (p_bull, [(25, miss * 0.65), (36, miss * 0.35)], False)
            return (0.0, [(32, p_setup), (46, (1.0 - p_setup) * 0.5), (36, (1.0 - p_setup) * 0.5)], False)
        if r <= 60:
            dbl = best_single_double(r)
            miss_rem = max(3, r - 2) if r <= 40 else max(20, r - 12)
            return (0.0, [(dbl, p_setup), (miss_rem, 1.0 - p_setup)], False)
        if r <= 70 and d_rem == 2:
            s = r - 50
            t_rem = r - 3 * s
            if 2 <= t_rem <= 40 and t_rem % 2 == 0:
                return (
                    0.0,
                    [(50, p_setup - 0.05), (t_rem, 0.06), (max(25, r - 14), max(0.01, 1.0 - p_setup - 0.01))],
                    False,
                )
            return (0.0, [(50, p_setup), (max(25, r - 14), 1.0 - p_setup)], False)
        if r <= 100 and r != 99 and d_rem == 2:
            td = treble_double_target(r)
            if td is not None:
                t_num, rem_d = td
                p_sing = min(0.56, 1.0 - p_treble - 0.05)
                p_miss = max(0.01, 1.0 - p_treble - p_sing)
                return (0.0, [(rem_d, p_treble), (r - t_num, p_sing), (max(20, r - 7), p_miss)], False)
        if r in TWO_DART_BULL_OUTS and d_rem == 2:
            t_num = (r - 50) // 3
            p_sing = min(0.56, 1.0 - p_treble - 0.05)
            p_miss = max(0.01, 1.0 - p_treble - p_sing)
            return (0.0, [(50, p_treble), (r - t_num, p_sing), (max(32, r - 5), p_miss)], False)
        if r <= 100 and d_rem == 1:
            p_sing = 1.0 - p_treble
            t_leave = max(16, r - 54) if (r - 54 >= 16) else 32
            s_leave = max(32, r - 19)
            return (0.0, [(t_leave, p_treble), (s_leave, p_sing)], False)
        nxt: list[tuple[int, float]] = []
        for j in range(4):
            nr = r - d1_open_pts[j]
            if nr <= 1:
                nr = 32
            nxt.append((nr, d1_open_wts[j]))
        return (0.0, nxt, False)

    cache1: list[tuple[float, list[tuple[int, float]]] | None] = [None] * 171
    cache2: list[tuple[float, list[tuple[int, float]]] | None] = [None] * 171

    for r in range(2, 171):
        co1, nxt1, _ = step1(r, 1)
        m1: dict[int, float] = {}
        for nr, w in nxt1:
            m1[nr] = m1.get(nr, 0.0) + w
        cache1[r] = (co1, list(m1.items()))

    for r in range(2, 171):
        co_f, nxt_f, bust_stops = step1(r, 2)
        co = co_f
        m2: dict[int, float] = {}
        if bust_stops:
            miss = 1.0 - co_f
            out_w = miss * 0.55
            bust_w = miss * 0.45
            sub_co, _ = cache1[2]  # type: ignore[misc]
            co += out_w * sub_co
            m2[2] = bust_w + out_w * (1.0 - sub_co)
        else:
            for nr, w in nxt_f:
                sub_co, sub_leaves = cache1[nr]  # type: ignore[misc]
                co += w * sub_co
                for nr2, w2 in sub_leaves:
                    m2[nr2] = m2.get(nr2, 0.0) + w * w2
        cache2[r] = (co, list(m2.items()))

    return {
        "d1_open_pts": d1_open_pts,
        "d1_open_wts": d1_open_wts,
        "d2_open_pts": d2_open_pts,
        "d2_open_wts": d2_open_wts,
        "cache1": cache1,
        "cache2": cache2,
    }


class LegSolver:
    def __init__(
        self,
        p1_prof: dict[str, Any] | None,
        p2_prof: dict[str, Any] | None,
        target_hold1: float,
        target_hold2: float,
        base_co_curve: np.ndarray,
    ) -> None:
        self.max_visits = 18
        self.F1 = build_player_visit_cdf(p1_prof, base_co_curve, self.max_visits)
        self.F2 = build_player_visit_cdf(p2_prof, base_co_curve, self.max_visits)
        self._p1_prof = p1_prof
        self._p2_prof = p2_prof
        self._base_co = base_co_curve
        self._mid1: dict[str, Any] | None = None
        self._mid2: dict[str, Any] | None = None
        self._raw_cache: dict[tuple[int, int, int], float] = {}

        self.raw_hold1 = self.raw_prob(501, 501, 1)
        self.raw_hold2 = 1.0 - self.raw_prob(501, 501, 2)
        self.shift_starter1 = logit(clamp(target_hold1, 0.02, 0.98)) - logit(self.raw_hold1)
        self.shift_starter2 = logit(clamp(1.0 - target_hold2, 0.02, 0.98)) - logit(1.0 - self.raw_hold2)

    def raw_prob(self, rem1: int, rem2: int, turn: int) -> float:
        if rem1 <= 0:
            return 1.0
        if rem2 <= 0:
            return 0.0
        r1c = max(2, min(501, int(round(rem1))))
        r2c = max(2, min(501, int(round(rem2))))
        key = (r1c, r2c, turn)
        cached = self._raw_cache.get(key)
        if cached is not None:
            return cached
        F1 = self.F1
        F2 = self.F2
        mv = self.max_visits
        p = 0.0
        prev_f1 = 0.0
        if turn == 1:
            for k in range(1, mv + 1):
                cur_f1 = float(F1[k, r1c])
                p += (cur_f1 - prev_f1) * (1.0 - float(F2[k - 1, r2c]))
                prev_f1 = cur_f1
            p += (1.0 - prev_f1) * (1.0 - float(F2[mv, r2c])) * 0.55
        else:
            for k in range(1, mv + 1):
                cur_f1 = float(F1[k, r1c])
                p += (cur_f1 - prev_f1) * (1.0 - float(F2[k, r2c]))
                prev_f1 = cur_f1
            p += (1.0 - prev_f1) * (1.0 - float(F2[mv, r2c])) * 0.45
        res = clamp(p, 1e-6, 1.0 - 1e-6)
        self._raw_cache[key] = res
        return res

    def solve_leg_prob(self, rem1: int, rem2: int, turn: int, leg_starter: int) -> float:
        if rem1 <= 0:
            return 1.0
        if rem2 <= 0:
            return 0.0
        raw = self.raw_prob(rem1, rem2, turn)
        shift = self.shift_starter1 if leg_starter == 1 else self.shift_starter2
        return sig(logit(raw) + shift)

    def _ensure_mid(self) -> None:
        if self._mid1 is None:
            self._mid1 = build_player_mid_visit_model(self._p1_prof, self._base_co)
        if self._mid2 is None:
            self._mid2 = build_player_mid_visit_model(self._p2_prof, self._base_co)

    def raw_mid_prob(self, rem1: int, rem2: int, turn: int, darts_left: int) -> float:
        if rem1 <= 0:
            return 1.0
        if rem2 <= 0:
            return 0.0
        if darts_left >= 3:
            return self.raw_prob(rem1, rem2, turn)
        if darts_left <= 0:
            return self.raw_prob(rem1, rem2, 2 if turn == 1 else 1)
        self._ensure_mid()
        r_shoot = max(2, min(501, int(round(rem1 if turn == 1 else rem2))))
        r_opp = max(2, min(501, int(round(rem2 if turn == 1 else rem1))))
        mp = self._mid1 if turn == 1 else self._mid2
        assert mp is not None

        def opp_win(rem_after: int) -> float:
            p1 = self.raw_prob(rem_after, r_opp, 2) if turn == 1 else self.raw_prob(r_opp, rem_after, 1)
            return p1 if turn == 1 else (1.0 - p1)

        p_shooter = 0.0
        if r_shoot > 170:
            pts = mp["d1_open_pts"] if darts_left == 1 else mp["d2_open_pts"]
            wts = mp["d1_open_wts"] if darts_left == 1 else mp["d2_open_wts"]
            for sc, wt in zip(pts, wts):
                nr = r_shoot - sc
                if nr <= 1:
                    nr = 32
                p_shooter += wt * opp_win(nr)
        else:
            co, leaves = mp["cache1"][r_shoot] if darts_left == 1 else mp["cache2"][r_shoot]
            p_shooter = co
            for nr, w in leaves:
                p_shooter += w * opp_win(nr)
        p1 = p_shooter if turn == 1 else (1.0 - p_shooter)
        return clamp(p1, 1e-6, 1.0 - 1e-6)

    def solve_mid_visit_leg_prob(
        self,
        rem1: int,
        rem2: int,
        turn: int,
        darts_left: int,
        leg_starter: int,
    ) -> float:
        if rem1 <= 0:
            return 1.0
        if rem2 <= 0:
            return 0.0
        if darts_left >= 3:
            return self.solve_leg_prob(rem1, rem2, turn, leg_starter)
        if darts_left <= 0:
            return self.solve_leg_prob(rem1, rem2, 2 if turn == 1 else 1, leg_starter)
        raw = self.raw_mid_prob(rem1, rem2, turn, darts_left)
        shift = self.shift_starter1 if leg_starter == 1 else self.shift_starter2
        return sig(logit(raw) + shift)


# ---------------------------------------------------------------------------
# Deterministic Bed-Exact Regulation Dart Placement (bit-exact with match.qmd)
# ---------------------------------------------------------------------------
def studio_norm_inv(p: float) -> float:
    q = max(1e-6, min(1.0 - 1e-6, p))
    a = [-39.69683028665376, 220.9460984245205, -275.9285104469687, 138.3577518672690, -30.66479806614716, 2.506628277459239]
    b = [-54.47609879822406, 161.5858368580409, -155.6989798598866, 66.80131188771972, -13.28068155288572]
    c = [-0.007784894002430293, -0.3223964580411365, -2.400758277161838, -2.549732539343734, 4.374664141464968, 2.938163982698783]
    d = [0.007784695709041462, 0.3224671290700398, 2.445134137142996, 3.754408661907416]
    p_low = 0.02425
    p_high = 1.0 - p_low
    if q < p_low:
        r = math.sqrt(-2.0 * math.log(q))
        return (((((c[0] * r + c[1]) * r + c[2]) * r + c[3]) * r + c[4]) * r + c[5]) / ((((d[0] * r + d[1]) * r + d[2]) * r + d[3]) * r + 1.0)
    if q <= p_high:
        r = q - 0.5
        s = r * r
        return (((((a[0] * s + a[1]) * s + a[2]) * s + a[3]) * s + a[4]) * s + a[5]) * r / (((((b[0] * s + b[1]) * s + b[2]) * s + b[3]) * s + b[4]) * s + 1.0)
    r = math.sqrt(-2.0 * math.log(1.0 - q))
    return -(((((c[0] * r + c[1]) * r + c[2]) * r + c[3]) * r + c[4]) * r + c[5]) / ((((d[0] * r + d[1]) * r + d[2]) * r + d[3]) * r + 1.0)


def estimate_t20_hull(
    t20_pct: float | None,
    s20_pct: float | None,
    l5_pct: float | None,
    r1_pct: float | None,
) -> dict[str, float] | None:
    if t20_pct is None or not is_finite(t20_pct) or (float(t20_pct) + safe_float(s20_pct, 0.0)) < 8.0:
        return None
    w_half = 16.11
    h_half = 4.0
    k50 = 1.17741
    p_l = max(0.004, min(0.42, safe_float(l5_pct, 0.0) / 100.0))
    p_r = max(0.004, min(0.42, safe_float(r1_pct, 0.0) / 100.0))
    z_l = studio_norm_inv(p_l)
    z_r = studio_norm_inv(1.0 - p_r)
    sx = max(4.0, min(22.0, (2.0 * w_half) / max(0.4, z_r - z_l)))
    mx = max(-14.0, min(14.0, -w_half - z_l * sx))
    p_t20_cond = max(0.06, min(0.92, float(t20_pct) / max(1.0, float(t20_pct) + safe_float(s20_pct, 0.0))))
    sy = max(3.0, min(26.0, h_half / studio_norm_inv(0.5 + p_t20_cond / 2.0)))
    return {"sx": sx, "sy": sy, "mx": mx, "rx": sx * k50, "ry": sy * k50, "area": sx * sy}


STUDIO_STAGE_AVG_HULL = estimate_t20_hull(28.8, 44.5, 3.8, 2.6) or {"sx": 9.8, "sy": 9.2, "mx": -0.6, "rx": 11.5, "ry": 10.8, "area": 90.16}


def _imul32(a: int, b: int) -> int:
    return ((a & 0xFFFFFFFF) * (b & 0xFFFFFFFF)) & 0xFFFFFFFF


def studio_hash_seed(s: str) -> int:
    h = 2166136261
    for ch in s:
        h ^= ord(ch)
        h = _imul32(h, 16777619)
    return h if h != 0 else 1337


def studio_mulberry32(seed: int):
    state = [seed & 0xFFFFFFFF]

    def rng() -> float:
        a = (state[0] + 0x6D2B79F5) & 0xFFFFFFFF
        state[0] = a
        t = _imul32(a ^ (a >> 15), 1 | a)
        t = (t + _imul32(t ^ (t >> 7), 61 | t)) & 0xFFFFFFFF
        t = (t ^ (t >> 14)) & 0xFFFFFFFF
        return t / 4294967296.0

    return rng


def studio_format_bed(seg: int, mult: int) -> str:
    if not seg or not mult:
        return "Miss"
    if seg == 25 and mult == 2:
        return "Bull"
    if seg == 25:
        return "25"
    if mult == 3:
        return f"T{seg}"
    if mult == 2:
        return f"D{seg}"
    return str(seg)


def verify_dart_bed(x: float, y: float, seg: int, mult: int) -> bool:
    if not (math.isfinite(x) and math.isfinite(y)):
        return False
    r = math.hypot(x, y)
    if not seg or not mult:
        return r > BOARD_DOUBLE_OUT
    if seg == 25 and mult == 2:
        return r <= BOARD_BULL_INNER
    if seg == 25 and mult == 1:
        return BOARD_BULL_INNER < r <= BOARD_BULL_OUTER
    if seg not in STUDIO_SEG_IDX:
        return False
    deg = math.degrees(math.atan2(x, -y))
    if deg < 0.0:
        deg += 360.0
    idx = int(((deg + 9.0) % 360.0) // 18.0)
    if STUDIO_SEG_ORDER[idx] != seg:
        return False
    if mult == 3:
        return BOARD_TREBLE_IN <= r <= BOARD_TREBLE_OUT
    if mult == 2:
        return BOARD_DOUBLE_IN <= r <= BOARD_DOUBLE_OUT
    if mult == 1:
        return (BOARD_BULL_OUTER < r < BOARD_TREBLE_IN) or (BOARD_TREBLE_OUT < r < BOARD_DOUBLE_IN)
    return False


def place_dart_bed_exact(
    seg: int,
    mult: int,
    seed_key: str,
    hull: dict[str, float] | None = None,
    rem_before: int = 0,
    is_co_att: bool = False,
) -> tuple[float, float]:
    rng = studio_mulberry32(studio_hash_seed(seed_key))

    def randn() -> float:
        u = max(1e-7, rng())
        v = rng()
        return math.sqrt(-2.0 * math.log(u)) * math.cos(2.0 * math.pi * v)

    def polar_to_xy(r: float, deg: float) -> tuple[float, float]:
        rad = math.radians(deg)
        return (r * math.sin(rad), -r * math.cos(rad))

    s, m = int(seg), int(mult)

    # 1. Miss
    if not s or not m:
        deg = rng() * 360.0
        if is_co_att and 2 <= rem_before <= 40 and rem_before % 2 == 0 and (rem_before // 2) in STUDIO_SEG_IDX:
            d0 = STUDIO_SEG_IDX[rem_before // 2] * 18.0
            deg = d0 + clamp(randn() * 3.8, -8.2, 8.2)
        r = 171.8 + rng() * 6.8
        return polar_to_xy(r, deg)

    # 2. Inner / Outer Bull
    if s == 25 and m == 2:
        r = math.sqrt(rng()) * 5.45
        return polar_to_xy(r, rng() * 360.0)
    if s == 25:
        r = 7.3 + rng() * 7.6
        return polar_to_xy(r, rng() * 360.0)

    idx = STUDIO_SEG_IDX.get(s)
    if idx is None:
        return (0.0, -103.0)
    deg0 = idx * 18.0
    g = hull or STUDIO_STAGE_AVG_HULL

    # 3. T20-zone Gaussian rejection sampling
    if s in (20, 5, 1) and m in (3, 1) and not is_co_att:
        want_single = m == 1
        want_treble = m == 3
        sx_use = clamp(g["sx"], 4.5, 20.0)
        sy_use = clamp(g["sy"], 3.8, 22.0)
        mx_use = clamp(g["mx"], -12.0, 12.0)
        for _ in range(96):
            x = mx_use + randn() * sx_use
            y = -103.0 + randn() * sy_use
            r = math.hypot(x, y)
            if want_treble and (r < 99.65 or r > 106.35):
                continue
            if want_single and not ((20.0 <= r <= 97.9) or (108.1 <= r <= 159.5)):
                continue
            ang = math.degrees(math.atan2(x, -y))
            if s == 20:
                ok_ang = -8.35 <= ang <= 8.35
            elif s == 5:
                ok_ang = -26.35 <= ang <= -9.65
            else:
                ok_ang = 9.65 <= ang <= 26.35
            if ok_ang and verify_dart_bed(x, y, s, m):
                return (x, y)
        if want_treble:
            r = 99.7 + rng() * 6.6
            if s == 20:
                d_off = clamp(mx_use / 1.8 + randn() * 3.1, -8.2, 8.2)
            elif s == 5:
                d_off = -9.7 - rng() * 8.0
            else:
                d_off = 9.7 + rng() * 8.0
            return polar_to_xy(r, d_off)
        go_high = rng() < 0.5
        r = (108.2 + abs(randn()) * min(18.0, sy_use)) if go_high else (97.8 - abs(randn()) * min(20.0, sy_use))
        r_safe = clamp(r, 108.2, 158.0) if go_high else clamp(r, 22.0, 97.8)
        if s == 20:
            ang_safe = clamp((mx_use / 1.8) + randn() * 3.5, -8.2, 8.2)
        elif s == 5:
            ang_safe = clamp(-9.8 - abs(randn()) * 3.8, -26.2, -9.8)
        else:
            ang_safe = clamp(9.8 + abs(randn()) * 3.8, 9.8, 26.2)
        return polar_to_xy(r_safe, ang_safe)

    # 4. General Treble
    if m == 3:
        r = clamp(103.0 + randn() * 1.9, 99.7, 106.3)
        deg = deg0 + clamp(randn() * 3.2, -8.2, 8.2)
        return polar_to_xy(r, deg)

    # 5. General Double
    if m == 2:
        r = clamp(166.0 + randn() * 1.9, 162.7, 169.3)
        deg = deg0 + clamp(randn() * 3.4, -8.2, 8.2)
        return polar_to_xy(r, deg)

    # 6. General Single
    if is_co_att:
        r = clamp(154.5 - abs(randn()) * 9.5, 114.0, 160.2)
        deg = deg0 + clamp(randn() * 3.4, -8.1, 8.1)
        return polar_to_xy(r, deg)
    if rem_before > 170 and s in (19, 7, 3, 18):
        above = rng() < 0.5
        r = clamp(108.4 + abs(randn()) * 11.5, 108.4, 158.0) if above else clamp(97.6 - abs(randn()) * 12.0, 22.0, 97.6)
        deg = deg0 + clamp(randn() * 3.5, -8.1, 8.1)
        return polar_to_xy(r, deg)
    r = clamp(134.0 + randn() * 12.5, 110.0, 159.0)
    deg = deg0 + clamp(randn() * 3.6, -8.0, 8.0)
    return polar_to_xy(r, deg)


# ---------------------------------------------------------------------------
# 128-Slot Exact Bracket Title Leverage (for R2..Final matches)
# ---------------------------------------------------------------------------
class BracketLeverageEngine:
    def __init__(
        self,
        sim_rows: list[dict[str, Any]],
        matchups_rows: list[dict[str, Any]],
        pairwise_rows: list[dict[str, Any]],
        live_matches: list[dict[str, Any]],
    ) -> None:
        self.ready = len(sim_rows) == 128
        if not self.ready:
            return
        slots_sorted = sorted(sim_rows, key=lambda r: safe_int(r.get("slot"), 0))
        self.slots = [
            {
                "slot": i,
                "key": norm_key(r.get("player_key") or r.get("player_name")),
                "itg": safe_float(r.get("itg_rating"), 88.0),
                "rounds_won": safe_int(r.get("rounds_won"), 0),
            }
            for i, r in enumerate(slots_sorted)
        ]
        self.n = 128
        self.slot_by_key = {s["key"]: s["slot"] for s in self.slots}

        k_slope = {1: 0.21, 2: 0.21, 3: 0.24, 4: 0.24, 5: 0.26, 6: 0.27, 7: 0.28}
        itg_arr = np.array([s["itg"] for s in self.slots], dtype=np.float64)
        diff = itg_arr[:, None] - itg_arr[None, :]
        self.pw: dict[int, np.ndarray] = {}
        for r in range(1, 8):
            mat = 1.0 / (1.0 + np.exp(-k_slope[r] * diff))
            np.fill_diagonal(mat, 0.5)
            self.pw[r] = mat

        rd_cols = [(1, "p_bo5"), (2, "p_bo5"), (3, "p_bo7"), (4, "p_bo7"), (5, "p_bo9"), (6, "p_bo11"), (7, "p_bo13")]
        for row in pairwise_rows:
            i = self.slot_by_key.get(norm_key(row.get("p1_key")))
            j = self.slot_by_key.get(norm_key(row.get("p2_key")))
            if i is None or j is None:
                continue
            for rr, col in rd_cols:
                p = row.get(col)
                if p is not None and is_finite(p) and 0.0 <= float(p) <= 1.0:
                    pf = float(p)
                    self.pw[rr][i, j] = pf
                    self.pw[rr][j, i] = 1.0 - pf
        for row in matchups_rows:
            i = self.slot_by_key.get(norm_key(row.get("p1_key") or row.get("p1_name")))
            j = self.slot_by_key.get(norm_key(row.get("p2_key") or row.get("p2_name")))
            p = row.get("p1_win_exact")
            if i is not None and j is not None and p is not None and is_finite(p) and 0.0 <= float(p) <= 1.0:
                pf = float(p)
                self.pw[1][i, j] = pf
                self.pw[1][j, i] = 1.0 - pf

        self.played_base: dict[tuple[int, int], int] = {}
        for r in range(1, 8):
            blk = 1 << r
            for ts in range(0, self.n, blk):
                for i in range(ts, ts + blk):
                    if self.slots[i]["rounds_won"] >= r:
                        self.played_base[(r, ts)] = i
                        break
        for lm in live_matches:
            if lm.get("status") != "result" or not lm.get("winnerKey"):
                continue
            w_slot = self.slot_by_key.get(norm_key(lm.get("winnerKey")))
            lrd = safe_int(lm.get("round"), 1)
            if w_slot is None or not (1 <= lrd <= 7):
                continue
            blk = 1 << lrd
            self.played_base[(lrd, (w_slot // blk) * blk)] = w_slot

    def _solve_exact(self, played_map: dict[tuple[int, int], int]) -> np.ndarray:
        prev = np.ones(self.n, dtype=np.float64)
        for r in range(1, 8):
            half = 1 << (r - 1)
            cur = np.zeros(self.n, dtype=np.float64)
            P = self.pw[r]
            for start in range(0, self.n, half << 1):
                forced = played_map.get((r, start))
                if forced is not None:
                    cur[forced] = 1.0
                    continue
                a_sl = slice(start, start + half)
                b_sl = slice(start + half, start + 2 * half)
                pa = prev[a_sl]
                pb = prev[b_sl]
                sub_p = P[a_sl, b_sl]
                cur[a_sl] = pa * (sub_p @ pb)
                cur[b_sl] = pb * ((1.0 - sub_p).T @ pa)
            prev = cur
        return prev

    def match_title_leverage_pp(self, k1: str, k2: str) -> float:
        if not self.ready:
            return 0.0
        s1 = self.slot_by_key.get(k1)
        s2 = self.slot_by_key.get(k2)
        if s1 is None or s2 is None:
            return 0.0
        rd = 1
        while rd <= 7 and (s1 >> rd) != (s2 >> rd):
            rd += 1
        if rd > 7:
            return 0.0
        blk = 1 << rd
        top_slot = (s1 // blk) * blk
        this_key = (rd, top_slot)
        # Drop any completed results from later rounds (r > rd) so earlier-round
        # title leverage isn't collapsed to 0% or inflated to 100% by downstream locks.
        base_up_to_rd = {k: v for k, v in self.played_base.items() if k[0] <= rd}
        played_if1 = dict(base_up_to_rd)
        played_if1[this_key] = s1
        played_if2 = dict(base_up_to_rd)
        played_if2[this_key] = s2
        w1 = self._solve_exact(played_if1)
        w2 = self._solve_exact(played_if2)
        return min(100.0, 100.0 * (float(w1[s1]) + float(w2[s2])))


# ---------------------------------------------------------------------------
# PyArrow Schemas (STRICT: ZERO int64, ZERO NaN/Inf)
# ---------------------------------------------------------------------------
SCHEMA_DARTS = pa.schema([
    ("match_id", pa.string()),
    ("round", pa.int32()),
    ("stage", pa.string()),
    ("match_date", pa.string()),
    ("p1_name", pa.string()),
    ("p2_name", pa.string()),
    ("final_score", pa.string()),
    ("player_key", pa.string()),
    ("player_name", pa.string()),
    ("opp_name", pa.string()),
    ("side", pa.int32()),
    ("set_num", pa.int32()),
    ("leg_in_set", pa.int32()),
    ("leg_num", pa.int32()),
    ("visit_num", pa.int32()),
    ("dart_idx", pa.int32()),
    ("seg", pa.int32()),
    ("mult", pa.int32()),
    ("bed", pa.string()),
    ("pts", pa.int32()),
    ("rem_before", pa.int32()),
    ("rem_after", pa.int32()),
    ("opp_rem", pa.int32()),
    ("darts_left_after", pa.int32()),
    ("time_sec", pa.float64()),
    ("is_co_att", pa.bool_()),
    ("is_co_hit", pa.bool_()),
    ("is_180_dart", pa.bool_()),
    ("is_bust", pa.bool_()),
    ("is_setup", pa.bool_()),
    ("is_match_dart", pa.bool_()),
    ("is_set_dart", pa.bool_()),
    ("after_treble", pa.bool_()),
    ("on_180", pa.bool_()),
    ("t19_switch", pa.bool_()),
    ("with_throw", pa.bool_()),
    ("leading_sets", pa.bool_()),
    ("trailing_sets", pa.bool_()),
    ("is_decider", pa.bool_()),
    ("s_before", pa.string()),
    ("l_before", pa.string()),
    ("p_leg_before", pa.float64()),
    ("p_leg_after", pa.float64()),
    ("dart_leg_wpa_pp", pa.float64()),
    ("p_set_before", pa.float64()),
    ("p_set_after", pa.float64()),
    ("dart_set_wpa_pp", pa.float64()),
    ("p_match_before", pa.float64()),
    ("p_match_after", pa.float64()),
    ("dart_match_wpa_pp", pa.float64()),
    ("visit_wpa_pp", pa.float64()),
    ("title_wpa_pp", pa.float64()),
    ("visit_str", pa.string()),
    ("x_mm", pa.float64()),
    ("y_mm", pa.float64()),
])

SCHEMA_VISITS = pa.schema([
    ("match_id", pa.string()),
    ("round", pa.int32()),
    ("stage", pa.string()),
    ("match_date", pa.string()),
    ("player_key", pa.string()),
    ("player_name", pa.string()),
    ("opp_name", pa.string()),
    ("side", pa.int32()),
    ("set_num", pa.int32()),
    ("leg_in_set", pa.int32()),
    ("leg_num", pa.int32()),
    ("visit_num", pa.int32()),
    ("score", pa.int32()),
    ("n_darts", pa.int32()),
    ("darts_str", pa.string()),
    ("rem_before", pa.int32()),
    ("rem_after", pa.int32()),
    ("opp_rem", pa.int32()),
    ("is_180", pa.bool_()),
    ("is_co", pa.bool_()),
    ("is_bust", pa.bool_()),
    ("visit_sec", pa.float64()),
    ("max_dart_sec", pa.float64()),
    ("with_throw", pa.bool_()),
    ("is_decider", pa.bool_()),
    ("s_before", pa.string()),
    ("l_before", pa.string()),
    ("p_leg_before", pa.float64()),
    ("p_leg_after", pa.float64()),
    ("leg_wpa_pp", pa.float64()),
    ("p_set_before", pa.float64()),
    ("p_set_after", pa.float64()),
    ("set_wpa_pp", pa.float64()),
    ("p_match_before", pa.float64()),
    ("p_match_after", pa.float64()),
    ("visit_wpa_pp", pa.float64()),
    ("title_wpa_pp", pa.float64()),
])

SCHEMA_LEGS = pa.schema([
    ("match_id", pa.string()),
    ("round", pa.int32()),
    ("stage", pa.string()),
    ("match_date", pa.string()),
    ("p1_name", pa.string()),
    ("p2_name", pa.string()),
    ("set_num", pa.int32()),
    ("leg_in_set", pa.int32()),
    ("leg_num", pa.int32()),
    ("starter_name", pa.string()),
    ("winner_key", pa.string()),
    ("winner_name", pa.string()),
    ("loser_name", pa.string()),
    ("winner_darts", pa.int32()),
    ("checkout", pa.int32()),
    ("is_break", pa.bool_()),
    ("is_decider", pa.bool_()),
    ("p1_leg_3da", pa.float64()),
    ("p2_leg_3da", pa.float64()),
    ("n_180s", pa.int32()),
    ("s_before", pa.string()),
    ("l_before", pa.string()),
    ("p_match_before", pa.float64()),
    ("p_match_after", pa.float64()),
    ("leg_match_wpa_pp", pa.float64()),
    ("winner_wpa_pp", pa.float64()),
])

SCHEMA_SETS = pa.schema([
    ("match_id", pa.string()),
    ("round", pa.int32()),
    ("stage", pa.string()),
    ("match_date", pa.string()),
    ("p1_name", pa.string()),
    ("p2_name", pa.string()),
    ("set_num", pa.int32()),
    ("legs_p1", pa.int32()),
    ("legs_p2", pa.int32()),
    ("set_winner_key", pa.string()),
    ("set_winner_name", pa.string()),
    ("p1_set_3da", pa.float64()),
    ("p2_set_3da", pa.float64()),
    ("n_180s", pa.int32()),
    ("is_decider_set", pa.bool_()),
    ("s_before", pa.string()),
    ("p_match_before", pa.float64()),
    ("p_match_after", pa.float64()),
    ("set_match_wpa_pp", pa.float64()),
    ("winner_wpa_pp", pa.float64()),
])

SCHEMA_MATCHES = pa.schema([
    ("match_id", pa.string()),
    ("round", pa.int32()),
    ("stage", pa.string()),
    ("match_date", pa.string()),
    ("p1_key", pa.string()),
    ("p1_name", pa.string()),
    ("p2_key", pa.string()),
    ("p2_name", pa.string()),
    ("score1", pa.int32()),
    ("score2", pa.int32()),
    ("winner_key", pa.string()),
    ("winner_name", pa.string()),
    ("pre_p1", pa.float64()),
    ("upset_prob", pa.float64()),
    ("min_winner_wp", pa.float64()),
    ("comeback_pp", pa.float64()),
    ("total_abs_wpa_pp", pa.float64()),
    ("max_dart_wpa_pp", pa.float64()),
    ("max_dart_label", pa.string()),
    ("max_visit_wpa_pp", pa.float64()),
    ("max_visit_label", pa.string()),
    ("p1_avg", pa.float64()),
    ("p2_avg", pa.float64()),
    ("p1_180s", pa.int32()),
    ("p2_180s", pa.int32()),
    ("p1_co_pct", pa.float64()),
    ("p2_co_pct", pa.float64()),
    ("p1_match_darts_att", pa.int32()),
    ("p2_match_darts_att", pa.int32()),
    ("p1_pressure_delta_sec", pa.float64()),
    ("p2_pressure_delta_sec", pa.float64()),
    ("n_legs", pa.int32()),
    ("n_darts", pa.int32()),
    ("title_leverage_pp", pa.float64()),
])

SCHEMA_PLAYERS = pa.schema([
    ("player_key", pa.string()),
    ("player_name", pa.string()),
    ("matches_played", pa.int32()),
    ("matches_won", pa.int32()),
    ("sets_won", pa.int32()),
    ("sets_lost", pa.int32()),
    ("legs_won", pa.int32()),
    ("legs_lost", pa.int32()),
    ("darts_thrown", pa.int32()),
    ("avg_3da", pa.float64()),
    ("first9_avg", pa.float64()),
    ("n_180s", pa.int32()),
    ("n_140s", pa.int32()),
    ("co_hit", pa.int32()),
    ("co_att", pa.int32()),
    ("co_pct", pa.float64()),
    ("high_co", pa.int32()),
    ("t20_pct", pa.float64()),
    ("t19_switch_pct", pa.float64()),
    ("avg_pace_sec", pa.float64()),
    ("pressure_pace_delta_sec", pa.float64()),
    ("total_match_wpa_pp", pa.float64()),
    ("clutch_co_wpa_pp", pa.float64()),
    ("best_dart_wpa_pp", pa.float64()),
    ("best_dart_desc", pa.string()),
    ("best_dart_match_id", pa.string()),
    ("worst_dart_wpa_pp", pa.float64()),
    ("worst_dart_desc", pa.string()),
    ("match_darts_hit", pa.int32()),
    ("match_darts_att", pa.int32()),
    ("sigma_x_mm", pa.float64()),
    ("sigma_y_mm", pa.float64()),
    ("drift_x_mm", pa.float64()),
    ("itg_rating", pa.float64()),
])


def write_clean_parquet(rows: list[dict[str, Any]], schema: pa.Schema, out_path: Path) -> int:
    cols: dict[str, pa.Array] = {}
    for field in schema:
        name = field.name
        ftype = field.type
        if pa.types.is_int32(ftype):
            vals = [safe_int(r.get(name), 0) for r in rows]
            cols[name] = pa.array(vals, type=pa.int32())
        elif pa.types.is_float64(ftype):
            vals = [safe_float(r.get(name), 0.0) for r in rows]
            cols[name] = pa.array(vals, type=pa.float64())
        elif pa.types.is_boolean(ftype):
            vals = [bool(r.get(name, False)) for r in rows]
            cols[name] = pa.array(vals, type=pa.bool_())
        else:
            vals = ["" if r.get(name) is None else str(r.get(name)) for r in rows]
            cols[name] = pa.array(vals, type=pa.string())
    table = pa.table(cols, schema=schema)
    out_path.parent.mkdir(parents=True, exist_ok=True)
    pq.write_table(table, out_path, compression="snappy")
    return table.num_rows


def validate_parquet_browser_safe(path: Path) -> tuple[int, int]:
    tbl = pq.read_table(path)
    for field in tbl.schema:
        if pa.types.is_int64(field.type) or pa.types.is_uint64(field.type):
            raise ValueError(f"{path.name}: forbidden 64-bit integer column {field.name} ({field.type})")
        if pa.types.is_floating(field.type):
            arr = tbl[field.name].to_numpy(zero_copy_only=False)
            if arr.size > 0 and (np.isnan(arr).any() or np.isinf(arr).any()):
                raise ValueError(f"{path.name}: NaN or Inf found in column {field.name}")
    return tbl.num_rows, path.stat().st_size


# ---------------------------------------------------------------------------
# Core Match Processor (100% parity with darts/match.qmd)
# ---------------------------------------------------------------------------
def build_explorer_tables(
    pbp_cache: dict[str, dict[str, Any]] | None = None,
    live_payload: dict[str, Any] | None = None,
    sleep_sec: float = 0.1,
) -> dict[str, Any]:
    t0 = time.perf_counter()

    # 1. Load reference parquets
    ratings_rows = load_ref_parquet("ratings.parquet")
    co_curve_rows = load_ref_parquet("checkout_curve.parquet")
    matchups_rows = load_ref_parquet("wc2027_matchups.parquet")
    pairwise_rows = load_ref_parquet("wc2027_pairwise.parquet")
    sim_rows = load_ref_parquet("wc2027_simulation.parquet")
    acc_rows = load_ref_parquet("player_accuracy.parquet")

    base_co_curve = build_checkout_curve(co_curve_rows)

    ratings_by_key = {norm_key(r.get("player_key") or r.get("player_name")): r for r in ratings_rows}
    acc_by_key = {norm_key(r.get("player_key") or r.get("player_name")): r for r in acc_rows}

    matchup_by_keys: dict[str, dict[str, float]] = {}
    for mu in matchups_rows:
        k1 = norm_key(mu.get("p1_key") or mu.get("p1_name"))
        k2 = norm_key(mu.get("p2_key") or mu.get("p2_name"))
        ph1 = safe_float(mu.get("p_hold_1"), float("nan"))
        ph2 = safe_float(mu.get("p_hold_2"), float("nan"))
        p1w = safe_float(mu.get("p1_win_exact"), float("nan"))
        lev = safe_float(mu.get("match_title_leverage_pp"), 0.0)
        matchup_by_keys[f"{k1}|{k2}"] = {"p_hold_1": ph1, "p_hold_2": ph2, "p1_win_exact": p1w, "lev": lev}
        matchup_by_keys[f"{k2}|{k1}"] = {"p_hold_1": ph2, "p_hold_2": ph1, "p1_win_exact": 1.0 - p1w, "lev": lev}

    pair_by_keys: dict[str, dict[str, float]] = {}
    for pw in pairwise_rows:
        k1 = norm_key(pw.get("p1_key"))
        k2 = norm_key(pw.get("p2_key"))
        d12 = {
            "p_hold_1": safe_float(pw.get("p_hold_1"), float("nan")),
            "p_hold_2": safe_float(pw.get("p_hold_2"), float("nan")),
            "p_bo5": safe_float(pw.get("p_bo5"), float("nan")),
            "p_bo7": safe_float(pw.get("p_bo7"), float("nan")),
            "p_bo9": safe_float(pw.get("p_bo9"), float("nan")),
            "p_bo11": safe_float(pw.get("p_bo11"), float("nan")),
            "p_bo13": safe_float(pw.get("p_bo13"), float("nan")),
        }
        d21 = {
            "p_hold_1": d12["p_hold_2"],
            "p_hold_2": d12["p_hold_1"],
            "p_bo5": 1.0 - d12["p_bo5"],
            "p_bo7": 1.0 - d12["p_bo7"],
            "p_bo9": 1.0 - d12["p_bo9"],
            "p_bo11": 1.0 - d12["p_bo11"],
            "p_bo13": 1.0 - d12["p_bo13"],
        }
        pair_by_keys[f"{k1}|{k2}"] = d12
        pair_by_keys[f"{k2}|{k1}"] = d21

    # 2. Fetch live WC 2027 matches
    live_data = live_payload if live_payload is not None else fetch_json(LIVE_API_URL)
    all_matches = live_data.get("matches", [])
    completed_pbp = [
        m for m in all_matches
        if m.get("status") == "result" and bool((m.get("matchStats") or {}).get("hasPbp"))
    ]

    bracket_eng = BracketLeverageEngine(sim_rows, matchups_rows, pairwise_rows, all_matches)

    def get_match_model(k1: str, k2: str, best_of: int) -> tuple[float, float, float | None, float]:
        # Counterfactual bracket title leverage (matches match.qmd computeBracketImpact,
        # preserving true title leverage even when a top seed loses an upset!)
        cf_lev = bracket_eng.match_title_leverage_pp(k1, k2) if bracket_eng.ready else None
        mu = matchup_by_keys.get(f"{k1}|{k2}")
        if mu is not None and is_finite(mu["p_hold_1"]) and is_finite(mu["p_hold_2"]):
            pre_exact = mu["p1_win_exact"] if (best_of == 5 and is_finite(mu["p1_win_exact"])) else None
            lev = cf_lev if (cf_lev is not None and cf_lev > 0.0) else mu["lev"]
            return (mu["p_hold_1"], mu["p_hold_2"], pre_exact, lev)
        pw = pair_by_keys.get(f"{k1}|{k2}")
        if pw is not None and is_finite(pw["p_hold_1"]) and is_finite(pw["p_hold_2"]):
            bo_key = f"p_bo{best_of}"
            pre_exact = pw[bo_key] if (bo_key in pw and is_finite(pw[bo_key])) else None
            lev = cf_lev if cf_lev is not None else 0.0
            return (pw["p_hold_1"], pw["p_hold_2"], pre_exact, lev)
        r1 = ratings_by_key.get(k1, {})
        r2 = ratings_by_key.get(k2, {})
        d = safe_float(r1.get("itg_rating"), 88.0) - safe_float(r2.get("itg_rating"), 88.0)
        ph1 = 1.0 / (1.0 + math.exp(-(0.55 + 0.085 * d)))
        ph2 = 1.0 / (1.0 + math.exp(-(0.55 - 0.085 * d)))
        lev = cf_lev if cf_lev is not None else 0.0
        return (ph1, ph2, None, lev)

    # Output accumulators
    darts_rows: list[dict[str, Any]] = []
    visits_rows: list[dict[str, Any]] = []
    legs_rows: list[dict[str, Any]] = []
    sets_rows: list[dict[str, Any]] = []
    matches_rows: list[dict[str, Any]] = []
    player_acc: dict[str, dict[str, Any]] = {}

    def get_player_bucket(pkey: str, pname: str) -> dict[str, Any]:
        if pkey not in player_acc:
            player_acc[pkey] = {
                "player_key": pkey,
                "player_name": pname,
                "matches_played": 0,
                "matches_won": 0,
                "sets_won": 0,
                "sets_lost": 0,
                "legs_won": 0,
                "legs_lost": 0,
                "darts_thrown": 0,
                "pts_scored": 0,
                "f9_pts": 0,
                "f9_darts": 0,
                "n_180s": 0,
                "n_140s": 0,
                "co_hit": 0,
                "co_att": 0,
                "high_co": 0,
                "bs_open_darts": 0.0,
                "bs_t20_weighted": 0.0,
                "bs_t19_sw_weight": 0.0,
                "bs_t19_sw_weighted": 0.0,
                "bs_pdelta_weight": 0.0,
                "bs_pdelta_weighted": 0.0,
                "open_darts": 0,
                "open_t20": 0,
                "t19_opp": 0,
                "t19_sw": 0,
                "pace_sum": 0.0,
                "pace_n": 0,
                "scoring_pace_sum": 0.0,
                "scoring_pace_n": 0,
                "pressure_pace_sum": 0.0,
                "pressure_pace_n": 0,
                "total_match_wpa_pp": 0.0,
                "clutch_co_wpa_pp": 0.0,
                "best_dart_wpa_pp": -1e9,
                "best_dart_desc": "",
                "best_dart_match_id": "",
                "worst_dart_wpa_pp": 1e9,
                "worst_dart_desc": "",
                "match_darts_hit": 0,
                "match_darts_att": 0,
                "zone_n": 0,
                "zone_t20": 0,
                "zone_s20": 0,
                "zone_l5": 0,
                "zone_r1": 0,
            }
        return player_acc[pkey]

    # Fetch missing PBP payloads concurrently (polite bounded pool)
    pbp_by_id: dict[str, dict[str, Any]] = dict(pbp_cache or {})
    missing_ids = [str(m.get("id")) for m in completed_pbp if str(m.get("id")) not in pbp_by_id]
    if missing_ids:
        def _fetch_one(args: tuple[int, str]) -> tuple[str, dict[str, Any] | None]:
            i_req, mid = args
            if sleep_sec > 0 and i_req > 0:
                time.sleep(min(0.05 * (i_req % 6), sleep_sec))
            try:
                return (mid, fetch_json(PBP_API_URL + mid))
            except Exception as exc:
                print(f"[WARN] Skipping match {mid}: {exc}", file=sys.stderr)
                return (mid, None)

        with concurrent.futures.ThreadPoolExecutor(max_workers=6) as pool:
            for mid, payload in pool.map(_fetch_one, enumerate(missing_ids)):
                if payload is not None:
                    pbp_by_id[mid] = payload

    max_telescopic_err = 0.0
    fetched_count = 0

    for m in completed_pbp:
        match_id = str(m.get("id"))
        pbp = pbp_by_id.get(match_id)
        if pbp is None:
            continue
        fetched_count += 1

        legs_raw = [
            lg for lg in (pbp.get("legs") or [])
            if lg and (safe_int(lg.get("winner"), 0) > 0 or (isinstance(lg.get("visits"), list) and len(lg["visits"]) > 0))
        ]
        if not legs_raw:
            continue

        round_num = safe_int(m.get("round"), 1)
        stage = str(m.get("stage") or f"Round {round_num}")
        start_utc = str(m.get("startUtc") or "")
        match_date = start_utc[:10] if len(start_utc) >= 10 else ""
        p1_name = str(m.get("p1Name") or pbp.get("p1Name") or "Player 1")
        p2_name = str(m.get("p2Name") or pbp.get("p2Name") or "Player 2")
        k1 = norm_key(m.get("p1Key") or p1_name)
        k2 = norm_key(m.get("p2Key") or p2_name)
        score1 = safe_int(m.get("score1"), 0)
        score2 = safe_int(m.get("score2"), 0)
        final_score = f"{score1}-{score2}"
        winner_side = 1 if score1 > score2 else 2
        winner_key = k1 if winner_side == 1 else k2
        winner_name = p1_name if winner_side == 1 else p2_name

        best_of = safe_int(m.get("bestOfSets"), 5)
        target_sets = math.ceil(best_of / 2)
        r1_prof = ratings_by_key.get(k1, {})
        r2_prof = ratings_by_key.get(k2, {})

        p_hold1, p_hold2, pre_win_exact, title_lev_pp = get_match_model(k1, k2, best_of)
        if pre_win_exact is not None:
            eff_h1, eff_h2 = calibrate_hold_rates(p_hold1, p_hold2, best_of, pre_win_exact, 1)
            pre_p1 = pre_win_exact
        else:
            eff_h1, eff_h2 = p_hold1, p_hold2
            # Average over the 50/50 pre-match bull-off starter when pre_win_exact is absent
            pre_p1 = 0.5 * (
                solve_match_state(eff_h1, eff_h2, best_of, 0, 0, 0, 0, 1, 1)
                + solve_match_state(eff_h1, eff_h2, best_of, 0, 0, 0, 0, 2, 2)
            )

        first_leg = legs_raw[0]
        first_starter = safe_int(first_leg.get("starter"), 0)
        first_v_who = safe_int((first_leg.get("visits") or [{}])[0].get("who"), 0) if first_leg.get("visits") else 0
        match_starter = 2 if (first_starter == 2 or first_v_who == 2) else 1

        if match_starter == 2 and is_finite(pre_p1) and 0.001 < pre_p1 < 0.999:
            worm_h1, worm_h2 = calibrate_hold_rates(eff_h1, eff_h2, best_of, pre_p1, 2)
        else:
            worm_h1, worm_h2 = eff_h1, eff_h2

        leg_solver = LegSolver(r1_prof, r2_prof, worm_h1, worm_h2, base_co_curve)

        ms = dict(m.get("matchStats") or {})
        if isinstance(pbp.get("boxScore"), dict):
            ms.update(pbp["boxScore"])

        hull1 = estimate_t20_hull(ms.get("p1T20Pct"), ms.get("p1S20Pct"), ms.get("p1Left5Pct"), ms.get("p1Right1Pct")) or STUDIO_STAGE_AVG_HULL
        hull2 = estimate_t20_hull(ms.get("p2T20Pct"), ms.get("p2S20Pct"), ms.get("p2Left5Pct"), ms.get("p2Right1Pct")) or STUDIO_STAGE_AVG_HULL

        def set_starter_of(s1_v: int, s2_v: int) -> int:
            return match_starter if ((s1_v + s2_v) % 2 == 0) else (2 if match_starter == 1 else 1)

        def next_match_prob(s1_v: int, s2_v: int, l1_v: int, l2_v: int, cur_set_st: int, cur_leg_st: int, leg_winner: int) -> float:
            is_dec = s1_v == target_sets - 1 and s2_v == target_sets - 1
            nl1 = l1_v + (1 if leg_winner == 1 else 0)
            nl2 = l2_v + (1 if leg_winner == 2 else 0)
            p1_won_set = ((nl1 >= 3 and nl1 - nl2 >= 2) or nl1 == 6) if is_dec else (nl1 >= 3)
            p2_won_set = ((nl2 >= 3 and nl2 - nl1 >= 2) or nl2 == 6) if is_dec else (nl2 >= 3)
            if p1_won_set:
                if s1_v + 1 >= target_sets:
                    return 1.0
                nss = 2 if cur_set_st == 1 else 1
                return solve_match_state(worm_h1, worm_h2, best_of, s1_v + 1, s2_v, 0, 0, nss, nss)
            if p2_won_set:
                if s2_v + 1 >= target_sets:
                    return 0.0
                nss = 2 if cur_set_st == 1 else 1
                return solve_match_state(worm_h1, worm_h2, best_of, s1_v, s2_v + 1, 0, 0, nss, nss)
            return solve_match_state(worm_h1, worm_h2, best_of, s1_v, s2_v, nl1, nl2, cur_set_st, 2 if cur_leg_st == 1 else 1)

        def next_set_prob(s1_v: int, s2_v: int, l1_v: int, l2_v: int, cur_leg_st: int, leg_winner: int) -> float:
            is_dec = s1_v == target_sets - 1 and s2_v == target_sets - 1
            nl1 = l1_v + (1 if leg_winner == 1 else 0)
            nl2 = l2_v + (1 if leg_winner == 2 else 0)
            p1_won_set = ((nl1 >= 3 and nl1 - nl2 >= 2) or nl1 == 6) if is_dec else (nl1 >= 3)
            p2_won_set = ((nl2 >= 3 and nl2 - nl1 >= 2) or nl2 == 6) if is_dec else (nl2 >= 3)
            if p1_won_set:
                return 1.0
            if p2_won_set:
                return 0.0
            return prob_win_set(worm_h1, worm_h2, nl1, nl2, 2 if cur_leg_st == 1 else 1, is_dec)

        # Match-level accumulators
        match_min_winner_wp = pre_p1 if winner_side == 1 else (1.0 - pre_p1)
        match_total_abs_wpa = 0.0
        match_max_dart_wpa = -1.0
        match_max_dart_label = ""
        match_max_visit_wpa = -1.0
        match_max_visit_label = ""
        match_dart_count = 0
        match_p1_darts = 0
        match_p1_pts = 0
        match_p2_darts = 0
        match_p2_pts = 0
        match_p1_180 = 0
        match_p2_180 = 0
        match_p1_co_hit = 0
        match_p1_co_att = 0
        match_p2_co_hit = 0
        match_p2_co_att = 0
        match_p1_md_att = 0
        match_p2_md_att = 0
        match_p1_legs = 0
        match_p2_legs = 0

        # Set grouping accumulator
        set_groups: dict[int, dict[str, Any]] = {}

        b1 = get_player_bucket(k1, p1_name)
        b2 = get_player_bucket(k2, p2_name)

        prev_worm_p1 = pre_p1

        for li, lg in enumerate(legs_raw):
            visits = lg.get("visits") or []
            if not visits:
                continue

            leg_num = safe_int(lg.get("legNum"), li + 1)
            set_num = safe_int(lg.get("set"), 1)
            leg_in_set = safe_int(lg.get("legInSet"), 1)
            starter = safe_int(lg.get("starter"), 0)
            if starter not in (1, 2):
                starter = 2 if safe_int(visits[0].get("who"), 1) == 2 else 1

            s1_before = safe_int(lg.get("s1Before"), 0)
            s2_before = safe_int(lg.get("s2Before"), 0)
            l1_before = safe_int(lg.get("l1Before"), 0)
            l2_before = safe_int(lg.get("l2Before"), 0)
            s1_after_leg = safe_int(lg.get("s1After"), s1_before)
            s2_after_leg = safe_int(lg.get("s2After"), s2_before)
            leg_winner = safe_int(lg.get("winner"), 0)
            if leg_winner not in (1, 2):
                leg_winner = 1 if (safe_int(lg.get("l1After"), l1_before) > l1_before or s1_after_leg > s1_before) else 2

            if leg_winner == 1:
                match_p1_legs += 1
            else:
                match_p2_legs += 1

            cur_set_st = set_starter_of(s1_before, s2_before)
            is_decider_set = s1_before == target_sets - 1 and s2_before == target_sets - 1
            is_decider = is_decider_set or (l1_before >= 2 and l2_before >= 2 and l1_before == l2_before)

            p1_can_win_set = ((l1_before + 1 >= 3 and (l1_before + 1) - l2_before >= 2) or (l1_before + 1 == 6)) if is_decider_set else (l1_before + 1 >= 3)
            p2_can_win_set = ((l2_before + 1 >= 3 and (l2_before + 1) - l1_before >= 2) or (l2_before + 1 == 6)) if is_decider_set else (l2_before + 1 >= 3)
            p1_can_win_match = p1_can_win_set and (s1_before + 1 >= target_sets)
            p2_can_win_match = p2_can_win_set and (s2_before + 1 >= target_sets)

            is_set_end_leg = bool(lg.get("setWonBy")) or (s1_after_leg != s1_before or s2_after_leg != s2_before)
            is_match_end_leg = (s1_after_leg >= target_sets or s2_after_leg >= target_sets) or (li == len(legs_raw) - 1)

            p_match_if_p1 = next_match_prob(s1_before, s2_before, l1_before, l2_before, cur_set_st, starter, 1)
            p_match_if_p2 = next_match_prob(s1_before, s2_before, l1_before, l2_before, cur_set_st, starter, 2)
            p_set_if_p1 = next_set_prob(s1_before, s2_before, l1_before, l2_before, starter, 1)
            p_set_if_p2 = next_set_prob(s1_before, s2_before, l1_before, l2_before, starter, 2)

            p_leg_start_p1 = leg_solver.solve_leg_prob(501, 501, starter, starter)
            leg_p_match_before = p_leg_start_p1 * p_match_if_p1 + (1.0 - p_leg_start_p1) * p_match_if_p2
            p1_match_end = (s1_after_leg > s2_after_leg) or (s1_after_leg == s2_after_leg and (winner_side == 1 or leg_winner == 1))
            leg_p_match_after = (1.0 if p1_match_end else 0.0) if is_match_end_leg else (p_match_if_p1 if leg_winner == 1 else p_match_if_p2)

            if set_num not in set_groups:
                set_groups[set_num] = {
                    "set_num": set_num,
                    "s_before": f"{s1_before}-{s2_before}",
                    "is_decider_set": is_decider_set,
                    "p_match_before": leg_p_match_before,
                    "p_match_after": leg_p_match_after,
                    "legs_p1": 0,
                    "legs_p2": 0,
                    "p1_pts": 0,
                    "p1_darts": 0,
                    "p2_pts": 0,
                    "p2_darts": 0,
                    "n_180s": 0,
                    "set_winner": 0,
                }
            sg = set_groups[set_num]
            sg["p_match_after"] = leg_p_match_after
            if leg_winner == 1:
                sg["legs_p1"] += 1
            else:
                sg["legs_p2"] += 1
            if is_set_end_leg:
                sg["set_winner"] = 1 if s1_after_leg > s1_before else 2

            rem1 = 501
            rem2 = 501
            p1_v_cnt = 0
            p2_v_cnt = 0
            leg_p1_pts = 0
            leg_p1_darts = 0
            leg_p2_pts = 0
            leg_p2_darts = 0
            leg_180s = 0

            s_before_str = f"{s1_before}-{s2_before}"
            l_before_str = f"{l1_before}-{l2_before}"

            for vi, v in enumerate(visits):
                who = 2 if safe_int(v.get("who"), 1) == 2 else 1
                if who == 1:
                    p1_v_cnt += 1
                else:
                    p2_v_cnt += 1
                visit_in_leg = vi + 1
                visit_start_rem = rem1 if who == 1 else rem2
                opp_rem = rem2 if who == 1 else rem1
                v_rem_raw = v.get("rem")
                visit_end_rem = safe_int(v_rem_raw, max(0, visit_start_rem - safe_int(v.get("score"), 0))) if v_rem_raw is not None else max(0, visit_start_rem - safe_int(v.get("score"), 0))

                is_bust_v = bool(v.get("isBust"))
                is_180_v = bool(v.get("is180"))
                is_co_v = bool(v.get("isCo"))
                score_val = 0 if is_bust_v else safe_int(v.get("score"), max(0, visit_start_rem - visit_end_rem))
                darts_str = str(v.get("darts") or "").strip()

                r1_after_v = visit_end_rem if who == 1 else rem1
                r2_after_v = visit_end_rem if who == 2 else rem2
                is_last_visit_in_leg = vi == len(visits) - 1
                is_leg_end_v = (r1_after_v <= 0 or r2_after_v <= 0 or is_co_v or (is_last_visit_in_leg and leg_winner > 0))
                is_match_end_v = is_leg_end_v and is_match_end_leg

                # Exact visit-level probabilities (matching buildWormPoints in match.qmd)
                p_leg1_v_before = leg_solver.solve_leg_prob(rem1, rem2, who, starter)
                if is_leg_end_v:
                    p_leg1_v_after = 1.0 if (r1_after_v <= 0 or (r2_after_v > 0 and leg_winner == 1)) else 0.0
                else:
                    p_leg1_v_after = leg_solver.solve_leg_prob(r1_after_v, r2_after_v, 2 if who == 1 else 1, starter)

                p_set1_v_before = p_leg1_v_before * p_set_if_p1 + (1.0 - p_leg1_v_before) * p_set_if_p2
                p_set1_v_after = p_leg1_v_after * p_set_if_p1 + (1.0 - p_leg1_v_after) * p_set_if_p2
                p_match1_v_before = p_leg1_v_before * p_match_if_p1 + (1.0 - p_leg1_v_before) * p_match_if_p2
                p_match1_v_after = (1.0 if p1_match_end else 0.0) if is_match_end_v else (p_leg1_v_after * p_match_if_p1 + (1.0 - p_leg1_v_after) * p_match_if_p2)

                # Shooter perspective
                p_leg_vb = p_leg1_v_before if who == 1 else (1.0 - p_leg1_v_before)
                p_leg_va = p_leg1_v_after if who == 1 else (1.0 - p_leg1_v_after)
                leg_wpa_pp_v = (p_leg_va - p_leg_vb) * 100.0

                p_set_vb = p_set1_v_before if who == 1 else (1.0 - p_set1_v_before)
                p_set_va = p_set1_v_after if who == 1 else (1.0 - p_set1_v_after)
                set_wpa_pp_v = (p_set_va - p_set_vb) * 100.0

                p_match_vb = p_match1_v_before if who == 1 else (1.0 - p_match1_v_before)
                p_match_va = p_match1_v_after if who == 1 else (1.0 - p_match1_v_after)
                visit_wpa_pp = (p_match_va - p_match_vb) * 100.0
                visit_title_wpa_pp = visit_wpa_pp * title_lev_pp / 100.0

                # Track worm continuity vs prev_worm_p1
                worm_delta_err = abs((p_match1_v_after - prev_worm_p1) * 100.0 - (p_match1_v_after - p_match1_v_before) * 100.0)
                if worm_delta_err > max_telescopic_err:
                    max_telescopic_err = worm_delta_err
                prev_worm_p1 = p_match1_v_after

                # Winner live WP tracking
                w_wp_after_v = p_match1_v_after if winner_side == 1 else (1.0 - p_match1_v_after)
                if w_wp_after_v < match_min_winner_wp:
                    match_min_winner_wp = w_wp_after_v

                p_key = k1 if who == 1 else k2
                p_name = p1_name if who == 1 else p2_name
                o_name = p2_name if who == 1 else p1_name
                pb = b1 if who == 1 else b2
                hull = hull1 if who == 1 else hull2
                with_throw = who == starter
                leading_sets = (s1_before > s2_before) if who == 1 else (s2_before > s1_before)
                trailing_sets = (s1_before < s2_before) if who == 1 else (s2_before < s1_before)

                d_list = v.get("d") if isinstance(v.get("d"), list) else []
                n_darts_v = len(d_list) if d_list else safe_int(v.get("nDarts"), 3)

                if who == 1:
                    leg_p1_pts += score_val
                    leg_p1_darts += n_darts_v
                    sg["p1_pts"] += score_val
                    sg["p1_darts"] += n_darts_v
                    match_p1_pts += score_val
                    match_p1_darts += n_darts_v
                    if is_180_v:
                        match_p1_180 += 1
                    if p1_v_cnt <= 3:
                        pb["f9_pts"] += score_val
                        pb["f9_darts"] += n_darts_v
                else:
                    leg_p2_pts += score_val
                    leg_p2_darts += n_darts_v
                    sg["p2_pts"] += score_val
                    sg["p2_darts"] += n_darts_v
                    match_p2_pts += score_val
                    match_p2_darts += n_darts_v
                    if is_180_v:
                        match_p2_180 += 1
                    if p2_v_cnt <= 3:
                        pb["f9_pts"] += score_val
                        pb["f9_darts"] += n_darts_v

                pb["pts_scored"] += score_val
                pb["darts_thrown"] += n_darts_v
                if is_180_v:
                    leg_180s += 1
                    sg["n_180s"] += 1
                    pb["n_180s"] += 1
                elif score_val >= 140:
                    pb["n_140s"] += 1

                # Per-dart processing
                cur_rem = visit_start_rem
                prev1_seg = 0
                prev1_mult = 0
                prev2_seg = 0
                prev2_mult = 0
                visit_sec_sum = 0.0
                visit_max_sec = 0.0
                dart_wpa_sum_in_visit = 0.0

                for k_idx, tup in enumerate(d_list):
                    if not isinstance(tup, (list, tuple)) or len(tup) < 4:
                        continue
                    seg = safe_int(tup[0], 0)
                    mult = safe_int(tup[1], 0)
                    pts = safe_int(tup[2], 0)
                    rem_after = safe_int(tup[3], cur_rem)
                    time_sec = safe_float(tup[4], 0.0) if len(tup) > 4 else 0.0
                    is_co_att = (safe_int(tup[5], 0) == 1) if len(tup) > 5 else False

                    dart_idx = k_idx + 1
                    is_final_in_visit = k_idx == len(d_list) - 1
                    is_bust_d = bool(is_bust_v and is_final_in_visit)
                    is_co_hit = (rem_after == 0) and (not is_bust_v)
                    rem_before = cur_rem
                    darts_left_before = max(1, 3 - k_idx)
                    # Only force 0 remaining darts on checkout/bust or 3rd dart;
                    # if telemetry dropped Dart 3 on a non-CO, non-bust visit,
                    # preserve darts_left_after = 3 - (k_idx + 1) so Dart 2 isn't
                    # unfairly blamed for the unrecorded Dart 3.
                    incomplete_visit = (len(d_list) < 3) and (not is_co_v) and (not is_bust_v)
                    darts_left_after = 0 if (is_co_hit or is_bust_d or (is_final_in_visit and not incomplete_visit)) else max(0, 3 - (k_idx + 1))

                    is_setup = bool(
                        (not is_co_hit)
                        and (not is_bust_d)
                        and (not is_co_att)
                        and seg > 0
                        and mult > 0
                        and rem_before <= 170
                        and ((2 <= rem_after <= 40 and rem_after % 2 == 0) or (rem_after == 50 and darts_left_after == 1))
                    )
                    is_leg_end_d = is_final_in_visit and (is_co_hit or visit_end_rem <= 0 or is_co_v or (is_last_visit_in_leg and leg_winner > 0))
                    is_match_end_d = bool(is_leg_end_d and is_match_end_leg)

                    # Set dart / Match dart = checkout attempt to win set / match (matches Sportradar boxScore!)
                    is_set_dart = bool(is_co_att and ((who == 1 and p1_can_win_set) or (who == 2 and p2_can_win_set)))
                    is_match_dart = bool(is_co_att and ((who == 1 and p1_can_win_match) or (who == 2 and p2_can_win_match)))

                    # Exact per-dart Markov probabilities (matches extractTelemetryDarts in match.qmd)
                    r1_b = rem_before if who == 1 else rem1
                    r2_b = rem_before if who == 2 else rem2
                    use_end_rem = is_final_in_visit and not incomplete_visit
                    r1_a = (visit_end_rem if use_end_rem else rem_after) if who == 1 else rem1
                    r2_a = (visit_end_rem if use_end_rem else rem_after) if who == 2 else rem2

                    p_leg1_b = leg_solver.solve_mid_visit_leg_prob(r1_b, r2_b, who, darts_left_before, starter)
                    if is_co_hit or is_leg_end_d:
                        p_leg1_a = 1.0 if (r1_a <= 0 or (r2_a > 0 and leg_winner == 1)) else 0.0
                    else:
                        p_leg1_a = leg_solver.solve_mid_visit_leg_prob(r1_a, r2_a, who, darts_left_after, starter)

                    p_set1_b = p_leg1_b * p_set_if_p1 + (1.0 - p_leg1_b) * p_set_if_p2
                    p_set1_a = p_leg1_a * p_set_if_p1 + (1.0 - p_leg1_a) * p_set_if_p2
                    p_match1_b = p_leg1_b * p_match_if_p1 + (1.0 - p_leg1_b) * p_match_if_p2
                    p_match1_a = (1.0 if p1_match_end else 0.0) if is_match_end_d else (p_leg1_a * p_match_if_p1 + (1.0 - p_leg1_a) * p_match_if_p2)

                    p_leg_b = p_leg1_b if who == 1 else (1.0 - p_leg1_b)
                    p_leg_a = p_leg1_a if who == 1 else (1.0 - p_leg1_a)
                    dart_leg_wpa_pp = (p_leg_a - p_leg_b) * 100.0

                    p_set_b = p_set1_b if who == 1 else (1.0 - p_set1_b)
                    p_set_a = p_set1_a if who == 1 else (1.0 - p_set1_a)
                    dart_set_wpa_pp = (p_set_a - p_set_b) * 100.0

                    p_match_b = p_match1_b if who == 1 else (1.0 - p_match1_b)
                    p_match_a = p_match1_a if who == 1 else (1.0 - p_match1_a)
                    dart_match_wpa_pp = (p_match_a - p_match_b) * 100.0
                    dart_title_wpa_pp = dart_match_wpa_pp * title_lev_pp / 100.0

                    dart_wpa_sum_in_visit += dart_match_wpa_pp

                    # Track winner min WP at dart resolution too
                    w_wp_d = p_match1_a if winner_side == 1 else (1.0 - p_match1_a)
                    if w_wp_d < match_min_winner_wp:
                        match_min_winner_wp = w_wp_d

                    bed = studio_format_bed(seg, mult)
                    after_treble = bool(k_idx > 0 and prev1_mult == 3)
                    on_180 = bool(dart_idx == 3 and prev1_seg == 20 and prev1_mult == 3 and prev2_seg == 20 and prev2_mult == 3)
                    is_180_dart = bool(is_180_v and dart_idx == 3)
                    t19_switch = bool(k_idx > 0 and seg == 19 and prev1_seg == 20)

                    seed_key = f"{match_id}:{leg_num}:{visit_in_leg}:{dart_idx}"
                    x_mm, y_mm = place_dart_bed_exact(seg, mult, seed_key, hull, rem_before, is_co_att)

                    if dart_idx > 1 and time_sec > 0.0:
                        visit_sec_sum += time_sec
                        if time_sec > visit_max_sec:
                            visit_max_sec = time_sec
                        pb["pace_sum"] += time_sec
                        pb["pace_n"] += 1
                        if rem_before > 170:
                            pb["scoring_pace_sum"] += time_sec
                            pb["scoring_pace_n"] += 1
                        else:
                            pb["pressure_pace_sum"] += time_sec
                            pb["pressure_pace_n"] += 1

                    # Player & match counters
                    match_dart_count += 1
                    match_total_abs_wpa += abs(dart_match_wpa_pp)
                    pb["total_match_wpa_pp"] += dart_match_wpa_pp
                    if is_co_att:
                        pb["co_att"] += 1
                        pb["clutch_co_wpa_pp"] += dart_match_wpa_pp
                        if who == 1:
                            match_p1_co_att += 1
                        else:
                            match_p2_co_att += 1
                    if is_co_hit:
                        pb["co_hit"] += 1
                        if who == 1:
                            match_p1_co_hit += 1
                        else:
                            match_p2_co_hit += 1
                    if is_match_dart:
                        pb["match_darts_att"] += 1
                        if who == 1:
                            match_p1_md_att += 1
                        else:
                            match_p2_md_att += 1
                        if is_co_hit:
                            pb["match_darts_hit"] += 1

                    if rem_before > 170:
                        pb["open_darts"] += 1
                        if seg == 20 and mult == 3:
                            pb["open_t20"] += 1
                        if k_idx > 0 and prev1_seg == 20:
                            pb["t19_opp"] += 1
                            if seg == 19:
                                pb["t19_sw"] += 1
                    if not is_co_att:
                        if seg == 20 and mult == 3:
                            pb["zone_t20"] += 1
                            pb["zone_n"] += 1
                        elif seg == 20 and mult == 1:
                            pb["zone_s20"] += 1
                            pb["zone_n"] += 1
                        elif seg == 5 and mult in (1, 3):
                            pb["zone_l5"] += 1
                            pb["zone_n"] += 1
                        elif seg == 1 and mult in (1, 3):
                            pb["zone_r1"] += 1
                            pb["zone_n"] += 1

                    sign_str = "+" if dart_match_wpa_pp >= 0 else ""
                    co_tag = " CO" if is_co_hit else (" (MD)" if is_match_dart else "")
                    d_lbl = f"{short_name(p_name)} S{set_num} L{leg_in_set} V{visit_in_leg} D{dart_idx} ({bed}{co_tag}) {sign_str}{dart_match_wpa_pp:.1f}pp"
                    if abs(dart_match_wpa_pp) > match_max_dart_wpa:
                        match_max_dart_wpa = abs(dart_match_wpa_pp)
                        match_max_dart_label = d_lbl
                    if dart_match_wpa_pp > pb["best_dart_wpa_pp"]:
                        pb["best_dart_wpa_pp"] = dart_match_wpa_pp
                        pb["best_dart_desc"] = f"vs {short_name(o_name)} S{set_num} L{leg_in_set} V{visit_in_leg} D{dart_idx} ({bed}{co_tag}) {sign_str}{dart_match_wpa_pp:.1f}pp"
                        pb["best_dart_match_id"] = match_id
                    if dart_match_wpa_pp < pb["worst_dart_wpa_pp"]:
                        pb["worst_dart_wpa_pp"] = dart_match_wpa_pp
                        pb["worst_dart_desc"] = f"vs {short_name(o_name)} S{set_num} L{leg_in_set} V{visit_in_leg} D{dart_idx} ({bed}{co_tag}) {sign_str}{dart_match_wpa_pp:.1f}pp"

                    darts_rows.append({
                        "match_id": match_id,
                        "round": round_num,
                        "stage": stage,
                        "match_date": match_date,
                        "p1_name": p1_name,
                        "p2_name": p2_name,
                        "final_score": final_score,
                        "player_key": p_key,
                        "player_name": p_name,
                        "opp_name": o_name,
                        "side": who,
                        "set_num": set_num,
                        "leg_in_set": leg_in_set,
                        "leg_num": leg_num,
                        "visit_num": visit_in_leg,
                        "dart_idx": dart_idx,
                        "seg": seg,
                        "mult": mult,
                        "bed": bed,
                        "pts": pts,
                        "rem_before": rem_before,
                        "rem_after": rem_after,
                        "opp_rem": opp_rem,
                        "darts_left_after": darts_left_after,
                        "time_sec": time_sec,
                        "is_co_att": is_co_att,
                        "is_co_hit": is_co_hit,
                        "is_180_dart": is_180_dart,
                        "is_bust": is_bust_d,
                        "is_setup": is_setup,
                        "is_match_dart": is_match_dart,
                        "is_set_dart": is_set_dart,
                        "after_treble": after_treble,
                        "on_180": on_180,
                        "t19_switch": t19_switch,
                        "with_throw": with_throw,
                        "leading_sets": leading_sets,
                        "trailing_sets": trailing_sets,
                        "is_decider": is_decider,
                        "s_before": s_before_str,
                        "l_before": l_before_str,
                        "p_leg_before": p_leg_b,
                        "p_leg_after": p_leg_a,
                        "dart_leg_wpa_pp": dart_leg_wpa_pp,
                        "p_set_before": p_set_b,
                        "p_set_after": p_set_a,
                        "dart_set_wpa_pp": dart_set_wpa_pp,
                        "p_match_before": p_match_b,
                        "p_match_after": p_match_a,
                        "dart_match_wpa_pp": dart_match_wpa_pp,
                        "visit_wpa_pp": visit_wpa_pp,
                        "title_wpa_pp": dart_title_wpa_pp,
                        "visit_str": darts_str,
                        "x_mm": x_mm,
                        "y_mm": y_mm,
                    })

                    prev2_seg, prev2_mult = prev1_seg, prev1_mult
                    prev1_seg, prev1_mult = seg, mult
                    cur_rem = rem_after

                if d_list:
                    if len(d_list) == 3 or is_co_v or is_bust_v:
                        tele_err = abs(dart_wpa_sum_in_visit - visit_wpa_pp)
                        if tele_err > max_telescopic_err:
                            max_telescopic_err = tele_err
                else:
                    # Visit lacked per-dart tuples: still include its match WPA in player & match totals
                    match_total_abs_wpa += abs(visit_wpa_pp)
                    pb["total_match_wpa_pp"] += visit_wpa_pp

                v_sign = "+" if visit_wpa_pp >= 0 else ""
                v_act = f"{score_val} CO" if is_co_v else ("BUST" if is_bust_v else str(score_val))
                v_lbl = f"{short_name(p_name)} S{set_num} L{leg_in_set} V{visit_in_leg} ({v_act}) {v_sign}{visit_wpa_pp:.1f}pp"
                if abs(visit_wpa_pp) > match_max_visit_wpa:
                    match_max_visit_wpa = abs(visit_wpa_pp)
                    match_max_visit_label = v_lbl

                visits_rows.append({
                    "match_id": match_id,
                    "round": round_num,
                    "stage": stage,
                    "match_date": match_date,
                    "player_key": p_key,
                    "player_name": p_name,
                    "opp_name": o_name,
                    "side": who,
                    "set_num": set_num,
                    "leg_in_set": leg_in_set,
                    "leg_num": leg_num,
                    "visit_num": visit_in_leg,
                    "score": score_val,
                    "n_darts": n_darts_v,
                    "darts_str": darts_str,
                    "rem_before": visit_start_rem,
                    "rem_after": visit_end_rem,
                    "opp_rem": opp_rem,
                    "is_180": is_180_v,
                    "is_co": is_co_v,
                    "is_bust": is_bust_v,
                    "visit_sec": visit_sec_sum,
                    "max_dart_sec": visit_max_sec,
                    "with_throw": with_throw,
                    "is_decider": is_decider,
                    "s_before": s_before_str,
                    "l_before": l_before_str,
                    "p_leg_before": p_leg_vb,
                    "p_leg_after": p_leg_va,
                    "leg_wpa_pp": leg_wpa_pp_v,
                    "p_set_before": p_set_vb,
                    "p_set_after": p_set_va,
                    "set_wpa_pp": set_wpa_pp_v,
                    "p_match_before": p_match_vb,
                    "p_match_after": p_match_va,
                    "visit_wpa_pp": visit_wpa_pp,
                    "title_wpa_pp": visit_title_wpa_pp,
                })

                if who == 1:
                    rem1 = visit_end_rem
                else:
                    rem2 = visit_end_rem

            # Leg row
            co_val = safe_int(lg.get("checkout"), 0)
            w_darts = safe_int(lg.get("winnerDarts"), leg_p1_darts if leg_winner == 1 else leg_p2_darts)
            if leg_winner == 1 and co_val > b1["high_co"]:
                b1["high_co"] = co_val
            elif leg_winner == 2 and co_val > b2["high_co"]:
                b2["high_co"] = co_val

            leg_match_wpa_pp = (leg_p_match_after - leg_p_match_before) * 100.0
            legs_rows.append({
                "match_id": match_id,
                "round": round_num,
                "stage": stage,
                "match_date": match_date,
                "p1_name": p1_name,
                "p2_name": p2_name,
                "set_num": set_num,
                "leg_in_set": leg_in_set,
                "leg_num": leg_num,
                "starter_name": p1_name if starter == 1 else p2_name,
                "winner_key": k1 if leg_winner == 1 else k2,
                "winner_name": p1_name if leg_winner == 1 else p2_name,
                "loser_name": p2_name if leg_winner == 1 else p1_name,
                "winner_darts": w_darts,
                "checkout": co_val,
                "is_break": leg_winner != starter,
                "is_decider": is_decider,
                "p1_leg_3da": (3.0 * leg_p1_pts / leg_p1_darts) if leg_p1_darts > 0 else 0.0,
                "p2_leg_3da": (3.0 * leg_p2_pts / leg_p2_darts) if leg_p2_darts > 0 else 0.0,
                "n_180s": leg_180s,
                "s_before": s_before_str,
                "l_before": l_before_str,
                "p_match_before": leg_p_match_before,
                "p_match_after": leg_p_match_after,
                "leg_match_wpa_pp": leg_match_wpa_pp,
                "winner_wpa_pp": leg_match_wpa_pp if leg_winner == 1 else -leg_match_wpa_pp,
            })

        # Set rows for this match
        for sn in sorted(set_groups.keys()):
            sg = set_groups[sn]
            sw = sg["set_winner"]
            if sw not in (1, 2):
                sw = 1 if sg["legs_p1"] > sg["legs_p2"] else 2
            set_match_wpa_pp = (sg["p_match_after"] - sg["p_match_before"]) * 100.0
            sets_rows.append({
                "match_id": match_id,
                "round": round_num,
                "stage": stage,
                "match_date": match_date,
                "p1_name": p1_name,
                "p2_name": p2_name,
                "set_num": sn,
                "legs_p1": sg["legs_p1"],
                "legs_p2": sg["legs_p2"],
                "set_winner_key": k1 if sw == 1 else k2,
                "set_winner_name": p1_name if sw == 1 else p2_name,
                "p1_set_3da": (3.0 * sg["p1_pts"] / sg["p1_darts"]) if sg["p1_darts"] > 0 else 0.0,
                "p2_set_3da": (3.0 * sg["p2_pts"] / sg["p2_darts"]) if sg["p2_darts"] > 0 else 0.0,
                "n_180s": sg["n_180s"],
                "is_decider_set": sg["is_decider_set"],
                "s_before": sg["s_before"],
                "p_match_before": sg["p_match_before"],
                "p_match_after": sg["p_match_after"],
                "set_match_wpa_pp": set_match_wpa_pp,
                "winner_wpa_pp": set_match_wpa_pp if sw == 1 else -set_match_wpa_pp,
            })

        # Update player match/set/leg aggregates + boxScore weighted telemetry
        b1["matches_played"] += 1
        b2["matches_played"] += 1
        if winner_side == 1:
            b1["matches_won"] += 1
        else:
            b2["matches_won"] += 1
        b1["sets_won"] += score1
        b1["sets_lost"] += score2
        b2["sets_won"] += score2
        b2["sets_lost"] += score1
        b1["legs_won"] += match_p1_legs
        b1["legs_lost"] += match_p2_legs
        b2["legs_won"] += match_p2_legs
        b2["legs_lost"] += match_p1_legs

        for side_i, pb, n_d in ((1, b1, match_p1_darts), (2, b2, match_p2_darts)):
            pref = f"p{side_i}"
            od = safe_float(ms.get(f"{pref}OpenDarts"), 0.0)
            t20p = ms.get(f"{pref}T20Pct")
            if od > 0 and t20p is not None and is_finite(t20p):
                pb["bs_open_darts"] += od
                pb["bs_t20_weighted"] += od * float(t20p)
            t19sw = ms.get(f"{pref}T19SwitchPct")
            if n_d > 0 and t19sw is not None and is_finite(t19sw):
                pb["bs_t19_sw_weight"] += float(n_d)
                pb["bs_t19_sw_weighted"] += float(n_d) * float(t19sw)
            pdel = ms.get(f"{pref}PressureDeltaSec")
            if n_d > 0 and pdel is not None and is_finite(pdel):
                pb["bs_pdelta_weight"] += float(n_d)
                pb["bs_pdelta_weighted"] += float(n_d) * float(pdel)

        p1_avg_val = safe_float(ms.get("p1Avg"), (3.0 * match_p1_pts / match_p1_darts) if match_p1_darts > 0 else 0.0)
        p2_avg_val = safe_float(ms.get("p2Avg"), (3.0 * match_p2_pts / match_p2_darts) if match_p2_darts > 0 else 0.0)
        p1_co_pct_val = safe_float(ms.get("p1CoPct"), (100.0 * match_p1_co_hit / match_p1_co_att) if match_p1_co_att > 0 else 0.0)
        p2_co_pct_val = safe_float(ms.get("p2CoPct"), (100.0 * match_p2_co_hit / match_p2_co_att) if match_p2_co_att > 0 else 0.0)
        p1_pdel_val = safe_float(ms.get("p1PressureDeltaSec"), 0.0)
        p2_pdel_val = safe_float(ms.get("p2PressureDeltaSec"), 0.0)
        upset_prob = pre_p1 if winner_side == 1 else (1.0 - pre_p1)
        comeback_pp = max(0.0, (1.0 - match_min_winner_wp) * 100.0)

        matches_rows.append({
            "match_id": match_id,
            "round": round_num,
            "stage": stage,
            "match_date": match_date,
            "p1_key": k1,
            "p1_name": p1_name,
            "p2_key": k2,
            "p2_name": p2_name,
            "score1": score1,
            "score2": score2,
            "winner_key": winner_key,
            "winner_name": winner_name,
            "pre_p1": pre_p1,
            "upset_prob": upset_prob,
            "min_winner_wp": match_min_winner_wp,
            "comeback_pp": comeback_pp,
            "total_abs_wpa_pp": match_total_abs_wpa,
            "max_dart_wpa_pp": max(0.0, match_max_dart_wpa),
            "max_dart_label": match_max_dart_label,
            "max_visit_wpa_pp": max(0.0, match_max_visit_wpa),
            "max_visit_label": match_max_visit_label,
            "p1_avg": p1_avg_val,
            "p2_avg": p2_avg_val,
            "p1_180s": safe_int(ms.get("p1_180s"), match_p1_180),
            "p2_180s": safe_int(ms.get("p2_180s"), match_p2_180),
            "p1_co_pct": p1_co_pct_val,
            "p2_co_pct": p2_co_pct_val,
            "p1_match_darts_att": safe_int(ms.get("p1MatchDartsAtt"), match_p1_md_att),
            "p2_match_darts_att": safe_int(ms.get("p2MatchDartsAtt"), match_p2_md_att),
            "p1_pressure_delta_sec": p1_pdel_val,
            "p2_pressure_delta_sec": p2_pdel_val,
            "n_legs": len(legs_raw),
            "n_darts": match_dart_count,
            "title_leverage_pp": title_lev_pp,
        })

    # Build players table
    players_rows: list[dict[str, Any]] = []
    for pkey in sorted(player_acc.keys()):
        pb = player_acc[pkey]
        r_prof = ratings_by_key.get(pkey, {})
        a_prof = acc_by_key.get(pkey, {})

        avg_3da = (3.0 * pb["pts_scored"] / pb["darts_thrown"]) if pb["darts_thrown"] > 0 else 0.0
        first9_avg = (3.0 * pb["f9_pts"] / pb["f9_darts"]) if pb["f9_darts"] > 0 else 0.0
        co_pct = (100.0 * pb["co_hit"] / pb["co_att"]) if pb["co_att"] > 0 else 0.0

        if pb["bs_open_darts"] > 0:
            t20_pct = pb["bs_t20_weighted"] / pb["bs_open_darts"]
        elif pb["open_darts"] > 0:
            t20_pct = 100.0 * pb["open_t20"] / pb["open_darts"]
        else:
            t20_pct = 0.0

        if pb["bs_t19_sw_weight"] > 0:
            t19_sw_pct = pb["bs_t19_sw_weighted"] / pb["bs_t19_sw_weight"]
        elif pb["t19_opp"] > 0:
            t19_sw_pct = 100.0 * pb["t19_sw"] / pb["t19_opp"]
        else:
            t19_sw_pct = 0.0

        avg_pace_sec = (pb["pace_sum"] / pb["pace_n"]) if pb["pace_n"] > 0 else 0.0
        if pb["bs_pdelta_weight"] > 0:
            pressure_delta = pb["bs_pdelta_weighted"] / pb["bs_pdelta_weight"]
        elif pb["pressure_pace_n"] > 0 and pb["scoring_pace_n"] > 0:
            pressure_delta = (pb["pressure_pace_sum"] / pb["pressure_pace_n"]) - (pb["scoring_pace_sum"] / pb["scoring_pace_n"])
        else:
            pressure_delta = 0.0

        # Tournament T20 hull (matches match.qmd computePlayerTelemetryStats)
        hull_p = None
        if pb["zone_n"] >= 12 and pb["zone_t20"] >= 1 and (pb["zone_t20"] + pb["zone_s20"]) >= 2:
            denom = pb["zone_n"] + 0.5
            z_t20 = (pb["zone_t20"] / denom) * 100.0
            z_s20 = (pb["zone_s20"] / denom) * 100.0
            z_l5 = ((pb["zone_l5"] + 0.25) / denom) * 100.0
            z_r1 = ((pb["zone_r1"] + 0.25) / denom) * 100.0
            hull_p = estimate_t20_hull(z_t20, z_s20, z_l5, z_r1)
        if hull_p is not None:
            sx_mm = hull_p["sx"]
            sy_mm = hull_p["sy"]
            dx_mm = hull_p["mx"]
        else:
            sx_mm = safe_float(a_prof.get("sigma_x_mm"), STUDIO_STAGE_AVG_HULL["sx"])
            sy_mm = safe_float(a_prof.get("sigma_y_mm"), STUDIO_STAGE_AVG_HULL["sy"])
            dx_mm = safe_float(a_prof.get("drift_x_mm"), STUDIO_STAGE_AVG_HULL["mx"])

        players_rows.append({
            "player_key": pkey,
            "player_name": pb["player_name"],
            "matches_played": pb["matches_played"],
            "matches_won": pb["matches_won"],
            "sets_won": pb["sets_won"],
            "sets_lost": pb["sets_lost"],
            "legs_won": pb["legs_won"],
            "legs_lost": pb["legs_lost"],
            "darts_thrown": pb["darts_thrown"],
            "avg_3da": avg_3da,
            "first9_avg": first9_avg,
            "n_180s": pb["n_180s"],
            "n_140s": pb["n_140s"],
            "co_hit": pb["co_hit"],
            "co_att": pb["co_att"],
            "co_pct": co_pct,
            "high_co": pb["high_co"],
            "t20_pct": t20_pct,
            "t19_switch_pct": t19_sw_pct,
            "avg_pace_sec": avg_pace_sec,
            "pressure_pace_delta_sec": pressure_delta,
            "total_match_wpa_pp": pb["total_match_wpa_pp"],
            "clutch_co_wpa_pp": pb["clutch_co_wpa_pp"],
            "best_dart_wpa_pp": pb["best_dart_wpa_pp"] if pb["best_dart_wpa_pp"] > -1e8 else 0.0,
            "best_dart_desc": pb["best_dart_desc"],
            "best_dart_match_id": pb["best_dart_match_id"],
            "worst_dart_wpa_pp": pb["worst_dart_wpa_pp"] if pb["worst_dart_wpa_pp"] < 1e8 else 0.0,
            "worst_dart_desc": pb["worst_dart_desc"],
            "match_darts_hit": pb["match_darts_hit"],
            "match_darts_att": pb["match_darts_att"],
            "sigma_x_mm": sx_mm,
            "sigma_y_mm": sy_mm,
            "drift_x_mm": dx_mm,
            "itg_rating": safe_float(r_prof.get("itg_rating"), 88.0),
        })

    # Write all 6 parquets and validate browser-safe schema
    outputs = [
        ("wc2027_explorer_darts.parquet", darts_rows, SCHEMA_DARTS),
        ("wc2027_explorer_visits.parquet", visits_rows, SCHEMA_VISITS),
        ("wc2027_explorer_legs.parquet", legs_rows, SCHEMA_LEGS),
        ("wc2027_explorer_sets.parquet", sets_rows, SCHEMA_SETS),
        ("wc2027_explorer_matches.parquet", matches_rows, SCHEMA_MATCHES),
        ("wc2027_explorer_players.parquet", players_rows, SCHEMA_PLAYERS),
    ]
    stats: dict[str, tuple[int, int]] = {}
    for fname, rows, schema in outputs:
        out_path = ITG_R2_DIR / fname
        write_clean_parquet(rows, schema, out_path)
        n_rows, n_bytes = validate_parquet_browser_safe(out_path)
        stats[fname] = (n_rows, n_bytes)

    elapsed = time.perf_counter() - t0
    return {
        "elapsed_sec": elapsed,
        "matches_fetched": fetched_count,
        "max_telescopic_err": max_telescopic_err,
        "stats": stats,
        "darts_rows": darts_rows,
        "visits_rows": visits_rows,
        "legs_rows": legs_rows,
        "sets_rows": sets_rows,
        "matches_rows": matches_rows,
        "players_rows": players_rows,
    }


def main() -> int:
    res = build_explorer_tables()
    print(f"Built WC 2027 Explorer tables in {res['elapsed_sec']:.2f}s ({res['matches_fetched']} matches, max telescopic err: {res['max_telescopic_err']:.2e})")
    for fname, (n_rows, n_bytes) in res["stats"].items():
        print(f"  {fname:36s}  rows={n_rows:6d}  bytes={n_bytes:8d} ({n_bytes / 1024:.1f} KB)")

    # Parity spot-check: Searle vs Sykes S3 L5 V8
    searle_v8 = [
        d for d in res["darts_rows"]
        if d["match_id"] == "518564" and d["set_num"] == 3 and d["leg_in_set"] == 5 and d["visit_num"] == 8
    ]
    if searle_v8:
        print("\nParity check: Searle vs Sykes (518564) S3 L5 V8:")
        for d in searle_v8:
            print(
                f"  D{d['dart_idx']} ({d['bed']}, {d['rem_before']}->{d['rem_after']}): "
                f"LegWPA={d['dart_leg_wpa_pp']:+.2f}pp  SetWPA={d['dart_set_wpa_pp']:+.2f}pp  "
                f"MatchWPA={d['dart_match_wpa_pp']:+.2f}pp  (VisitWPA={d['visit_wpa_pp']:+.2f}pp)"
            )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
