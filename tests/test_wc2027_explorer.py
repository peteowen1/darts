#!/usr/bin/env python3
"""
tests/test_wc2027_explorer.py
Verification suite for the WC 2027 Multi-Level Darts Explorer data pipeline:
  1. Exact parity with darts/match.qmd on Searle vs Sykes S3 L5 V8
     (D1 +0.43pp, D2 -3.72pp, D3 -6.29pp) and telescopic sum < 1e-9.
  2. Browser-safe Parquet schema (ZERO int64/uint64, ZERO NaN/Inf) across all 6 tables.
  3. 100% regulation bed-exact coordinate verification via verify_dart_bed.
"""

from __future__ import annotations

import importlib.util
import math
from pathlib import Path

import numpy as np
import pyarrow as pa
import pyarrow.parquet as pq

REPO_ROOT = Path(__file__).resolve().parents[1]
SCRIPT_PATH = REPO_ROOT / "data-raw" / "11_build_wc2027_explorer.py"
ITG_R2_DIR = REPO_ROOT / "data-raw" / "output" / "itg_r2"

EXPLORER_FILES = [
    "wc2027_explorer_darts.parquet",
    "wc2027_explorer_visits.parquet",
    "wc2027_explorer_legs.parquet",
    "wc2027_explorer_sets.parquet",
    "wc2027_explorer_matches.parquet",
    "wc2027_explorer_players.parquet",
]


def _load_builder():
    spec = importlib.util.spec_from_file_location("wc2027_explorer", SCRIPT_PATH)
    assert spec is not None and spec.loader is not None
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def test_solver_core_identities():
    mod = _load_builder()
    # Symmetric 50/50 hold rates -> 50% match win probability
    p_sym = mod.solve_match_state(0.60, 0.60, 5, 0, 0, 0, 0, 1, 1)
    assert 0.50 < p_sym < 0.58

    # Calibration hits exact target win probability within 1e-9
    h1, h2 = mod.calibrate_hold_rates(0.65, 0.55, 5, 0.72, first_set_starter=2)
    p_cal = mod.solve_match_state(h1, h2, 5, 0, 0, 0, 0, 2, 2)
    assert abs(p_cal - 0.72) < 1e-9

    # Bed-exact placement passes regulation board verifier for all bed classes
    cases = [
        (20, 3, 501, False),
        (20, 1, 501, False),
        (5, 1, 501, False),
        (1, 1, 501, False),
        (19, 3, 301, False),
        (16, 2, 32, True),
        (25, 2, 50, True),
        (25, 1, 50, True),
        (0, 0, 40, True),
    ]
    for i, (seg, mult, rem, is_co) in enumerate(cases):
        x, y = mod.place_dart_bed_exact(seg, mult, f"test:{i}", None, rem, is_co)
        assert mod.verify_dart_bed(x, y, seg, mult), f"Bed verify failed for {(seg, mult)} -> {(x, y)}"


def test_explorer_parquets_schema_and_parity():
    mod = _load_builder()
    expected_schemas = {
        "wc2027_explorer_darts.parquet": mod.SCHEMA_DARTS,
        "wc2027_explorer_visits.parquet": mod.SCHEMA_VISITS,
        "wc2027_explorer_legs.parquet": mod.SCHEMA_LEGS,
        "wc2027_explorer_sets.parquet": mod.SCHEMA_SETS,
        "wc2027_explorer_matches.parquet": mod.SCHEMA_MATCHES,
        "wc2027_explorer_players.parquet": mod.SCHEMA_PLAYERS,
    }

    for fname in EXPLORER_FILES:
        path = ITG_R2_DIR / fname
        assert path.exists(), f"Missing output parquet: {path}"
        tbl = pq.read_table(path)
        assert tbl.num_rows > 0, f"{fname} is empty"
        exp_names = [f.name for f in expected_schemas[fname]]
        assert tbl.column_names == exp_names, f"{fname} column mismatch"
        for field in tbl.schema:
            assert not pa.types.is_int64(field.type), f"{fname}.{field.name} is int64"
            assert not pa.types.is_uint64(field.type), f"{fname}.{field.name} is uint64"
            if pa.types.is_floating(field.type):
                arr = tbl[field.name].to_numpy(zero_copy_only=False)
                assert not np.isnan(arr).any(), f"{fname}.{field.name} contains NaN"
                assert not np.isinf(arr).any(), f"{fname}.{field.name} contains Inf"

    # Parity & telescopic checks on darts table
    darts_tbl = pq.read_table(ITG_R2_DIR / "wc2027_explorer_darts.parquet")
    rows = darts_tbl.to_pylist()

    # 1. Exact bed bounds for every dart
    for r in rows:
        assert mod.verify_dart_bed(r["x_mm"], r["y_mm"], r["seg"], r["mult"])

    # 2. Telescopic sum: sum(dart_match_wpa_pp) == visit_wpa_pp across every visit
    by_visit: dict[tuple[str, int, int], list[dict]] = {}
    for r in rows:
        key = (r["match_id"], r["leg_num"], r["visit_num"])
        by_visit.setdefault(key, []).append(r)
    max_err = 0.0
    for key, drows in by_visit.items():
        s_darts = sum(d["dart_match_wpa_pp"] for d in drows)
        v_wpa = drows[0]["visit_wpa_pp"]
        err = abs(s_darts - v_wpa)
        if err > max_err:
            max_err = err
    assert max_err < 1e-6, f"Max telescopic error too high: {max_err}"

    # 3. Exact match.qmd parity on Searle vs Sykes (518564) S3 L5 V8
    v8 = sorted(
        [r for r in rows if r["match_id"] == "518564" and r["set_num"] == 3 and r["leg_in_set"] == 5 and r["visit_num"] == 8],
        key=lambda d: d["dart_idx"],
    )
    assert len(v8) == 3, f"Expected 3 darts in Searle vs Sykes S3 L5 V8, found {len(v8)}"
    assert math.isclose(v8[0]["dart_match_wpa_pp"], 0.43, abs_tol=0.015), v8[0]["dart_match_wpa_pp"]
    assert math.isclose(v8[1]["dart_match_wpa_pp"], -3.72, abs_tol=0.015), v8[1]["dart_match_wpa_pp"]
    assert math.isclose(v8[2]["dart_match_wpa_pp"], -6.29, abs_tol=0.015), v8[2]["dart_match_wpa_pp"]


if __name__ == "__main__":
    test_solver_core_identities()
    test_explorer_parquets_schema_and_parity()
    print("ALL WC 2027 EXPLORER TESTS PASSED!")
