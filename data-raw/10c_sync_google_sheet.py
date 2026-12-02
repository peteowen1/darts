"""
10c_sync_google_sheet.py
Generates a safe, non-destructive `gsheets mutate batch` JSON payload directly
from `wc2027_betting_sheet.xlsx` so Pete's persistent Google Sheet can be
updated in place without touching `Bet_Log_Tracker` or his custom blue input
cells (`Live_Betfair_Board!B2:J2`) or live formulas (`Live_Betfair_Board!P5:T260`).

Usage:
  python data-raw/10c_sync_google_sheet.py <xlsx_path> <ops_json_out>
  gsheets mutate batch <SPREADSHEET_ID> -f <ops_json_out>
"""

import sys
import json
import openpyxl


def clean(v):
    if v is None:
        return ""
    if isinstance(v, bool):
        return v
    if isinstance(v, (int, float)):
        return v
    return str(v)


def read_rect(ws, r1, r2, c1, c2):
    out = []
    for r in range(r1, r2 + 1):
        out.append([clean(ws.cell(r, c).value) for c in range(c1, c2 + 1)])
    return out


def build_batch_ops(xlsx_path, ops_out):
    wb = openpyxl.load_workbook(xlsx_path, data_only=False)
    ops = []

    # 1. Live_Betfair_Board: A1 banner, A5:O260 data, U4:W260 flags + shrunk probs
    #    (PRESERVES B2:J2 user inputs AND P5:T260 live formulas!)
    ws1 = wb["Live_Betfair_Board"]
    max_r1 = max(260, ws1.max_row)
    ops.append({"op": "write", "range": "Live_Betfair_Board!A1", "data": [[clean(ws1["A1"].value)]]})
    ops.append({"op": "write", "range": "Live_Betfair_Board!U4:W4", "data": read_rect(ws1, 4, 4, 21, 23)})
    ops.append({"op": "write", "range": "Live_Betfair_Board!A5", "data": read_rect(ws1, 5, max_r1, 1, 15)})
    ops.append({"op": "write", "range": "Live_Betfair_Board!U5", "data": read_rect(ws1, 5, max_r1, 21, 23)})

    # 2. R1_Matches_Props_Card (full table from row 3 down)
    ws3 = wb["R1_Matches_Props_Card"]
    ops.append({"op": "write", "range": "R1_Matches_Props_Card!A3", "data": read_rect(ws3, 3, ws3.max_row, 1, ws3.max_column)})

    # 3. Futures_Specials_Card (full sheet from row 3 down)
    ws4 = wb["Futures_Specials_Card"]
    ops.append({"op": "write", "range": "Futures_Specials_Card!A3", "data": read_rect(ws4, 3, ws4.max_row, 1, ws4.max_column)})

    # 4. Past_OOS_ROI_Cuts (full table from row 3 down)
    ws2 = wb["Past_OOS_ROI_Cuts"]
    ops.append({"op": "write", "range": "Past_OOS_ROI_Cuts!A3", "data": read_rect(ws2, 3, ws2.max_row, 1, ws2.max_column)})

    # NOTE: Bet_Log_Tracker is intentionally NEVER included in ops!
    with open(ops_out, "w", encoding="utf-8") as f:
        json.dump(ops, f)
    print(f"Wrote {len(ops)} non-destructive batch ops -> {ops_out} (Bet_Log_Tracker untouched)")


if __name__ == "__main__":
    build_batch_ops(sys.argv[1], sys.argv[2])
