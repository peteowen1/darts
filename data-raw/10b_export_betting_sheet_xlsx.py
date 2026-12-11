"""
10b_export_betting_sheet_xlsx.py
Builds the formatted, formula-driven multi-sheet Excel workbook
`wc2027_betting_sheet.xlsx` from CSVs exported by `10_build_wc2027_betting_sheet.R`.

Strictly Personal Use Only (writes to gitignored data-raw/output/betting_sheet/).
"""

import sys
import os
import json
import pandas as pd
import openpyxl
from openpyxl.styles import Font, PatternFill, Alignment, Border, Side
from openpyxl.utils import get_column_letter
from openpyxl.formatting.rule import CellIsRule, DataBarRule


def style_header_row(ws, row_idx, n_cols, fill_hex="0F172A"):
    fill = PatternFill("solid", fgColor=fill_hex)
    font = Font(name="Calibri", size=10, bold=True, color="FFFFFF")
    align = Alignment(horizontal="center", vertical="center", wrap_text=True)
    thin = Side(style="thin", color="334155")
    border = Border(bottom=Side(style="medium", color="0284C7"), top=thin, left=thin, right=thin)
    ws.row_dimensions[row_idx].height = 28
    for c in range(1, n_cols + 1):
        cell = ws.cell(row=row_idx, column=c)
        cell.fill = fill
        cell.font = font
        cell.alignment = align
        cell.border = border


def auto_fit_columns(ws, min_w=9, max_w=34, header_row=1):
    for col in ws.columns:
        col_idx = col[0].column
        col_letter = get_column_letter(col_idx)
        max_len = 0
        for cell in col:
            if cell.row < header_row:
                continue
            val = cell.value
            if val is None:
                continue
            s = str(val)
            if s.startswith("="):
                s = "12345.67"
            max_len = max(max_len, len(s))
        ws.column_dimensions[col_letter].width = max(min_w, min(max_w, max_len + 3))


def write_df_to_sheet(ws, df, start_row=1, num_formats=None, zebra=True):
    num_formats = num_formats or {}
    cols = list(df.columns)
    for ci, cname in enumerate(cols, start=1):
        ws.cell(row=start_row, column=ci, value=cname)
    style_header_row(ws, start_row, len(cols))

    thin_b = Side(style="thin", color="E2E8F0")
    border = Border(bottom=thin_b, left=thin_b, right=thin_b)
    zebra_fill = PatternFill("solid", fgColor="F8FAFC")
    base_font = Font(name="Calibri", size=10, color="0F172A")

    for ri, row in enumerate(df.itertuples(index=False), start=start_row + 1):
        ws.row_dimensions[ri].height = 19
        for ci, val in enumerate(row, start=1):
            if pd.isna(val):
                val = None
            cell = ws.cell(row=ri, column=ci, value=val)
            cell.font = base_font
            cell.border = border
            if zebra and (ri % 2 == 1):
                cell.fill = zebra_fill
            cname = cols[ci - 1]
            if cname in num_formats:
                cell.number_format = num_formats[cname]
                cell.alignment = Alignment(horizontal="right", vertical="center")
            elif isinstance(val, (int, float)):
                cell.alignment = Alignment(horizontal="right", vertical="center")
            else:
                cell.alignment = Alignment(horizontal="left", vertical="center")


def build_workbook(out_dir):
    live_csv    = os.path.join(out_dir, "_tmp_live_board.csv")
    r1_csv      = os.path.join(out_dir, "_tmp_r1_props.csv")
    fut_csv     = os.path.join(out_dir, "_tmp_futures_card.csv")
    spec_csv    = os.path.join(out_dir, "_tmp_specials_card.csv")
    roi_csv     = os.path.join(out_dir, "_tmp_past_roi.csv")
    meta_json   = os.path.join(out_dir, "_tmp_meta.json")
    xlsx_path   = os.path.join(out_dir, "wc2027_betting_sheet.xlsx")

    live_df = pd.read_csv(live_csv)
    r1_df   = pd.read_csv(r1_csv)
    fut_df  = pd.read_csv(fut_csv)
    spec_df = pd.read_csv(spec_csv)
    roi_df  = pd.read_csv(roi_csv)
    with open(meta_json, "r", encoding="utf-8") as f:
        meta = json.load(f)

    wb = openpyxl.Workbook()

    # =========================================================================
    # SHEET 1: Live_Betfair_Board (with live Bankroll / Commission / Kelly formulas!)
    # =========================================================================
    ws1 = wb.active
    ws1.title = "Live_Betfair_Board"
    ws1.views.sheetView[0].showGridLines = True

    # Title banner & live interactive parameter cells
    ws1.merge_cells("A1:K1")
    t1 = ws1["A1"]
    t1.value = f"PDC World Championship 2027 — Live Betfair Exchange Betting Sheet (Model v6 | Updated {meta.get('updated_local', '')})"
    t1.font = Font(name="Calibri", size=13, bold=True, color="FFFFFF")
    t1.fill = PatternFill("solid", fgColor="0F172A")
    t1.alignment = Alignment(horizontal="left", vertical="center")
    ws1.row_dimensions[1].height = 28

    # Inputs Strip (Row 2-3)
    param_fill = PatternFill("solid", fgColor="EFF6FF")
    param_font_lbl = Font(name="Calibri", size=10, bold=True, color="1E3A8A")
    param_font_val = Font(name="Calibri", size=11, bold=True, color="0369A1")
    param_border = Border(
        top=Side(style="thin", color="93C5FD"), bottom=Side(style="thin", color="93C5FD"),
        left=Side(style="thin", color="93C5FD"), right=Side(style="thin", color="93C5FD")
    )

    params = [
        ("A2", "Bankroll (AUD)", "B2", 1000.0, "$#,##0"),
        ("C2", "BF Commission",  "D2", 0.02,   "0.0%"),
        ("E2", "Kelly Mult",     "F2", 0.25,   "0.00\"x\""),
        ("G2", "Max Stake %",    "H2", 0.05,   "0.0%"),
        ("I2", "Min Edge (pp)",  "J2", 3.0,    "0.0"),
    ]
    ws1.row_dimensions[2].height = 22
    for lbl_c, lbl_t, val_c, val_v, fmt in params:
        ws1[lbl_c] = lbl_t
        ws1[lbl_c].font = param_font_lbl
        ws1[lbl_c].fill = param_fill
        ws1[lbl_c].alignment = Alignment(horizontal="right", vertical="center")
        ws1[lbl_c].border = param_border

        ws1[val_c] = val_v
        ws1[val_c].font = param_font_val
        ws1[val_c].fill = PatternFill("solid", fgColor="FFFFFF")
        ws1[val_c].number_format = fmt
        ws1[val_c].alignment = Alignment(horizontal="center", vertical="center")
        ws1[val_c].border = param_border

    ws1.merge_cells("K2:U2")
    ws1["K2"] = "Edit blue input cells (B2, D2, F2, H2, J2) to recalculate live EV %, Kelly Stake ($), and Action flags! Personal Use Only."
    ws1["K2"].font = Font(name="Calibri", size=9, italic=True, color="475569")
    ws1["K2"].alignment = Alignment(horizontal="left", vertical="center")

    # Prepare live table columns (Row 4 header, Row 5+ data)
    headers_live = [
        "Category", "Market", "Event", "Selection", "Start_Local", "Quarter",
        "ITG_Rating", "Model_Prob", "Model_Fair", "BF_Back", "Back_Size",
        "BF_Lay", "Lay_Size", "BF_Fair_Prob", "Matched_AUD",
        "Best_Side", "Action_Odds", "Edge_pp", "Net_EV_Pct",
        "Kelly_Stake_AUD", "Flags", "Shrunk_Prob", "Shrunk_Edge_pp"
    ]
    hdr_row = 4
    for ci, h in enumerate(headers_live, start=1):
        ws1.cell(row=hdr_row, column=ci, value=h)
    style_header_row(ws1, hdr_row, len(headers_live))

    thin_b = Side(style="thin", color="E2E8F0")
    row_border = Border(bottom=thin_b, left=thin_b, right=thin_b)
    zebra_fill = PatternFill("solid", fgColor="F8FAFC")
    base_font = Font(name="Calibri", size=10, color="0F172A")

    for idx, r in enumerate(live_df.itertuples(index=False), start=hdr_row + 1):
        ws1.row_dimensions[idx].height = 19
        vals = [
            r.category, r.market, r.event, r.selection, r.start_local, r.quarter,
            None if pd.isna(r.itg_rating) else float(r.itg_rating),
            None if pd.isna(r.model_prob) else float(r.model_prob),
            None if pd.isna(r.model_fair_odds) else float(r.model_fair_odds),
            None if pd.isna(r.back_price) else float(r.back_price),
            None if pd.isna(r.back_size) else float(r.back_size),
            None if pd.isna(r.lay_price) else float(r.lay_price),
            None if pd.isna(r.lay_size) else float(r.lay_size),
            None if pd.isna(r.bf_fair_p) else float(r.bf_fair_p),
            None if pd.isna(r.total_matched) else float(r.total_matched),
        ]
        for ci, v in enumerate(vals, start=1):
            ws1.cell(row=idx, column=ci, value=v)

        # Dynamic Excel & Google Sheets-safe formulas for columns P..T (16..20)!
        # Note: AND()/OR() do NOT short-circuit division in Excel/Sheets, so every reciprocal uses IFERROR/IF!
        f_back_ev   = f"IFERROR(IF(AND(ISNUMBER(H{idx}),ISNUMBER(J{idx}),J{idx}>1.01),H{idx}*(J{idx}-1)*(1-$D$2)-(1-H{idx}),-9),-9)"
        f_lay_ev    = f"IFERROR(IF(AND(ISNUMBER(H{idx}),ISNUMBER(L{idx}),L{idx}>1.01,L{idx}<=100),((1-H{idx})*(1-$D$2)-H{idx}*(L{idx}-1))/(L{idx}-1),-9),-9)"
        f_back_edge = f"IFERROR(IF(AND(ISNUMBER(H{idx}),ISNUMBER(J{idx}),J{idx}>1.01),100*(H{idx}-1/J{idx}),-999),-999)"
        f_lay_edge  = f"IFERROR(IF(AND(ISNUMBER(H{idx}),ISNUMBER(L{idx}),L{idx}>1.01,L{idx}<=100),100*(1/L{idx}-H{idx}),-999),-999)"

        # Col P (16): Best_Side
        ws1.cell(row=idx, column=16, value=f'=IF(NOT(ISNUMBER(H{idx})),"INFO",IF(AND({f_back_ev}>0,{f_back_ev}>={f_lay_ev},{f_back_edge}>=$J$2),"BACK",IF(AND({f_lay_ev}>0,{f_lay_ev}>{f_back_ev},{f_lay_edge}>=$J$2),"LAY","PASS")))')
        # Col Q (17): Action_Odds
        ws1.cell(row=idx, column=17, value=f'=IF(P{idx}="BACK",J{idx},IF(P{idx}="LAY",L{idx},""))')
        # Col R (18): Edge_pp (always shows best raw edge even if PASS, zero #DIV/0!)
        ws1.cell(row=idx, column=18, value=f'=IF(NOT(ISNUMBER(H{idx})),"",IF(MAX({f_back_edge},{f_lay_edge})<-500,"",MAX({f_back_edge},{f_lay_edge})))')
        # Col S (19): Net_EV_Pct (best of Back EV or Lay EV)
        ws1.cell(row=idx, column=19, value=f'=IF(NOT(ISNUMBER(H{idx})),"",IF(MAX({f_back_ev},{f_lay_ev})<-5,"",MAX({f_back_ev},{f_lay_ev})))')
        # Col T (20): Kelly_Stake_AUD (risk amount: Back stake or Lay liability, capped at MaxStakePct * Bankroll)
        f_k_back = f"IFERROR(MIN($H$2,$F$2*MAX(0,(H{idx}*((J{idx}-1)*(1-$D$2)+1)-1)/((J{idx}-1)*(1-$D$2))))*$B$2,0)"
        f_k_lay  = f"IFERROR(MIN($H$2,$F$2*MAX(0,((1-H{idx})*(1-$D$2)-H{idx}*(L{idx}-1))/(1-$D$2)))*$B$2,0)"
        ws1.cell(row=idx, column=20, value=f'=IF(P{idx}="BACK",{f_k_back},IF(P{idx}="LAY",{f_k_lay},0))')
        # Col U (21): Flags, Col V (22): Shrunk_Prob, Col W (23): Shrunk_Edge_pp
        ws1.cell(row=idx, column=21, value="" if pd.isna(r.flags) else str(r.flags))
        sp_val = getattr(r, "shrunk_prob", None)
        se_val = getattr(r, "shrunk_edge_pp", None)
        ws1.cell(row=idx, column=22, value=None if (sp_val is None or pd.isna(sp_val)) else float(sp_val))
        ws1.cell(row=idx, column=23, value=None if (se_val is None or pd.isna(se_val)) else float(se_val))

        fmts = {
            7: "0.0", 8: "0.0%", 9: "0.00", 10: "0.00", 11: "$#,##0",
            12: "0.00", 13: "$#,##0", 14: "0.0%", 15: "$#,##0",
            17: "0.00", 18: "+0.0;-0.0;0.0", 19: "+0.0%;-0.0%;0.0%", 20: "$#,##0.00",
            22: "0.0%", 23: "+0.0;-0.0;0.0"
        }
        for ci in range(1, len(headers_live) + 1):
            cell = ws1.cell(row=idx, column=ci)
            cell.font = base_font
            cell.border = row_border
            if idx % 2 == 1:
                cell.fill = zebra_fill
            if ci in fmts:
                cell.number_format = fmts[ci]
                cell.alignment = Alignment(horizontal="right", vertical="center")
            elif ci in (1, 6, 16):
                cell.alignment = Alignment(horizontal="center", vertical="center")
            else:
                cell.alignment = Alignment(horizontal="left", vertical="center")

    last_r1 = hdr_row + len(live_df)
    ws1.auto_filter.ref = f"A{hdr_row}:W{last_r1}"
    ws1.freeze_panes = f"E{hdr_row + 1}"

    # Conditional formatting on Best_Side, Edge_pp, Net_EV_Pct
    green_fill = PatternFill("solid", fgColor="DCFCE7")
    green_font = Font(color="166534", bold=True)
    blue_fill  = PatternFill("solid", fgColor="DBEAFE")
    blue_font  = Font(color="1E40AF", bold=True)
    red_fill   = PatternFill("solid", fgColor="FEE2E2")
    red_font   = Font(color="991B1B")

    ws1.conditional_formatting.add(f"P5:P{last_r1}", CellIsRule(operator="equal", formula=['"BACK"'], fill=green_fill, font=green_font))
    ws1.conditional_formatting.add(f"P5:P{last_r1}", CellIsRule(operator="equal", formula=['"LAY"'],  fill=blue_fill,  font=blue_font))
    ws1.conditional_formatting.add(f"R5:R{last_r1}", CellIsRule(operator="greaterThanOrEqual", formula=["3"], fill=green_fill, font=green_font))
    ws1.conditional_formatting.add(f"S5:S{last_r1}", CellIsRule(operator="greaterThan", formula=["0.02"], fill=green_fill, font=green_font))
    ws1.conditional_formatting.add(f"S5:S{last_r1}", CellIsRule(operator="lessThan", formula=["-0.05"], fill=red_fill, font=red_font))
    auto_fit_columns(ws1, min_w=9, max_w=32, header_row=hdr_row)
    ws1.column_dimensions["C"].width = 30
    ws1.column_dimensions["D"].width = 24
    ws1.column_dimensions["U"].width = 24

    # =========================================================================
    # SHEET 2: Past_OOS_ROI_Cuts (Strictly Out-of-Sample Model v6 Backtest Cuts)
    # =========================================================================
    ws2 = wb.create_sheet("Past_OOS_ROI_Cuts")
    ws2.merge_cells("A1:Q1")
    ws2["A1"] = "Model v6 Strictly Out-of-Sample Betfair Exchange ROI & Calibration Cuts (2021-2026 | Net 2% Commission | Personal Use Only)"
    ws2["A1"].font = Font(name="Calibri", size=12, bold=True, color="FFFFFF")
    ws2["A1"].fill = PatternFill("solid", fgColor="0F172A")
    ws2["A1"].alignment = Alignment(horizontal="left", vertical="center")
    ws2.row_dimensions[1].height = 26

    roi_cols_map = {
        "market": "Market", "era_scope": "Era", "cut_group": "Cut_Group", "slice": "Slice",
        "n_matches": "Matches", "edge_thr_pp": "Min_Edge_pp",
        "mod_ll": "Mod_LL", "mkt_ll": "Mkt_LL", "dll": "dLL", "corr": "Corr",
        "bets": "Bets", "win_pct": "Win_Pct", "avg_odds": "Avg_Odds",
        "profit_u": "Profit_u", "flat_roi_pct": "Flat_ROI_Pct", "p_val": "p_val",
        "qkelly_mult": "QKelly_Mult",
        "cap8_bets": "Cap8_Bets", "cap8_profit_u": "Cap8_Profit_u", "cap8_roi_pct": "Cap8_ROI_Pct",
        "cap8_p_val": "Cap8_p_val", "notes": "Notes"
    }
    roi_disp = roi_df[[c for c in roi_cols_map.keys() if c in roi_df.columns]].rename(columns=roi_cols_map)
    roi_fmts = {
        "Matches": "#,##0", "Min_Edge_pp": "0.0", "Mod_LL": "0.0000", "Mkt_LL": "0.0000",
        "dLL": "+0.0000;-0.0000;0.0000", "Corr": "0.000", "Bets": "#,##0", "Win_Pct": "0.0\"%\"",
        "Avg_Odds": "0.00", "Profit_u": "+#,##0.0;-#,##0.0;0.0", "Flat_ROI_Pct": "+0.0\"%\";-0.0\"%\";0.0\"%\"",
        "p_val": "0.000", "QKelly_Mult": "0.00\"x\"", "Cap8_Bets": "#,##0",
        "Cap8_Profit_u": "+#,##0.0;-#,##0.0;0.0", "Cap8_ROI_Pct": "+0.0\"%\";-0.0\"%\";0.0\"%\"",
        "Cap8_p_val": "0.000"
    }
    write_df_to_sheet(ws2, roi_disp, start_row=3, num_formats=roi_fmts)
    last_r2 = 3 + len(roi_disp)
    ws2.auto_filter.ref = f"A3:{get_column_letter(len(roi_disp.columns))}{last_r2}"
    ws2.freeze_panes = "E4"

    # Highlight positive ROI / negative dLL
    ws2.conditional_formatting.add(f"I4:I{last_r2}", CellIsRule(operator="lessThan", formula=["0"], fill=green_fill, font=green_font))
    ws2.conditional_formatting.add(f"O4:O{last_r2}", CellIsRule(operator="greaterThan", formula=["0"], fill=green_fill, font=green_font))
    ws2.conditional_formatting.add(f"O4:O{last_r2}", CellIsRule(operator="lessThan", formula=["0"], fill=red_fill, font=red_font))
    ws2.conditional_formatting.add(f"T4:T{last_r2}", CellIsRule(operator="greaterThan", formula=["0"], fill=green_fill, font=green_font))
    ws2.conditional_formatting.add(f"T4:T{last_r2}", CellIsRule(operator="lessThan", formula=["0"], fill=red_fill, font=red_font))
    auto_fit_columns(ws2, min_w=9, max_w=32, header_row=3)

    # =========================================================================
    # SHEET 3: R1_Matches_Props_Card (All 64 R1 Matches + Exact Prop Fair Odds)
    # =========================================================================
    ws3 = wb.create_sheet("R1_Matches_Props_Card")
    ws3.merge_cells("A1:R1")
    ws3["A1"] = "WC 2027 Round 1 Complete Model v6 Fair Price Card (Match Odds, Set Handicaps, Most 180s, Over 3.5 Sets, Correct Score & 170 CO)"
    ws3["A1"].font = Font(name="Calibri", size=12, bold=True, color="FFFFFF")
    ws3["A1"].fill = PatternFill("solid", fgColor="0F172A")
    ws3["A1"].alignment = Alignment(horizontal="left", vertical="center")
    ws3.row_dimensions[1].height = 26

    r1_fmts = {
        "P1_Rating": "0.0", "P2_Rating": "0.0", "P1_Mod_Prob": "0.0%", "P1_Fair": "0.00", "P2_Fair": "0.00",
        "P1_BF_Back": "0.00", "P2_BF_Back": "0.00", "Best_MO_Edge_pp": "+0.0;-0.0;0.0",
        "P1_M15_Fair": "0.00", "P2_P15_Fair": "0.00", "Over35_Fair": "0.00", "Decider_Fair": "0.00",
        "Exp_180s": "0.00", "M180_P1_Fair": "0.00", "M180_P2_Fair": "0.00", "M180_Tie_Fair": "0.00",
        "Tot180_O45_Fair": "0.00", "Tot180_O55_Fair": "0.00", "Tot180_O65_Fair": "0.00",
        "Tot180_O75_Fair": "0.00", "Tot180_O85_Fair": "0.00", "Tot180_O95_Fair": "0.00",
        "HCO_O1205_Fair": "0.00", "CO170_Fair": "0.0", "Title_Lev_pp": "0.00"
    }
    write_df_to_sheet(ws3, r1_df, start_row=3, num_formats=r1_fmts)
    last_r3 = 3 + len(r1_df)
    ws3.auto_filter.ref = f"A3:{get_column_letter(len(r1_df.columns))}{last_r3}"
    ws3.freeze_panes = "E4"
    auto_fit_columns(ws3, min_w=9, max_w=28, header_row=3)

    # =========================================================================
    # SHEET 4: Futures_Specials_Card (All 128 Players + Quarters & Specials)
    # =========================================================================
    ws4 = wb.create_sheet("Futures_Specials_Card")
    ws4.merge_cells("A1:O1")
    ws4["A1"] = "WC 2027 Futures & Specials Fair Price Card — Outright Winner, To Reach Final, Quarter Winner (SF), QF, L16 & Tournament Specials"
    ws4["A1"].font = Font(name="Calibri", size=12, bold=True, color="FFFFFF")
    ws4["A1"].fill = PatternFill("solid", fgColor="0F172A")
    ws4["A1"].alignment = Alignment(horizontal="left", vertical="center")
    ws4.row_dimensions[1].height = 26

    # Specials mini-table at top (rows 3..end of spec_df)
    spec_fmts = {"Model_Prob": "0.0%", "Model_Fair_Odds": "0.00", "BF_Back": "0.00", "Edge_pp": "+0.0;-0.0;0.0"}
    write_df_to_sheet(ws4, spec_df, start_row=3, num_formats=spec_fmts)

    fut_start = 3 + len(spec_df) + 2
    fut_fmts = {
        "ITG_Rating": "0.0", "P_Winner": "0.00%", "Fair_Winner": "0.0",
        "BF_Back": "0.0", "BF_Lay": "0.0", "Edge_pp": "+0.00;-0.00;0.00",
        "P_Final": "0.0%", "Fair_Final": "0.0",
        "P_Qtr_Win": "0.0%", "Fair_Qtr_Win": "0.0",
        "P_QF": "0.0%", "Fair_QF": "0.0",
        "P_L16": "0.0%", "Path_Diff_QF": "0.0"
    }
    write_df_to_sheet(ws4, fut_df, start_row=fut_start, num_formats=fut_fmts)
    last_r4 = fut_start + len(fut_df)
    ws4.auto_filter.ref = f"A{fut_start}:{get_column_letter(len(fut_df.columns))}{last_r4}"
    ws4.freeze_panes = f"D{fut_start + 1}"
    auto_fit_columns(ws4, min_w=9, max_w=28, header_row=fut_start)

    # =========================================================================
    # SHEET 5: Bet_Log_Tracker (Personal WC 2027 P&L + CLV Ledger)
    # =========================================================================
    ws5 = wb.create_sheet("Bet_Log_Tracker")
    ws5.merge_cells("A1:N1")
    ws5["A1"] = "Personal WC 2027 Bet Log & CLV Tracker (Net of 2% Betfair Commission)"
    ws5["A1"].font = Font(name="Calibri", size=12, bold=True, color="FFFFFF")
    ws5["A1"].fill = PatternFill("solid", fgColor="0F172A")
    ws5["A1"].alignment = Alignment(horizontal="left", vertical="center")
    ws5.row_dimensions[1].height = 26

    # Summary KPIs on Row 2
    ws5["A2"] = "Total Bets:"
    ws5["B2"] = '=COUNTA(D5:D204)'
    ws5["C2"] = "Total Staked:"
    ws5["D2"] = '=SUM(I5:I204)'
    ws5["D2"].number_format = "$#,##0.00"
    ws5["E2"] = "Net P&L:"
    ws5["F2"] = '=SUM(M5:M204)'
    ws5["F2"].number_format = "+$#,##0.00;-$#,##0.00;$0.00"
    ws5["G2"] = "Realized ROI:"
    ws5["H2"] = '=IF(D2>0, F2/D2, 0)'
    ws5["H2"].number_format = "+0.0%;-0.0%;0.0%"
    ws5["I2"] = "Expected Profit:"
    ws5["J2"] = '=SUM(N5:N204)'
    ws5["J2"].number_format = "+$#,##0.00;-$#,##0.00;$0.00"
    for c in range(1, 11):
        ws5.cell(row=2, column=c).font = Font(name="Calibri", size=10, bold=(c % 2 == 1))
        ws5.cell(row=2, column=c).fill = PatternFill("solid", fgColor="F1F5F9")

    log_headers = [
        "Date", "Market", "Event", "Selection", "Side (BACK/LAY)", "Model_Prob",
        "Taken_Odds", "Closing_Odds", "Risk_Stake_AUD", "Comm_Rate",
        "Result (W/L/V)", "CLV_pp", "Net_PnL_AUD", "Expected_PnL_AUD"
    ]
    for ci, h in enumerate(log_headers, start=1):
        ws5.cell(row=4, column=ci, value=h)
    style_header_row(ws5, 4, len(log_headers))

    for ri in range(5, 105):
        ws5.row_dimensions[ri].height = 19
        ws5.cell(row=ri, column=10, value=0.02).number_format = "0.0%"
        ws5.cell(row=ri, column=6).number_format = "0.0%"
        ws5.cell(row=ri, column=7).number_format = "0.00"
        ws5.cell(row=ri, column=8).number_format = "0.00"
        ws5.cell(row=ri, column=9).number_format = "$#,##0.00"
        # CLV_pp = 100 * (1/Closing - 1/Taken) for BACK, opposite for LAY
        ws5.cell(row=ri, column=12, value=f'=IF(AND(ISNUMBER(G{ri}),ISNUMBER(H{ri})), IF(E{ri}="LAY", 100*(1/G{ri}-1/H{ri}), 100*(1/H{ri}-1/G{ri})), "")')
        ws5.cell(row=ri, column=12).number_format = "+0.0;-0.0;0.0"
        # Net_PnL_AUD (Risk_Stake_AUD is Back stake for BACK, Liability for LAY)
        ws5.cell(row=ri, column=13, value=f'=IF(K{ri}="","",IF(K{ri}="V",0,IF(E{ri}="LAY",IF(K{ri}="W", I{ri}/(G{ri}-1)*(1-J{ri}), -I{ri}), IF(K{ri}="W", I{ri}*(G{ri}-1)*(1-J{ri}), -I{ri}))))')
        ws5.cell(row=ri, column=13).number_format = "+$#,##0.00;-$#,##0.00;$0.00"
        # Expected_PnL_AUD
        ws5.cell(row=ri, column=14, value=f'=IF(AND(ISNUMBER(F{ri}),ISNUMBER(G{ri}),ISNUMBER(I{ri})), IF(E{ri}="LAY", I{ri}*(((1-F{ri})*(1-J{ri})-F{ri}*(G{ri}-1))/(G{ri}-1)), I{ri}*(F{ri}*(G{ri}-1)*(1-J{ri})-(1-F{ri}))), "")')
        ws5.cell(row=ri, column=14).number_format = "+$#,##0.00;-$#,##0.00;$0.00"

    ws5.freeze_panes = "E5"
    auto_fit_columns(ws5, min_w=11, max_w=26, header_row=4)

    wb.save(xlsx_path)
    print(f"Saved Excel workbook: {xlsx_path}")


if __name__ == "__main__":
    build_workbook(sys.argv[1])
