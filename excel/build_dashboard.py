"""Build the pricing dashboard workbook from the R outputs (output/tables/*.csv).

Sheets: Dashboard | Calculator | Risk_Groups | Matrix | Calibration | Model_Comparison |
        Rel_Frequency | Rel_Severity | Assumptions
The Calculator re-implements the fitted GLMs with live formulas, so anyone can rate a policy
in Excel and see frequency x severity x large-loss load. Run from the project root.
"""
import pandas as pd
from openpyxl import Workbook
from openpyxl.styles import Font, PatternFill, Alignment, Border, Side
from openpyxl.chart import BarChart, LineChart, Reference, Series
from openpyxl.worksheet.datavalidation import DataValidation
from openpyxl.formatting.rule import ColorScaleRule
from openpyxl.utils import get_column_letter as L

T = "output/tables/"
rd = lambda f: pd.read_csv(T + f)
F = "Arial"
f_norm, f_b = Font(name=F, size=10), Font(name=F, size=10, bold=True)
f_title = Font(name=F, size=16, bold=True, color="1F3864")
f_sub = Font(name=F, size=10, italic=True, color="595959")
f_hdr = Font(name=F, size=10, bold=True, color="FFFFFF")
f_in = Font(name=F, size=10, color="0000FF")          # hard-coded input / model parameter
f_link = Font(name=F, size=10, color="008000")        # cross-sheet link
fill_hdr = PatternFill("solid", fgColor="1F3864")
fill_in = PatternFill("solid", fgColor="FFF2CC")
fill_kpi = PatternFill("solid", fgColor="EAF1FB")
thin = Side(style="thin", color="BFBFBF"); box = Border(left=thin, right=thin, top=thin, bottom=thin)

wb = Workbook()
ws_dash = wb.active; ws_dash.title = "Dashboard"
ws_calc = wb.create_sheet("Calculator")
ws_rg = wb.create_sheet("Risk_Groups")
ws_mx = wb.create_sheet("Matrix")
ws_pf = wb.create_sheet("Profiles")
ws_cal = wb.create_sheet("Calibration")
ws_mc = wb.create_sheet("Model_Comparison")
ws_rf = wb.create_sheet("Rel_Frequency")
ws_rs = wb.create_sheet("Rel_Severity")
ws_as = wb.create_sheet("Assumptions")
for ws in wb: ws.sheet_view.showGridLines = False


def header(ws, row, col, names, widths=None):
    for j, n in enumerate(names):
        c = ws.cell(row=row, column=col + j, value=n)
        c.font, c.fill, c.border = f_hdr, fill_hdr, box
        c.alignment = Alignment(horizontal="center", vertical="center", wrap_text=True)
    ws.row_dimensions[row].height = 30


def put(ws, row, col, v, fmt=None, font=None, fill=None, border=True):
    c = ws.cell(row=row, column=col, value=v)
    c.font = font or f_norm
    if fmt: c.number_format = fmt
    if fill: c.fill = fill
    if border: c.border = box
    return c


def widths(ws, w):
    for i, x in enumerate(w, 1): ws.column_dimensions[L(i)].width = x


def style_chart(ch, title, xt=None, yt=None, w=15.5, h=7.5):
    ch.title = title; ch.title.overlay = False
    ch.roundedCorners = False; ch.width, ch.height = w, h
    if ch.legend is not None: ch.legend.overlay = False; ch.legend.position = "b"
    if xt: ch.x_axis.title = xt
    if yt: ch.y_axis.title = yt
    ch.x_axis.delete = False; ch.y_axis.delete = False


# ------------------------------------------------------------------ parameters (from R)
par = rd("08_model_parameters.csv").set_index("Parameter")["Value"]
P_ = lambda k: float(par[k])

# ------------------------------------------------------------------ Rel_Frequency / Rel_Severity
def rel_sheet(ws, df, title, note):
    ws["A1"] = title; ws["A1"].font = f_title
    ws["A2"] = note; ws["A2"].font = f_sub
    header(ws, 3, 1, ["Variable", "Level", "Key", "Relativity", "Lower 95%", "Upper 95%", "Training exposure (yrs)"])
    blocks = {}; r = 4
    for v, g in df.groupby("Variable", sort=False):
        blocks[v] = (r, r + len(g) - 1)
        for _, x in g.iterrows():
            put(ws, r, 1, x.Variable); put(ws, r, 2, str(x.Level))
            put(ws, r, 3, f'=A{r}&"|"&B{r}')
            put(ws, r, 4, float(x.Relativity), "0.000", f_in)
            put(ws, r, 5, float(x.Lower95), "0.000", f_in); put(ws, r, 6, float(x.Upper95), "0.000", f_in)
            put(ws, r, 7, float(x.Train_exposure), "#,##0", f_in); r += 1
    widths(ws, [16, 30, 40, 12, 12, 12, 20]); ws.freeze_panes = "A4"
    return blocks, r - 1

rf = rd("03_frequency_relativities.csv"); rs = rd("04_severity_relativities.csv")
blk_f, last_f = rel_sheet(ws_rf, rf, "Frequency relativities (negative binomial GLM)",
                          "exp(coefficient); base level = 1.000. Blue = fitted model output from R (output/tables/03_frequency_relativities.csv)")
blk_s, last_s = rel_sheet(ws_rs, rs, "Severity relativities (Gamma GLM on claims capped at EUR 100k)",
                          "Only variables retained by cross-validated selection appear; all others are treated as 1.000 in the Calculator. Wide intervals: severity is hard to predict.")

# ------------------------------------------------------------------ Calculator
ws = ws_calc
ws["A1"] = "Policy rating calculator"; ws["A1"].font = f_title
ws["A2"] = "Reproduces the fitted GLMs with live formulas. Change the yellow cells; everything else recalculates."; ws["A2"].font = f_sub
ws["A3"] = "Legend: yellow fill + blue text = input you can edit; blue text = fitted model parameter; green = link to another sheet; black = formula."; ws["A3"].font = f_sub
header(ws, 5, 1, ["Rating variable", "Selected level", "Frequency relativity", "Severity relativity"])
default = {"DrivAgeBand": "41-50", "VehAgeBand": "6-10", "BMBand": "50 (max bonus)", "VehPowerF": "6",
           "VehBrand": "B12", "VehGas": "Regular", "Area": "C", "Region": "Centre"}
labels = {"DrivAgeBand": "Driver age band", "VehAgeBand": "Vehicle age band (years)", "BMBand": "Bonus-malus band",
          "VehPowerF": "Vehicle power", "VehBrand": "Vehicle brand", "VehGas": "Fuel", "Area": "Area (density band, A rural - F urban)", "Region": "Region"}
for i, v in enumerate(default):
    r = 6 + i
    put(ws, r, 1, labels[v], font=f_b)
    put(ws, r, 2, default[v], font=f_in, fill=fill_in)
    a, b = blk_f[v]
    dv = DataValidation(type="list", formula1=f"=Rel_Frequency!$B${a}:$B${b}", allow_blank=False); ws.add_data_validation(dv); dv.add(f"B{r}")
    put(ws, r, 3, f'=IFERROR(INDEX(Rel_Frequency!$D$4:$D${last_f},MATCH("{v}|"&B{r},Rel_Frequency!$C$4:$C${last_f},0)),1)', "0.000", f_link)
    put(ws, r, 4, f'=IFERROR(INDEX(Rel_Severity!$D$4:$D${last_s},MATCH("{v}|"&B{r},Rel_Severity!$C$4:$C${last_s},0)),1)', "0.000", f_link)
r0 = 6 + len(default)           # first row after the selectors = 14
put(ws, r0, 1, "Product of relativities", font=f_b); put(ws, r0, 2, "")
put(ws, r0, 3, f"=PRODUCT(C6:C{r0-1})", "0.000", f_b); put(ws, r0, 4, f"=PRODUCT(D6:D{r0-1})", "0.000", f_b)

ws.cell(row=r0 + 2, column=1, value="Model parameters (fitted in R)").font = f_b
header(ws, r0 + 3, 1, ["Parameter", "Value", "Meaning"])
prm = [("Base claim frequency (claims per policy-year)", f"=EXP({P_('freq_intercept')})", "0.0000", "exp(intercept) of the negative binomial GLM, i.e. the base-level risk"),
       ("NB size parameter theta", P_("freq_theta"), "0.000", "Var(claims) = mu + mu^2/theta; used for claim-count probabilities"),
       ("Base capped claim severity (EUR)", f"=EXP({P_('sev_intercept')})", "#,##0", "exp(intercept) of the Gamma GLM; claims capped at EUR 100,000"),
       ("Large-loss load (central)", P_("large_loss_load"), "0.000", "Cost above the cap / capped cost, estimated on train+validation (see Assumptions)"),
       ("Large-loss load (low, 2.5% bootstrap)", P_("large_loss_load_lo95"), "0.000", "Sampling uncertainty of the load: it rests on very few claims"),
       ("Large-loss load (high, 97.5% bootstrap)", P_("large_loss_load_hi95"), "0.000", ""),
       ("Policy exposure (years)", 1, "0.00", "INPUT: 1 = full year; e.g. 0.25 = three months")]
pr = {}
for i, (n, v, fmt, m) in enumerate(prm):
    r = r0 + 4 + i; pr[n.split(" (")[0] if "load" not in n else n] = r
    put(ws, r, 1, n); isinput = n.startswith("Policy exposure")
    put(ws, r, 2, v, fmt, f_in, fill_in if isinput else None); put(ws, r, 3, m, font=f_sub)
R_BASEF, R_THETA, R_BASES, R_LL, R_LLLO, R_LLHI, R_EXP = [r0 + 4 + i for i in range(7)]

ro = R_EXP + 2
ws.cell(row=ro, column=1, value="Result").font = f_b
header(ws, ro + 1, 1, ["Quantity", "Value", "How it is calculated"])
res = [("Expected claims per policy-year", f"=B{R_BASEF}*C{r0}", "0.0000", "Base frequency x product of frequency relativities"),
       ("Expected claims over the policy period", f"=B{ro+2}*B{R_EXP}", "0.0000", "Frequency x exposure (this is the offset in the GLM)"),
       ("Expected severity, capped (EUR per claim)", f"=B{R_BASES}*D{r0}", "#,##0", "Base severity x product of severity relativities"),
       ("Expected severity incl. large-loss load (EUR)", f"=B{ro+4}*(1+B{R_LL})", "#,##0", "Capped severity x (1 + load)"),
       ("PURE PREMIUM: expected annual claim cost (EUR)", f"=B{ro+2}*B{ro+5}", "#,##0.00", "Frequency x severity incl. load, per policy-year"),
       ("Expected claim cost over the policy period (EUR)", f"=B{ro+6}*B{R_EXP}", "#,##0.00", "Pure premium x exposure"),
       ("   with low large-loss load (EUR / year)", f"=B{ro+2}*B{ro+4}*(1+B{R_LLLO})", "#,##0.00", "Sensitivity to the large-loss load"),
       ("   with high large-loss load (EUR / year)", f"=B{ro+2}*B{ro+4}*(1+B{R_LLHI})", "#,##0.00", "Sensitivity to the large-loss load"),
       ("P(no claim in the period)", f"=(B{R_THETA}/(B{R_THETA}+B{ro+3}))^B{R_THETA}", "0.0%", "Negative binomial probability of zero claims"),
       ("P(exactly one claim)", f"=B{R_THETA}*(B{ro+3}/(B{R_THETA}+B{ro+3}))*B{ro+10}", "0.0%", "Negative binomial probability of one claim"),
       ("P(two or more claims)", f"=1-B{ro+10}-B{ro+11}", "0.0%", "1 - P(0) - P(1)")]
for i, (n, fml, fmt, m) in enumerate(res):
    r = ro + 2 + i
    put(ws, r, 1, n, font=f_b if "PURE" in n else f_norm); put(ws, r, 2, fml, fmt, f_b if "PURE" in n else f_norm); put(ws, r, 3, m, font=f_sub)
R_PP = ro + 6
for r in (R_PP,): ws.cell(row=r, column=2).fill = fill_kpi

# cross-check to the R implementation (profile C of 05_example_profiles.csv)
prof = rd("05_example_profiles.csv"); pc = prof[prof.Profile.str.startswith("C.")].iloc[0]
rc = ro + 2 + len(res) + 1
ws.cell(row=rc, column=1, value="Cross-check against the R implementation").font = f_b
put(ws, rc + 1, 1, "R result for the default selection (example profile C, EUR / year)"); put(ws, rc + 1, 2, float(pc.Pure_premium), "#,##0.00", f_in)
put(ws, rc + 1, 3, "From output/tables/05_example_profiles.csv; valid only while the selectors above are at their defaults", font=f_sub)
put(ws, rc + 2, 1, "Difference (Excel - R)"); put(ws, rc + 2, 2, f"=B{R_PP}-B{rc+1}", "#,##0.0000")
widths(ws, [52, 22, 22, 22]); ws.column_dimensions["C"].width = 70
# profile C is vehicle age 7 -> band "6-10"; defaults above match it exactly

# ------------------------------------------------------------------ Risk_Groups
ws = ws_rg
ws["A1"] = "Risk groups: observed vs model-expected, all policies"; ws["A1"].font = f_title
ws["A2"] = "Descriptive view over the full portfolio. Hold-out performance is on the Calibration sheet. Pure premium in EUR per policy-year."; ws["A2"].font = f_sub
ps = rd("05_portfolio_summary.csv").iloc[0]
header(ws, 4, 1, ["Portfolio summary", "Value"])
pitems = [("Exposure (policy-years)", float(ps.Exposure), "#,##0"), ("Actual claims", float(ps.Act_claims), "#,##0"),
          ("Observed frequency", "=B6/B5", "0.00%"), ("Expected pure premium incl. load (EUR / yr)", float(ps.Avg_pure_premium_total), "#,##0.00"),
          ("Expected pure premium excl. load (EUR / yr)", float(ps.Avg_pure_premium_attritional), "#,##0.00"),
          ("Actual loss incl. large claims (EUR)", float(ps.Act_loss_total), "#,##0"), ("Observed pure premium incl. large claims (EUR / yr)", "=B10/B5", "#,##0.00")]
for i, (n, v, fmt) in enumerate(pitems):
    put(ws, 5 + i, 1, n); put(ws, 5 + i, 2, v, fmt, f_in if not isinstance(v, str) else f_norm)
one = rd("05_loss_cost_one_way.csv")
hdr = ["Variable", "Level", "Policies", "Exposure (yrs)", "Claims", "Observed frequency", "Expected frequency", "Frequency A/E",
       "Observed pure premium, capped", "Expected pure premium, capped", "Pure premium A/E (capped)", "Expected pure premium, incl. load", "Credibility"]
RG0 = 14; header(ws, RG0, 1, hdr)
r = RG0 + 1; rg_blocks = {}
ORDER = {"DrivAgeBand": ["18-20", "21-25", "26-30", "31-40", "41-50", "51-60", "61-70", "71+"],
         "VehAgeBand": ["0", "1-2", "3-5", "6-10", "11-15", "16+"],
         "BMBand": ["50 (max bonus)", "51-59", "60-69", "70-79", "80-99", "100-109", "110+"],
         "VehPowerF": ["4", "5", "6", "7", "8", "9+"]}
for v, g in one.groupby("Variable", sort=False):
    g = g.copy(); g["Level"] = g["Level"].astype(str)
    if v in ORDER: g["_o"] = g["Level"].map({k: i for i, k in enumerate(ORDER[v])}); g = g.sort_values("_o")
    rg_blocks[v] = (r, r + len(g) - 1)
    for _, x in g.iterrows():
        put(ws, r, 1, v); put(ws, r, 2, str(x.Level)); put(ws, r, 3, int(x.Policies), "#,##0", f_in)
        put(ws, r, 4, float(x.Exposure), "#,##0", f_in); put(ws, r, 5, int(x.Claims), "#,##0", f_in)
        put(ws, r, 6, f"=E{r}/D{r}", "0.00%"); put(ws, r, 7, float(x.Exp_frequency), "0.00%", f_in)
        put(ws, r, 8, f"=F{r}/G{r}", "0.00")
        put(ws, r, 9, float(x.Obs_pure_premium_capped), "#,##0.0", f_in); put(ws, r, 10, float(x.Exp_pure_premium_capped), "#,##0.0", f_in)
        put(ws, r, 11, f"=I{r}/J{r}", "0.00"); put(ws, r, 12, float(x.Exp_pure_premium), "#,##0.0", f_in)
        put(ws, r, 13, f'=IF(E{r}>=100,"ok","LOW (<100 claims)")'); r += 1
widths(ws, [44, 28, 11, 14, 10, 13, 13, 11, 16, 16, 14, 16, 18]); ws.freeze_panes = f"C{RG0+1}"
ws.conditional_formatting.add(f"H{RG0+1}:H{r-1}", ColorScaleRule(start_type="num", start_value=0.8, start_color="F8CBAD", mid_type="num", mid_value=1, mid_color="FFFFFF", end_type="num", end_value=1.2, end_color="BDD7EE"))

# ------------------------------------------------------------------ Matrix (driver age x vehicle age)
ws = ws_mx
ws["A1"] = "Expected annual loss cost by driver age and vehicle age"; ws["A1"].font = f_title
ws["A2"] = "EUR per policy-year incl. large-loss load. Cells with fewer than 100 claims are blank (too thin to read); shown values come from the model, not raw averages."; ws["A2"].font = f_sub
dv_ = rd("05_loss_cost_driver_by_vehicle_age.csv")
da = list(dict.fromkeys(rd("05_loss_cost_one_way.csv").query("Variable=='DrivAgeBand'").Level.astype(str)))
da = ["18-20", "21-25", "26-30", "31-40", "41-50", "51-60", "61-70", "71+"]; va = ["0", "1-2", "3-5", "6-10", "11-15", "16+"]
for (title, col, top) in [("Expected pure premium (EUR / year)", "Exp_pure_premium", 4), ("Observed pure premium, capped at 100k (EUR / year)", "Obs_pure_premium_capped", 16)]:
    ws.cell(row=top, column=1, value=title).font = f_b
    header(ws, top + 1, 1, ["Driver age \\ Vehicle age"] + va)
    for i, a in enumerate(da):
        put(ws, top + 2 + i, 1, a, font=f_b)
        for j, b in enumerate(va):
            x = dv_[(dv_.DrivAgeBand.astype(str) == a) & (dv_.VehAgeBand.astype(str) == b)]
            val = float(x[col].iloc[0]) if len(x) and bool(x.Credible.iloc[0]) else None
            put(ws, top + 2 + i, 2 + j, val, "#,##0")
    ws.conditional_formatting.add(f"B{top+2}:G{top+9}", ColorScaleRule(start_type="min", start_color="E2F0D9", end_type="max", end_color="F4B183"))
widths(ws, [26] + [12] * 6)

# ------------------------------------------------------------------ Calibration
ws = ws_cal
ws["A1"] = "Model validation on the held-out test set"; ws["A1"].font = f_title
ws["A2"] = "Policies ranked by predicted pure premium and split into 10 equal-exposure deciles. Capped losses (claims limited to EUR 100k), the layer the GLMs model."; ws["A2"].font = f_sub
dec = rd("06_decile_calibration_test.csv")
header(ws, 4, 1, ["Decile (1 = lowest risk)", "Exposure (yrs)", "Claims", "Actual loss (EUR)", "Expected loss (EUR)", "Actual per policy-year", "Expected per policy-year", "Actual / expected", "A/E lower 95%", "A/E upper 95%"])
for i, x in dec.iterrows():
    r = 5 + i
    put(ws, r, 1, int(x.Decile)); put(ws, r, 2, float(x.Exposure), "#,##0", f_in); put(ws, r, 3, int(x.Claims), "#,##0", f_in)
    put(ws, r, 4, float(x.Actual), "#,##0", f_in); put(ws, r, 5, float(x.Expected), "#,##0", f_in)
    put(ws, r, 6, f"=D{r}/B{r}", "#,##0.0"); put(ws, r, 7, f"=E{r}/B{r}", "#,##0.0"); put(ws, r, 8, f"=D{r}/E{r}", "0.00")
    put(ws, r, 9, float(x.AE_lo), "0.00", f_in); put(ws, r, 10, float(x.AE_hi), "0.00", f_in)
put(ws, 15, 1, "Total", font=f_b)
for c in (2, 3, 4, 5): put(ws, 15, c, f"=SUM({L(c)}5:{L(c)}14)", "#,##0", f_b)
put(ws, 15, 6, "=D15/B15", "#,##0.0", f_b); put(ws, 15, 7, "=E15/B15", "#,##0.0", f_b); put(ws, 15, 8, "=D15/E15", "0.00", f_b)
put(ws, 16, 1, "Top / bottom decile lift (actual)"); put(ws, 16, 6, "=F14/F5", '0.0"x"'); put(ws, 16, 7, "=G14/G5", '0.0"x"')
ws.cell(row=18, column=1, value="Actual / expected by segment (test set)").font = f_b
seg = rd("06_segment_AE_test.csv")
header(ws, 19, 1, ["Variable", "Level", "Exposure (yrs)", "Claims", "Expected claims", "Claims A/E", "Capped loss A/E", "Credibility"])
for i, x in seg.iterrows():
    r = 20 + i
    put(ws, r, 1, x.Variable); put(ws, r, 2, str(x.Level)); put(ws, r, 3, float(x.Exposure), "#,##0", f_in); put(ws, r, 4, int(x.Claims), "#,##0", f_in)
    put(ws, r, 5, float(x.Exp_claims), "#,##0", f_in); put(ws, r, 6, f"=D{r}/E{r}", "0.00")
    put(ws, r, 7, float(x.AE_capped_loss), "0.00", f_in); put(ws, r, 8, f'=IF(D{r}>=100,"ok","LOW (<100 claims)")')
SEGN = 20 + len(seg) - 1
ws.conditional_formatting.add(f"F20:G{SEGN}", ColorScaleRule(start_type="num", start_value=0.7, start_color="F8CBAD", mid_type="num", mid_value=1, mid_color="FFFFFF", end_type="num", end_value=1.3, end_color="BDD7EE"))
widths(ws, [26, 22, 14, 14, 16, 16, 16, 18, 14, 14])

# ------------------------------------------------------------------ Model_Comparison
ws = ws_mc
ws["A1"] = "Model performance on the held-out test set"; ws["A1"].font = f_title
ws["A2"] = "Improvement = reduction in deviance vs a constant-rate baseline. Gini: 0 = no risk separation, higher = better. Intervals are 95% policy-level bootstrap."; ws["A2"].font = f_sub
def table(ws, r, title, df, cols, fmts):
    ws.cell(row=r, column=1, value=title).font = f_b
    header(ws, r + 1, 1, [c[1] for c in cols])
    for i, (_, x) in enumerate(df.iterrows()):
        for j, (k, _) in enumerate(cols):
            v = x[k]; v = None if (isinstance(v, float) and pd.isna(v)) else v
            put(ws, r + 2 + i, 1 + j, v if not hasattr(v, "item") else v.item(), fmts[j] if j else None, f_norm if j == 0 else f_in)
    return r + 3 + len(df)
r = 4
r = table(ws, r, "1. Claim frequency (test)", rd("06_frequency_test_performance.csv"),
          [("Model", "Model"), ("Poisson_deviance", "Poisson deviance"), ("Improvement_pct", "Improvement vs constant (%)"), ("Improvement_lo", "Lower 95%"), ("Improvement_hi", "Upper 95%"),
           ("Expected_claims", "Expected claims"), ("Actual_claims", "Actual claims"), ("AE", "Actual / expected"), ("Gini", "Gini")],
          [None, "#,##0", "0.00", "0.00", "0.00", "#,##0", "#,##0", "0.000", "0.000"])
r = table(ws, r, "2. Claim severity (test; policies with claims)", rd("06_severity_test_performance.csv"),
          [("Model", "Model"), ("Gamma_deviance", "Gamma deviance"), ("Deviance_improvement_pct", "Improvement vs constant (%)"), ("Dev_impr_lo", "Lower 95%"), ("Dev_impr_hi", "Upper 95%"),
           ("MSE_improvement_pct", "MSE improvement (%)"), ("MSE_impr_lo", "Lower 95%"), ("MSE_impr_hi", "Upper 95%")],
          [None, "#,##0", "0.00", "0.00", "0.00", "0.00", "0.00", "0.00"])
r = table(ws, r, "3. Pure premium on capped losses (test)", rd("06_pure_premium_test_performance.csv"),
          [("Model", "Model"), ("Tweedie_deviance", "Tweedie deviance"), ("Improvement_pct", "Improvement vs constant (%)"), ("Improvement_lo", "Lower 95%"), ("Improvement_hi", "Upper 95%"),
           ("Gini", "Gini"), ("Gini_lo", "Gini lower 95%"), ("Gini_hi", "Gini upper 95%"), ("AE", "Actual / expected")],
          [None, "#,##0", "0.00", "0.00", "0.00", "0.000", "0.000", "0.000", "0.000"])
r = table(ws, r, "4. Total loss by layer (test): the large-loss layer is the main source of portfolio-level error", rd("06_total_loss_layers_test.csv"),
          [("Layer", "Layer"), ("Actual", "Actual (EUR)"), ("Expected", "Expected (EUR)"), ("AE", "Actual / expected"), ("Note", "Note")], [None, "#,##0", "#,##0", "0.00", None])
try:
    r = table(ws, r, "5. Advanced models: frequency (test)", rd("07_frequency_comparison_test.csv"),
              [("Model", "Model"), ("Poisson_deviance", "Poisson deviance"), ("Improvement_pct", "Improvement vs constant (%)"), ("Gini", "Gini"), ("AE", "Actual / expected")],
              [None, "#,##0", "0.00", "0.000", "0.000"])
    r = table(ws, r, "6. Advanced models: pure premium on capped losses (test)", rd("07_pure_premium_comparison_test.csv"),
              [("Model", "Model"), ("Tweedie_deviance", "Tweedie deviance"), ("Improvement_pct", "Improvement vs constant (%)"), ("Gini", "Gini"),
               ("Gini_diff_vs_GLM", "Gini minus GLM Gini"), ("Gini_diff_lo", "Lower 95%"), ("Gini_diff_hi", "Upper 95%"), ("AE_capped_loss", "Actual / expected")],
              [None, "#,##0", "0.00", "0.000", "0.000", "0.000", "0.000", "0.000"])
    r = table(ws, r, "7. If the GBM is right and the GLM is wrong: actual vs GLM-expected loss where prices disagree (test)", rd("07_adverse_selection.csv"),
              [("GBM price vs GLM price", "GBM price vs GLM price"), ("Policies", "Policies"), ("Exposure", "Exposure (yrs)"), ("Actual_capped", "Actual capped loss"),
               ("GLM_expected", "GLM expected"), ("GBM_expected", "GBM expected"), ("AE_vs_GLM", "Actual / GLM expected"), ("AE_vs_GBM", "Actual / GBM expected")],
              [None, "#,##0", "#,##0", "#,##0", "#,##0", "#,##0", "0.00", "0.00"])
except FileNotFoundError:
    ws.cell(row=r, column=1, value="Advanced-model results not found: run R/07_advanced_models.R and rebuild.").font = f_sub
widths(ws, [44, 16, 16, 16, 16, 16, 16, 16, 16])

# ------------------------------------------------------------------ Assumptions
ws = ws_as
ws["A1"] = "Model assumptions, data treatment and limitations"; ws["A1"].font = f_title
rows = [("DATA", ""), ("Source", "CASdatasets freMTPL2freq (678k French motor third-party-liability policies) and freMTPL2sev (26,444 claims)."),
 ("Policy-level merge", "Claims are aggregated to one row per policy BEFORE merging, so exposure is never duplicated (verified)."),
 ("Exposure", "Values above 1 year (1,224 policies, max 2.01) are capped at 1. Very short policies are kept; the log-exposure offset handles them."),
 ("Claim counts", "ClaimNb capped at 4 in the frequency model only (8 policies); their claim amounts remain in severity and loss totals."),
 ("Split", "60 / 20 / 20 train / validation / test by policy ID (seed 2026). Banding rules are fixed a priori; base levels taken from training exposure. Test set used once."),
 ("MODEL", ""), ("Frequency", "Negative binomial GLM, log link, offset log(exposure). Selected over Poisson on likelihood and multi-claim counts; the two give nearly identical means."),
 ("Severity", "Gamma GLM, log link, claim-count weights, on claims capped at EUR 100,000. Variables chosen by 5-fold cross-validated deviance on the training set."),
 ("Large claims", "Not deleted. Cost above EUR 100k is added through a single multiplicative large-loss load = excess / capped cost, estimated on train+validation."),
 ("Pure premium", "Expected claims per year x expected severity x (1 + load). Frequency and severity are assumed independent given the rating variables."),
 ("LIMITATIONS", ""),
 ("Severity is barely predictable", "Out of sample the severity GLM is statistically indistinguishable from a constant. Nearly all price differentiation comes from frequency."),
 ("Large-loss load is volatile", "Estimated from about 32 claims above the cap; the load was 0.28 / 0.17 / 0.08 in train / validation / test. Treat the interval, not the point, as the answer."),
 ("Exposure proportionality fails", "Claims per exposure-year are much higher for short policies than for full-year ones. The offset model gives a pooled, break-even rate per earned exposure-year; it overstates full-year frequency."),
 ("Independence", "Policies with 2+ claims have about 23% higher average severity than 1-claim policies, so the frequency x severity product ignores some dependence."),
 ("Not a premium", "Pure premium is expected claim cost only: no expenses, commission, profit margin, reinsurance, taxes, inflation or trend, and no competitive or regulatory adjustments."),
 ("Context", "French MTPL experience of one unspecified year. Bonus-malus is itself partly caused by past claims, so its relativity mixes risk and mechanism. Not valid for other markets or years without recalibration."),
 ("Regulation", "EU rules bar gender as a rating factor (Test-Achats, 2012). Age, region and bonus-malus are used here for statistical illustration; real use needs legal and fairness review, e.g. for proxy discrimination.")]
r = 3
for k, v in rows:
    if v == "":
        c = ws.cell(row=r, column=1, value=k); c.font = f_hdr; c.fill = fill_hdr; ws.cell(row=r, column=2).fill = fill_hdr
    else:
        put(ws, r, 1, k, font=f_b); c = put(ws, r, 2, v); c.alignment = Alignment(wrap_text=True, vertical="top")
        ws.row_dimensions[r].height = 30 if len(v) > 110 else 16
    r += 1
widths(ws, [32, 130])

# ------------------------------------------------------------------ Dashboard
ws = ws_dash
ws["A1"] = "Auto Insurance Pricing Dashboard"; ws["A1"].font = f_title
ws["A2"] = "French motor third-party liability (freMTPL2). Frequency x severity GLMs. Pure premium = expected claim cost per policy-year; it is not a final price."; ws["A2"].font = f_sub
tiles = [("Policy-years", "=Risk_Groups!B5", "#,##0"), ("Observed claim frequency", "=Risk_Groups!B7", "0.00%"),
         ("Expected pure premium (EUR / yr)", "=Risk_Groups!B8", "#,##0"), ("Test A/E, capped loss", "=Calibration!H15", "0.00"),
         ("Top / bottom decile lift", "=Calibration!F16", '0.0"x"')]
for i, (n, f, fmt) in enumerate(tiles):
    col = 1 + 2 * i
    ws.merge_cells(start_row=4, start_column=col, end_row=4, end_column=col + 1); ws.merge_cells(start_row=5, start_column=col, end_row=5, end_column=col + 1)
    c = ws.cell(row=4, column=col, value=n); c.font = Font(name=F, size=9, color="595959"); c.fill = fill_kpi; c.alignment = Alignment(horizontal="center", wrap_text=True)
    c2 = ws.cell(row=5, column=col, value=f); c2.font = Font(name=F, size=18, bold=True, color="1F3864"); c2.fill = fill_kpi; c2.number_format = fmt; c2.alignment = Alignment(horizontal="center")
    ws.cell(row=4, column=col + 1).fill = fill_kpi; ws.cell(row=5, column=col + 1).fill = fill_kpi
ws.row_dimensions[5].height = 30
for c in range(1, 16): ws.column_dimensions[L(c)].width = 13

# charts
def ser(ws_, col, r1, r2, title): return Series(Reference(ws_, min_col=col, min_row=r1, max_row=r2), title=title)
a, b = rg_blocks["DrivAgeBand"]
ch = BarChart(); ch.type = "col"
ch.series.append(ser(ws_rg, 9, a, b, "Observed")); ch.series.append(ser(ws_rg, 10, a, b, "Model expected"))
ch.set_categories(Reference(ws_rg, min_col=2, min_row=a, max_row=b)); style_chart(ch, "Pure premium by driver age (capped)", "Driver age band", "EUR per policy-year")
ws.add_chart(ch, "A7")
a, b = rg_blocks["BMBand"]
ch = BarChart(); ch.type = "col"
ch.series.append(ser(ws_rg, 6, a, b, "Observed")); ch.series.append(ser(ws_rg, 7, a, b, "Model expected"))
ch.set_categories(Reference(ws_rg, min_col=2, min_row=a, max_row=b)); style_chart(ch, "Claim frequency by bonus-malus", "Bonus-malus band", "Claims per policy-year")
ch.y_axis.number_format = "0%"
ws.add_chart(ch, "H7")
bar = BarChart(); bar.type = "col"
bar.series.append(ser(ws_cal, 6, 5, 14, "Actual"))
bar.set_categories(Reference(ws_cal, min_col=1, min_row=5, max_row=14))
line = LineChart(); line.series.append(ser(ws_cal, 7, 5, 14, "Model expected"))
bar += line; style_chart(bar, "Test set: actual vs expected by risk decile", "Predicted-risk decile (1 = lowest)", "EUR per policy-year (capped)")
ws.add_chart(bar, "A23")
# example profiles live on their own sheet (static values from R) and feed the 4th chart
wp = ws_pf
wp["A1"] = "Example policyholders: answers to the three project questions"; wp["A1"].font = f_title
wp["A2"] = "Values from output/tables/05_example_profiles.csv. Interval = 90% parameter uncertainty (coefficients and large-loss load); it excludes process risk."; wp["A2"].font = f_sub
header(wp, 4, 1, ["Profile", "1. Expected claims per year", "P(no claim)", "P(2+ claims)", "2. Expected severity incl. load (EUR)", "3. Pure premium (EUR / yr)", "90% low", "90% high"])
for i, x in prof.iterrows():
    r = 5 + i
    put(wp, r, 1, x.Profile); put(wp, r, 2, float(x.Exp_claims_per_year), "0.000", f_in); put(wp, r, 3, float(x.P_no_claim), "0.0%", f_in)
    put(wp, r, 4, float(x.P_two_plus), "0.0%", f_in); put(wp, r, 5, float(x.Exp_severity_incl_load), "#,##0", f_in)
    put(wp, r, 6, f"=B{r}*E{r}", "#,##0"); put(wp, r, 7, float(x.PP_lo90), "#,##0", f_in); put(wp, r, 8, float(x.PP_hi90), "#,##0", f_in)
widths(wp, [48, 18, 12, 12, 22, 20, 12, 12])
ch = BarChart(); ch.type = "bar"
ch.series.append(ser(wp, 6, 5, 10, "Pure premium")); ch.set_categories(Reference(wp, min_col=1, min_row=5, max_row=10))
style_chart(ch, "Expected annual claim cost: example policyholders", None, "EUR per policy-year", w=15.5, h=7.5); ch.legend = None
ws.add_chart(ch, "H23")

# key messages (numbers read from the R outputs, not typed by hand)
fq = rd("06_frequency_test_performance.csv"); pm = rd("06_pure_premium_test_performance.csv"); sv = rd("06_severity_test_performance.csv")
lay = rd("06_total_loss_layers_test.csv"); decd = rd("06_decile_calibration_test.csv")
msgs = [f"Frequency drives pricing: the NB GLM cuts test deviance {fq.Improvement_pct.iloc[2]:.1f}% vs a flat rate (95% interval {fq.Improvement_lo.iloc[2]:.1f}-{fq.Improvement_hi.iloc[2]:.1f}%).",
        f"Severity adds little: the Gamma GLM improves test deviance only {sv.Deviance_improvement_pct.iloc[1]:.1f}% (interval {sv.Dev_impr_lo.iloc[1]:.1f} to {sv.Dev_impr_hi.iloc[1]:.1f}%), indistinguishable from zero.",
        f"Risk ranking works: test Gini {pm.Gini.iloc[2]:.2f} for pure premium; top-decile actual cost is {decd.Actual_PP.iloc[-1]/decd.Actual_PP.iloc[0]:.1f}x the bottom decile.",
        f"Capped-loss A/E is {pm.AE.iloc[2]:.2f}; including the large-loss layer total A/E is {lay.AE.iloc[2]:.2f} because the test set had few claims above EUR 100k (layer A/E {lay.AE.iloc[1]:.2f}).",
        "Limits: offset assumption fails for short policies; large-loss load rests on ~32 claims; pure premium excludes expenses, profit and trend. See Assumptions."]
ws.cell(row=39, column=1, value="Key messages").font = f_b
for i, m in enumerate(msgs):
    c = ws.cell(row=40 + i, column=1, value=f"{i+1}. {m}"); c.font = f_norm

wb.save("excel/auto_pricing_dashboard.xlsx")
print("saved")
