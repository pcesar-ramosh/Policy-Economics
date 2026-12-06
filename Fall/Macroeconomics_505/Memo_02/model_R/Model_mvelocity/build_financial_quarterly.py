"""
Quarterly financial series for the velocity memo (Bolivia, 1990Q1-2026Q2).

Builds, from the monthly files in data_raw/:
  - bolivianization of deposits and of loans (% in bolivianos)
  - interest rate on fixed-term deposits (DPF) in bolivianos, effective and nominal (% per year)
  - official exchange rate (Bs per USD, selling, monthly average)
  - parallel exchange rate and the parallel-market premium (from 2023)

Each quarter is the average of its months. The output has the same rows (anio, trimestre)
as datos_trimestrales_empalmado.xlsx, so the two files can be merged directly.

Inputs (data_raw/):
  BASE_VD.xlsx            sheet b_data: boldep, bolcred, tasa_pas (monthly, 1990-2024)
  datos_financiero.xlsx   same series from a second download (1995-2024); fills gaps, nominal rate
  TC_Nominal.xlsx         official exchange rate, monthly average (1959-2023)
  tc_paralelo_mensual.xlsx  parallel rate, monthly, filled by hand (see its 'notas' sheet)
Output:
  datos_financieros_trimestrales.xlsx  (sheets: trimestral, mensual, notas)

Run:  python build_financial_quarterly.py   (needs pandas, openpyxl)
"""

from pathlib import Path

import pandas as pd

# ---------------------------------------------------------------------------
# 1. Settings
# ---------------------------------------------------------------------------
HERE = Path(__file__).resolve().parent
RAW = HERE / "data_raw"
OUT = HERE / "datos_financieros_trimestrales.xlsx"

FIRST, LAST = "1990-01", "2026-06"   # same span as datos_trimestrales_empalmado.xlsx
PEG_RATE = 6.96                     # official selling rate, fixed from Nov-2011 to 26-Jun-2026
PEG_END = "2026-06"                 # last month at the fixed rate (float from 27-Jun-2026)
PARALLEL_START = "2023-03"          # parallel market appears in March 2023 (UDAPE)


def to_number(s):
    """Numbers stored as text with a decimal comma ('14,54') become floats."""
    return pd.to_numeric(s.map(lambda x: x.replace(",", ".") if isinstance(x, str) else x),
                         errors="coerce")


# ---------------------------------------------------------------------------
# 2. Bolivianization and DPF rate (monthly)
# ---------------------------------------------------------------------------
# 2.1 BASE_VD: main source (longer). tasa_pas = effective DPF rate in bolivianos.
b = pd.read_excel(RAW / "BASE_VD.xlsx", sheet_name="b_data")
b = pd.DataFrame({
    "ym": pd.to_datetime(b["mes"]).dt.to_period("M"),
    "bol_dep": to_number(b["boldep"]),
    "bol_cred": to_number(b["bolcred"]),
    "dpf_mn_efectiva": to_number(b["tasa_pas"]),
}).set_index("ym")

# 2.2 datos_financiero: second source. Bolivianization comes as a share (0-1) from 2011: x100.
f = pd.read_excel(RAW / "datos_financiero.xlsx", header=None, skiprows=5).iloc[:, [0, 3, 4, 9, 10]]
f.columns = ["mes", "bol_dep", "bol_cred", "dpf_mn_nominal", "dpf_mn_efectiva"]
f["ym"] = pd.to_datetime(f["mes"]).dt.to_period("M")
f = f.drop(columns="mes").set_index("ym").apply(pd.to_numeric, errors="coerce")
for col in ["bol_dep", "bol_cred"]:
    f.loc[f[col] < 1.5, col] *= 100

# 2.3 Combine: BASE_VD first, datos_financiero fills its gaps; nominal rate only in the second file
monthly = b.combine_first(f[["bol_dep", "bol_cred", "dpf_mn_efectiva"]])
monthly["dpf_mn_nominal"] = f["dpf_mn_nominal"]

# ---------------------------------------------------------------------------
# 3. Exchange rates (monthly)
# ---------------------------------------------------------------------------
# 3.1 Official rate: monthly average, selling (column 1 of TC_Nominal, data from row 6)
tc = pd.read_excel(RAW / "TC_Nominal.xlsx", header=None, skiprows=6).iloc[:, [0, 1]]
tc.columns = ["mes", "tc_oficial"]
tc = tc[pd.to_datetime(tc["mes"], errors="coerce").notna()]
tc = tc.set_index(pd.to_datetime(tc["mes"]).dt.to_period("M"))["tc_oficial"].astype(float)

# The file ends in Jul-2023; the rate stayed fixed at 6.96 until the float of 27-Jun-2026
peg_months = pd.period_range(tc.index.max() + 1, PEG_END, freq="M")
tc = pd.concat([tc, pd.Series(PEG_RATE, index=peg_months)])

# 3.2 Parallel rate: official before the parallel market existed, hand-filled values after
par = pd.read_excel(RAW / "tc_paralelo_mensual.xlsx", sheet_name="paralelo")
par.index = pd.PeriodIndex.from_fields(year=par["anio"], month=par["mes"], freq="M")
par = pd.to_numeric(par["tc_paralelo_venta"], errors="coerce")

months = pd.period_range(FIRST, LAST, freq="M")
monthly = monthly.reindex(months)
monthly["tc_oficial"] = tc.reindex(months)
monthly["tc_paralelo"] = monthly["tc_oficial"].where(months < pd.Period(PARALLEL_START, "M"))
monthly["tc_paralelo"] = monthly["tc_paralelo"].fillna(par.reindex(months))

# ---------------------------------------------------------------------------
# 4. Quarterly averages
# ---------------------------------------------------------------------------
q = monthly.index.asfreq("Q")
quarterly = monthly.groupby(q).mean()
# A parallel-rate quarter needs its three months (a partial average would mislead)
complete = monthly["tc_paralelo"].notna().groupby(q).sum() == 3
quarterly["tc_paralelo"] = quarterly["tc_paralelo"].where(complete)
quarterly["brecha_cambiaria"] = 100 * (quarterly["tc_paralelo"] / quarterly["tc_oficial"] - 1)

quarterly.insert(0, "anio", quarterly.index.year)
quarterly.insert(1, "trimestre", quarterly.index.quarter)
quarterly = quarterly.reset_index(drop=True).round(4)

# ---------------------------------------------------------------------------
# 5. Save, with notes on units and coverage
# ---------------------------------------------------------------------------
def coverage(col):
    s = quarterly.dropna(subset=[col])
    return f"{s['anio'].iloc[0]}Q{s['trimestre'].iloc[0]} - {s['anio'].iloc[-1]}Q{s['trimestre'].iloc[-1]}"

notes = pd.DataFrame([
    ("bol_dep", "% de los depósitos del sistema financiero en bolivianos", "BCB (BASE_VD; datos_financiero)"),
    ("bol_cred", "% de los créditos del sistema financiero en bolivianos", "BCB (BASE_VD; datos_financiero)"),
    ("dpf_mn_efectiva", "Tasa pasiva efectiva de DPF en bolivianos, % anual", "BCB (BASE_VD tasa_pas = PIRE_MN)"),
    ("dpf_mn_nominal", "Tasa pasiva nominal de DPF en bolivianos, % anual", "BCB (datos_financiero PIRN_MN)"),
    ("tc_oficial", "Tipo de cambio oficial de venta, Bs por dólar, promedio", "BCB (TC_Nominal); 6,96 fijo ago-2023 a jun-2026"),
    ("tc_paralelo", "Tipo de cambio paralelo de venta, Bs por dólar, promedio", "Oficial antes de mar-2023; luego tc_paralelo_mensual.xlsx"),
    ("brecha_cambiaria", "100 x (paralelo / oficial - 1), %", "Calculada"),
], columns=["variable", "definicion", "fuente"])
notes["cobertura"] = notes["variable"].map(coverage)
notes.loc[len(notes)] = ["nota", "Cada trimestre es el promedio de sus meses. 1990-1994: la tasa DPF solo "
                         "tiene el último mes de cada trimestre.", "", ""]

monthly_out = monthly.reset_index(names="ym")
monthly_out.insert(0, "anio", monthly_out["ym"].dt.year)
monthly_out.insert(1, "mes", monthly_out["ym"].dt.month)
monthly_out = monthly_out.drop(columns="ym").round(4)

with pd.ExcelWriter(OUT) as w:
    quarterly.to_excel(w, sheet_name="trimestral", index=False)
    monthly_out.to_excel(w, sheet_name="mensual", index=False)
    notes.to_excel(w, sheet_name="notas", index=False)

print(f"Saved {OUT.name}")
print(notes[["variable", "cobertura"]].to_string(index=False))
