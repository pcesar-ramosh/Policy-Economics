"""
Velocity of M2 against the stock of M2, by inflation regime (Bolivia, 1991Q1-2026Q2).

Each bubble is one quarter. The x axis is the velocity of M2, the y axis the stock of M2.
The colour splits the quarters into high and low inflation, and the bubble area grows with
inflation. The points trace the identity M2 = PY / V: as velocity fell (bolivianization),
the stock of M2 rose.

Data: the same spliced file and definitions as tvp_svar_sv_velocity.R.
Run:  python plot_velocity_m2_inflation.py   (needs pandas, matplotlib, openpyxl)
"""

from pathlib import Path

import pandas as pd
import matplotlib.pyplot as plt
from matplotlib.ticker import FuncFormatter

# ---------------------------------------------------------------------------
# 1. Settings
# ---------------------------------------------------------------------------
HERE = Path(__file__).resolve().parent
FILE = HERE / "datos_trimestrales_empalmado.xlsx"   # spliced quarterly data
SHEET = "trimestral"
OUT_DIR = HERE / "results"                          # same folder as the R figures
OUT_NAME = "F12_velocity_m2_inflation"

HIGH_INFLATION = 5.0   # CPI inflation (% y/y) above this value = "high inflation" quarter
COLORS = {"high": "#3B55A5", "low": "#EF3B2C"}      # blue and red, as in the reference chart

# Quarters labelled with their date, to help the reader follow time along the curve
LABEL_QUARTERS = [(1991, 1), (2006, 1), (2015, 1), (2023, 1), (2026, 2)]

# ---------------------------------------------------------------------------
# 2. Data: velocity, M2 and inflation
# ---------------------------------------------------------------------------
d = pd.read_excel(FILE, sheet_name=SHEET)
d = d.sort_values(["anio", "trimestre"]).reset_index(drop=True)

# Velocity = annual nominal GDP (sum of the last 4 quarters) / M2 (quarterly average)
d["velocity"] = d["pib_nominal"].rolling(4).sum() / d["m2_prom"]
# CPI inflation, year on year (%)
d["inflation"] = 100 * (d["cpi"] / d["cpi"].shift(4) - 1)

d = d.dropna(subset=["velocity", "inflation"]).copy()
d["high"] = d["inflation"] > HIGH_INFLATION

# Bubble area (points^2): a small floor so that quarters with ~0% inflation still show
d["size"] = 12 + 18 * d["inflation"].clip(lower=0)

# ---------------------------------------------------------------------------
# 3. Figure
# ---------------------------------------------------------------------------
fig, ax = plt.subplots(figsize=(10, 6.2))

groups = [
    (True,  "high", f"High inflation (> {HIGH_INFLATION:.0f}% y/y)"),
    (False, "low",  f"Low inflation (≤ {HIGH_INFLATION:.0f}% y/y)"),
]
for is_high, key, label in groups:
    g = d[d["high"] == is_high]
    ax.scatter(g["velocity"], g["m2_prom"], s=g["size"], color=COLORS[key],
               alpha=0.80, edgecolors="white", linewidths=0.4, label=label, zorder=3)

# Date labels on a few quarters
for year, q in LABEL_QUARTERS:
    row = d[(d["anio"] == year) & (d["trimestre"] == q)]
    if row.empty:
        continue
    x, y = row["velocity"].iloc[0], row["m2_prom"].iloc[0]
    ax.annotate(f"{year}Q{q}", (x, y), xytext=(8, 6), textcoords="offset points",
                fontsize=9, color="#555555")

# Axes, grid and labels (light, Plotly-like style)
ax.set_title("Velocity of money and M2 by inflation", fontsize=15, color="#333333", pad=14)
ax.set_xlabel("Velocity of M2 (annual nominal GDP / M2)", fontsize=11, color="#444444")
ax.set_ylabel("M2 (millions of bolivianos)", fontsize=11, color="#444444")
ax.yaxis.set_major_formatter(FuncFormatter(lambda v, _: f"{v / 1000:.0f}k"))
ax.set_ylim(bottom=-8000)
ax.axhline(0, color="#444444", linewidth=0.8, zorder=2)
ax.grid(True, color="#E5E5E5", linewidth=0.8, zorder=0)
for side in ["top", "right", "left", "bottom"]:
    ax.spines[side].set_visible(False)
ax.tick_params(colors="#555555", length=0)

# Legend outside the plot, with markers of equal size
leg = ax.legend(loc="upper left", bbox_to_anchor=(1.01, 1.0), frameon=False, fontsize=10)
for handle in leg.legend_handles:
    handle.set_sizes([70])

# Note under the figure
fig.text(0.01, 0.01,
         "Note: quarterly data, 1991Q1–2026Q2. M2 in bolivianos (quarterly average). "
         f"High inflation: CPI inflation above {HIGH_INFLATION:.0f}% year on year. "
         "Bubble area grows with inflation. Source: INE and BCB.",
         fontsize=8, color="#666666")

fig.tight_layout(rect=(0, 0.03, 1, 1))

# ---------------------------------------------------------------------------
# 4. Save
# ---------------------------------------------------------------------------
OUT_DIR.mkdir(exist_ok=True)
for ext in ["png", "pdf"]:
    fig.savefig(OUT_DIR / f"{OUT_NAME}.{ext}", dpi=300, bbox_inches="tight")
print(f"Saved {OUT_DIR / OUT_NAME}.png and .pdf")
plt.show()
