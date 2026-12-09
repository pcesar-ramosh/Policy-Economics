"""
Velocity of M2 against the financial variables of the memo (Bolivia).

  F13  velocity vs. bolivianization of deposits      (money demand shifts, epsilon^m)
  F14  velocity vs. DPF deposit rate in bolivianos   (opportunity cost, lambda)
  F15  velocity and the parallel-market premium, 2015-2026 (crisis and float)

Each bubble is one quarter, coloured by period; the bubble area grows with CPI inflation (y/y).
Velocity and inflation use the same definitions as tvp_svar_sv_velocity.R and F12.

Inputs:  datos_trimestrales_empalmado.xlsx and datos_financieros_trimestrales.xlsx
         (run build_financial_quarterly.py first)
Run:     python plot_velocity_financial.py   (needs pandas, matplotlib, openpyxl)
"""

from pathlib import Path

import pandas as pd
import matplotlib.pyplot as plt

# ---------------------------------------------------------------------------
# 1. Settings
# ---------------------------------------------------------------------------
HERE = Path(__file__).resolve().parent
MACRO = HERE / "datos_trimestrales_empalmado.xlsx"
FIN = HERE / "datos_financieros_trimestrales.xlsx"
OUT_DIR = HERE / "results"

# Periods used in the memo, with colour-blind-safe colours
PERIODS = [
    (1991, 2005, "1991–2005", "#0072B2"),
    (2006, 2014, "2006–2014: bolivianization", "#009E73"),
    (2015, 2022, "2015–2022", "#E69F00"),
    (2023, 2026, "2023–2026: crisis", "#D55E00"),
]
GREY = "#555555"

# ---------------------------------------------------------------------------
# 2. Data
# ---------------------------------------------------------------------------
d = pd.read_excel(MACRO, sheet_name="trimestral").sort_values(["anio", "trimestre"])
d["velocity"] = d["pib_nominal"].rolling(4).sum() / d["m2_prom"]      # annual nominal GDP / M2
d["inflation"] = 100 * (d["cpi"] / d["cpi"].shift(4) - 1)            # CPI inflation, y/y (%)
d = d.merge(pd.read_excel(FIN, sheet_name="trimestral"), on=["anio", "trimestre"], how="left")
d["date"] = d["anio"] + (d["trimestre"] - 1) / 4
d["size"] = 12 + 18 * d["inflation"].clip(lower=0)                   # bubble area grows with inflation


def style(ax, title, xlabel, ylabel):
    """Light, Plotly-like axes shared by all figures."""
    ax.set_title(title, fontsize=14, color="#333333", pad=12)
    ax.set_xlabel(xlabel, fontsize=11, color="#444444")
    ax.set_ylabel(ylabel, fontsize=11, color="#444444")
    ax.grid(True, color="#E5E5E5", linewidth=0.8, zorder=0)
    for side in ["top", "right", "left", "bottom"]:
        ax.spines[side].set_visible(False)
    ax.tick_params(colors=GREY, length=0)


def bubbles(x, title, xlabel, note, name):
    """Scatter of velocity against x, one colour per period, bubble area = inflation."""
    fig, ax = plt.subplots(figsize=(10, 6.2))
    for start, end, label, color in PERIODS:
        g = d[(d["anio"] >= start) & (d["anio"] <= end)].dropna(subset=[x, "velocity", "inflation"])
        ax.scatter(g[x], g["velocity"], s=g["size"], color=color, alpha=0.8,
                   edgecolors="white", linewidths=0.4, label=label, zorder=3)
    style(ax, title, xlabel, "Velocity of M2 (annual nominal GDP / M2)")
    leg = ax.legend(loc="upper left", bbox_to_anchor=(1.01, 1.0), frameon=False, fontsize=10)
    for handle in leg.legend_handles:
        handle.set_sizes([70])
    fig.text(0.01, 0.01, note, fontsize=8, color="#666666")
    fig.tight_layout(rect=(0, 0.03, 1, 1))
    save(fig, name)


def save(fig, name):
    OUT_DIR.mkdir(exist_ok=True)
    for ext in ["png", "pdf"]:
        fig.savefig(OUT_DIR / f"{name}.{ext}", dpi=300, bbox_inches="tight")
    print(f"Saved {name}.png and .pdf")


# ---------------------------------------------------------------------------
# 3. F13: velocity vs. bolivianization of deposits
# ---------------------------------------------------------------------------
bubbles("bol_dep",
        "Velocity of M2 and bolivianization of deposits",
        "Deposits in bolivianos (% of total deposits)",
        "Note: quarterly averages. Bubble area grows with CPI inflation (y/y). M2 in bolivianos. "
        "Source: INE and BCB.",
        "F13_velocity_bolivianization")

# ---------------------------------------------------------------------------
# 4. F14: velocity vs. DPF deposit rate in bolivianos
# ---------------------------------------------------------------------------
bubbles("dpf_mn_efectiva",
        "Velocity of M2 and the deposit rate in bolivianos",
        "Effective rate on fixed-term deposits (DPF) in bolivianos (% per year)",
        "Note: quarterly averages. Bubble area grows with CPI inflation (y/y). Rates before 1995 are "
        "end-of-quarter values. Source: INE and BCB.",
        "F14_velocity_deposit_rate")

# ---------------------------------------------------------------------------
# 5. F15: velocity and the parallel-market premium, 2015-2026
# ---------------------------------------------------------------------------
w = d[d["anio"] >= 2015]
fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(10, 6.8), sharex=True)
ax1.plot(w["date"], w["velocity"], color="#0072B2", linewidth=2)
style(ax1, "Velocity of M2 and the parallel-market premium", "", "Velocity of M2")
ax2.bar(w["date"], w["brecha_cambiaria"], width=0.2, color="#D55E00", zorder=3)
ax2.axvline(2026.5, color=GREY, linestyle="--", linewidth=1)
ax2.text(2026.45, ax2.get_ylim()[1] * 0.9, "float\n(27 Jun 2026)", ha="right", va="top",
         fontsize=9, color=GREY)
style(ax2, "", "", "Parallel / official − 1 (%)")
fig.text(0.01, 0.01,
         "Note: quarterly averages. Premium = 100 x (parallel selling rate / official selling rate − 1); "
         "zero before the parallel market of March 2023. Source: INE, BCB and UDAPE.",
         fontsize=8, color="#666666")
fig.tight_layout(rect=(0, 0.03, 1, 1))
save(fig, "F15_velocity_parallel_premium")

plt.show()
# Used for the memo 2, I need to add more plots