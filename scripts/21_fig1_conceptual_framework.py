#!/usr/bin/env python3
"""21_fig1_conceptual_framework.py: Figure 1, conceptual framework of the Management Ladder.

Conceptual diagram (no data). Its wording follows the manuscript:
  - response: fishing intensity = catch per unit of EEZ area; predictor: GDP per capita (PPP);
  - four stages (Expansion, Threshold, Decoupling, Maturity); the last one is a possible plateau that the two-segment
    regression of the study does not estimate (dashed line);
  - the four indicators estimated for each country, each with the question it answers;
  - the comparisons made between the Global North and the Global South.
The figure carries no title: the journal sets it in the legend. Typeface of the other figures (Helvetica Light, no bold).
Output: figures/manuscript_6fig_FAO/Fig_1.png (600 dpi) and Fig_1.pdf.
"""
import os
import numpy as np
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

matplotlib.rcParams.update({"font.family": ["Helvetica", "DejaVu Sans"], "font.weight": 300, "mathtext.default": "regular"})

INK = "#16283a"; GREY = "#5f6b76"
COL = ["#2f76a3", "#a67c16", "#c8603f", GREY]            # expansion, threshold, decoupling, maturity
BG = ["#f1f6f9", "#faf6ec", "#fbf4ef", "#f3f5f6"]
NAME = ["Expansion", "Threshold", "Decoupling", "Maturity"]
SUB = ["Intensity rises", "", "Intensity declines", "Not estimated"]
IND = [("EKC support", "Is a rise followed by\na decline supported?"),
       ("Breakpoint income", "At what income\ndoes it turn?"),
       ("Breakpoint timing", "How early in the\nobserved history?"),
       ("Decline after the breakpoint", "How much decline per\ndoubling of income?")]

W, H = 7.2, 4.5
fig = plt.figure(figsize=(W, H))
L, R = 0.105, 0.975                                     # left and right edges shared by the plot and the text below
ax = fig.add_axes([L, 0.455, R - L, 0.515]); ax.set_xlim(0, 4); ax.set_ylim(0, 1.42)

sig = lambda z: 1 / (1 + np.exp(-z))
f = lambda x: 0.17 + 0.80 * sig((x - 0.78) / 0.20) * (1 - 0.86 * sig((x - 2.32) / 0.27))
xs = np.linspace(0.1, 3.9, 2000); xb = xs[np.argmax(f(xs))]          # the breakpoint is the maximum of the curve
EDGE = [0, xb - 0.2, xb + 0.38, 3.1, 4]
for k in range(4):
    ax.axvspan(EDGE[k], EDGE[k + 1], color=BG[k], lw=0, zorder=0)
    xc = (EDGE[k] + EDGE[k + 1]) / 2 if k != 1 else xb
    ax.text(xc, 1.31, NAME[k], fontsize=11.5, color=COL[k], ha="center", va="center")
    ax.text(xc, 1.19, SUB[k], fontsize=8.5, color=COL[k], ha="center", va="center")
x = np.linspace(0.1, 3.1, 500); ax.plot(x, f(x), color=INK, lw=2.6, solid_capstyle="round", zorder=4)
x4 = np.linspace(3.1, 3.9, 100); ax.plot(x4, f(x4), color=GREY, lw=2.2, ls=(0, (4, 2.4)), zorder=4)
ax.plot([xb, xb], [0, f(xb)], color=COL[1], lw=1.1, ls=(0, (3, 2.6)), zorder=3)
ax.plot(xb, f(xb), "o", color=COL[1], ms=6.5, zorder=5)
ax.text(xb + 0.08, 0.50, "Breakpoint\nincome (ψ)", fontsize=9, color=COL[1], va="center", linespacing=1.25)
ax.annotate("", xy=(2.74, 0.47), xytext=(2.18, 0.86), arrowprops=dict(arrowstyle="-|>", color=COL[2], lw=1.3), zorder=5)
ax.text(2.52, 0.97, "Decline after the\nbreakpoint (Δ$_{post}$)", fontsize=9, color=COL[2], ha="center", va="center", linespacing=1.25)
ax.text(3.52, 0.43, "Possible plateau", fontsize=8.5, color=GREY, ha="center", va="center")
for s in ("top", "right"): ax.spines[s].set_visible(False)
for s in ("left", "bottom"): ax.spines[s].set_color(INK); ax.spines[s].set_linewidth(1.0)
ax.set_xticks([]); ax.set_yticks([])
ax.annotate("", xy=(4.05, 0), xytext=(4.0, 0), arrowprops=dict(arrowstyle="-|>", color=INK, lw=1.0), annotation_clip=False)
ax.annotate("", xy=(0, 1.10), xytext=(0, 1.05), arrowprops=dict(arrowstyle="-|>", color=INK, lw=1.0), annotation_clip=False)
ax.spines["left"].set_bounds(0, 1.06)
ym = 0.455 + 0.515 * (0.53 / 1.42)
fig.text(0.030, ym, "Fishing intensity", fontsize=10, color=INK, rotation=90, va="center", ha="center")
fig.text(0.062, ym, "Catch per unit of EEZ area", fontsize=8, color=GREY, rotation=90, va="center", ha="center")
fig.text((L + R) / 2, 0.415, "GDP per capita (PPP)", fontsize=10, color=INK, va="center", ha="center")

fig.text(L, 0.338, "FOUR INDICATORS FOR EACH COUNTRY", fontsize=8, color=GREY, va="baseline")
COLX = [0, 0.225, 0.455, 0.685]                           # the last name is the longest, so the columns are not equal
for k, (h, t) in enumerate(IND):
    x0 = L + COLX[k] * (R - L)
    fig.text(x0, 0.288, h, fontsize=9.3, color=INK, va="baseline")
    for j, line in enumerate(t.split("\n")):
        fig.text(x0, 0.240 - 0.036 * j, line, fontsize=8.5, color=GREY, va="baseline")
fig.add_artist(plt.Line2D([L, R], [0.165, 0.165], color="#cfd6dc", lw=0.8))
fig.text(L, 0.125, "Global North vs Global South", fontsize=9.8, color=INK, va="center")
fig.text(L, 0.083, "Governance beyond income  ·  Timing of the transition  ·  Fleet catch vs catch within the EEZ", fontsize=8.5, color=INK, va="center")
fig.text(L, 0.030, "Conceptual curve without an empirical scale. A lower catch alone does not establish recovery or better management.", fontsize=7.6, color=GREY, va="center")

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.join(os.path.dirname(HERE), "figures", "manuscript_6fig_FAO")
os.makedirs(OUT, exist_ok=True)
out = os.path.join(OUT, "Fig_1")
fig.savefig(out + ".png", dpi=600, facecolor="white")
fig.savefig(out + ".pdf", facecolor="white")
print("saved", out)
