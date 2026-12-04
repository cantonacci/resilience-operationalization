"""Figure S1. Pairwise agreement among the seven dichotomous classifications.

Cohen's kappa, computed with the sampling weights, for every pair of classifications (lower
triangle), with the value printed in each cell.

Inputs   figure_inputs/figS1_kappa.csv, score_meta.csv, score_order.csv
Output   <figure_dir>/FigureS1.pdf, FigureS1.png (89 x 69.5 mm)
Run      python python/figS1_agreement.py
"""
from matplotlib.colors import LinearSegmentedColormap, Normalize

import figure_common as C
from figure_common import fs

GUTTER, CELL, TOP, BELOW = 33.0, 7.0, 1.5, 26.0     # mm
SHADE = LinearSegmentedColormap.from_list("neutral", ["#F4F2EE", "#4A4A4A"])
NORM = Normalize(0, 1)

kappa = C.read("figS1_kappa")
meta = C.grouped(C.read("score_meta"))
meta = meta[meta["type"] == "binary"]
specs = meta["spec"].tolist()
name = {r["spec"]: r["label"][0].upper() + r["label"][1:] for _, r in meta.iterrows()}
value = {(r["spec_a"], r["spec_b"]): r["kappa"] for _, r in kappa.iterrows()}
n = len(specs)
H = TOP + (n - 1) * CELL + BELOW
assert abs(H - 69.5) < 0.05, H

fig = C.new_figure(fs.WIDTH_SINGLE, H)
ax = C.axes_mm(fig, GUTTER, BELOW, (n - 1) * CELL, (n - 1) * CELL)
ax.set_xlim(0, n - 1); ax.set_ylim(0, n - 1); ax.axis("off")
for i in range(1, n):            # classification i against every earlier classification j
    for j in range(i):
        v = value[(specs[i], specs[j])]
        y = n - 1 - i
        ax.add_patch(C.plt.Rectangle((j, y), 1, 1, facecolor=SHADE(NORM(v)), edgecolor="white", linewidth=0.5))
        ax.text(j + 0.5, y + 0.5, f"{v:.2f}".replace("0.", "."), ha="center", va="center", fontsize=fs.FONT["tick"],
                color="white" if v > 0.55 else C.INK)
    C.text_mm(fig, GUTTER - C.LABEL_GAP, BELOW + (n - 1 - i + 0.5) * CELL, name[specs[i]], ha="right", va="center",
              fontsize=fs.FONT["tick"], color=C.INK)
for j in range(n - 1):           # column names below the triangle, at 45 degrees
    C.text_mm(fig, GUTTER + (j + 0.5) * CELL + 0.8, BELOW - 1.0, name[specs[j]], rotation=45, rotation_mode="anchor",
              ha="right", va="top", fontsize=fs.FONT["tick"], color=C.INK)
C.save(fig, "FigureS1")
