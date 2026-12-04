"""Figure S2. Association between peer victimization and each resilience score.

Standardized associations (beta, 95% CI), adjusted for age and sex, grouped by approach.

Inputs   figure_inputs/figS2_peer_victimization.csv, score_order.csv
Output   <figure_dir>/FigureS2.pdf, FigureS2.png (89 x 49.8 mm)
Run      python python/figS2_peer_victimization.py
"""
import figure_common as C
from figure_common import fs

GUTTER, BELOW, TOP = 27.2, 9.3, 1.5     # mm
rows, heads, ax_h = C.stack_rows(C.grouped(C.read("figS2_peer_victimization")))
H = TOP + ax_h + BELOW
assert abs(H - 49.8) < 0.05, H

fig = C.new_figure(fs.WIDTH_SINGLE, H)
ticks = [-0.3, -0.15, 0, 0.15, 0.3]
ax = C.dot_axes(fig, GUTTER, BELOW, fs.WIDTH_SINGLE - GUTTER - 2.5, ax_h, rows, (-0.36, 0.30), ticks,
                [("0" if t == 0 else f"{t:.2f}").replace("-", "−") for t in ticks],
                "Association with peer victimization (β)", zero=0)
C.estimates(ax, rows, "beta", "ci_lo", "ci_hi")
C.row_names(fig, rows, heads, C.LEFT, GUTTER - C.LABEL_GAP, BELOW, head_ha="right")
C.save(fig, "FigureS2")
