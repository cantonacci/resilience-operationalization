"""Figure S3. Variance explained in adult outcomes by all resilience scores and benchmark models.

Adjusted variance explained in eight adult outcomes (mean, range and individual outcomes) and
partial Pillai's trace for the ten scores and the three benchmark models, ordered by Pillai's
trace. Same design as Figure 2c.

Inputs   figure_inputs/fig2c_summary.csv, fig2c_points.csv, score_order.csv
Output   <figure_dir>/FigureS3.pdf, FigureS3.png (89 x 55.6 mm)
Run      python python/figS3_variance_explained.py
"""
import figure_common as C
from figure_common import fs

GUTTER, BELOW, TOP = 33.5, 9.3, 1.5     # mm
A1_W, GAP, A2_W = 32.5, 4.0, 16.0       # variance column, gap, Pillai column
summary = C.read("fig2c_summary").sort_values("pillai_partial", ascending=False)
points = C.read("fig2c_points")
rows, _, ax_h = C.stack_rows(summary, pitch=3.4, groups=None)
H = TOP + ax_h + BELOW
assert abs(H - 55.6) < 0.05, H


def row_color(r):
    return C.INK if r["kind"] == "benchmark" else C.HUE[r["kind"]]


fig = C.new_figure(fs.WIDTH_SINGLE, H)
ax = C.dot_axes(fig, GUTTER, BELOW, A1_W, ax_h, rows, (-0.4, 11.0), [0, 5, 10], ["0", "5", "10"], "Adjusted ΔR² (%)")
ax.spines["bottom"].set_bounds(0, 11.0)
for r, y in rows:     # the eight outcomes, pale, behind the mean
    v = points.loc[points["model"] == r["model"], "adj_delta_r2"]
    ax.plot(v, [y] * len(v), ls="none", marker="o", ms=2.6, mfc=C.pale(row_color(r), 0.55), mec="none", zorder=2.5)
C.estimates(ax, rows, "mean_adj_delta_r2", "min_adj_delta_r2", "max_adj_delta_r2", color=row_color, caps=False)
ax = C.dot_axes(fig, GUTTER + A1_W + GAP, BELOW, A2_W, ax_h, rows, (-0.012, 0.26), [0, 0.1, 0.2], ["0", ".10", ".20"],
                "Pillai’s trace")
ax.spines["bottom"].set_bounds(0, 0.26)
C.estimates(ax, rows, "pillai_partial", color=row_color)
C.row_names(fig, rows, [], C.LEFT, GUTTER - C.LABEL_GAP, BELOW, name=lambda r: r["label"][0].upper() + r["label"][1:])
C.save(fig, "FigureS3")
