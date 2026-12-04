"""Figure 2. Score composition shapes conclusions about the childhood predictors and adult
outcomes of resilience.

(a) Associations (beta) between childhood predictors and each resilience score; dots mark p < .05.
(b) Observed associations against the associations predicted from each score's composition.
(c) Adjusted variance explained in eight adult outcomes (mean, range and individual outcomes) and
    partial Pillai's trace, for the benchmark models and the whole-childhood scores.
(d) Composite adult functioning in the four adversity-by-diagnosis groups and under the 2x2
    classification.

Inputs   figure_inputs/fig2a_associations.csv, fig2a_row_order.csv, fig2b_decomposition.csv,
         fig2c_points.csv, fig2c_summary.csv, fig2d_groups.csv, fig2d_contrast.csv, score_order.csv
Output   <figure_dir>/Figure2.pdf, Figure2.png (183 x 134.0 mm)
Run      python python/fig2.py
"""
import matplotlib as mpl
import numpy as np
import pandas as pd
from matplotlib.cm import ScalarMappable
from matplotlib.colors import LinearSegmentedColormap, Normalize

import figure_common as C
from figure_common import fs

FIG_WIDTH = fs.WIDTH_DOUBLE

# Heatmap scale: warm off-white midpoint and muted ends of equal lightness. Values beyond the
# limit take the end color, and the color bar carries an arrow.
CMAP = LinearSegmentedColormap.from_list("muted_red_blue", C.HEAT)
VLIM = 0.3
NORM = Normalize(-VLIM, VLIM, clip=True)

GROUP_NAME = {"Low adversity / no diagnosis": "Low adversity, no diagnosis",
              "High adversity / no diagnosis": "High adversity, no diagnosis",
              "Low adversity / diagnosis": "Low adversity, diagnosis",
              "High adversity / diagnosis": "High adversity, diagnosis"}

# ---- geometry (mm) -----------------------------------------------------------------
CELL = 5.4                                       # heatmap cell
A_GUTTER, A_GAP = 37.2, 3.2                      # predictor-name gutter, gap between approach blocks
A_COLLAB, A_GROUP, LABEL_BAND, A_BOTTOM = 19.3, 4.2, 5.0, 2.0   # 45-degree names, approach names, panel label, margin
A_LEAN = 6.0                                     # the 45-degree names lean right; approach names follow them
BELOW = 9.3                                      # bottom row: tick labels and axis label
B_LEFT, B_CLEAR, B_KEY = 10.5, 1.5, 10.2         # panel b: left of the axes, below the label band, height of the key
SUB_BAND = 3.4                                   # bottom row: one line of column subheaders above the axes
C1_W, C_COLGAP, C2_W = 44.0, 4.0, 20.0           # panel c: variance column, gap, Pillai column
D_GUTTER, D_PITCH = 30.6, 3.4                    # panel d: row-name gutter, row pitch


def luminance(rgba):
    r, g, b = [c / 12.92 if c <= 0.04045 else ((c + 0.055) / 1.055) ** 2.4 for c in rgba[:3]]
    return 0.2126 * r + 0.7152 * g + 0.0722 * b


def draw_a(fig, x0, y0):
    """Heatmap with square cells, one block of columns per approach."""
    d = C.read("fig2a_associations")
    rows = C.read("fig2a_row_order")["predictor_label"].tolist()
    cols = C.grouped(d.drop_duplicates("spec")[["spec", "family"]])
    beta = d.pivot(index="predictor_label", columns="spec", values="beta")
    sig = d.pivot(index="predictor_label", columns="spec", values="sig")
    gh = len(rows) * CELL
    gy = y0 + A_BOTTOM
    x = x0 + A_GUTTER
    for g in C.GROUPS:
        specs = cols[cols["family"] == g]["spec"].tolist()
        gw = len(specs) * CELL
        ax = C.axes_mm(fig, x, gy, gw, gh)
        z = beta.loc[rows, specs].to_numpy()[::-1]
        s = sig.loc[rows, specs].to_numpy()[::-1]
        ax.pcolormesh(np.arange(len(specs) + 1), np.arange(len(rows) + 1), z, cmap=CMAP, norm=NORM,
                      edgecolors="white", linewidth=0.5)
        for i in range(len(rows)):
            for j in range(len(specs)):
                if s[i, j]:
                    light = luminance(CMAP(NORM(z[i, j]))) > 0.30
                    ax.plot(j + 0.5, i + 0.5, marker="o", ms=1.7, mew=0, color=C.INK if light else "white")
        ax.set_xlim(0, len(specs)); ax.set_ylim(0, len(rows)); ax.axis("off")
        for j, sp in enumerate(specs):
            C.text_mm(fig, x + (j + 0.5) * CELL - 0.6, gy + gh + 1.0, C.SHORT[sp], rotation=45,
                      rotation_mode="anchor", ha="left", va="bottom", fontsize=fs.FONT["tick"], color=C.INK)
        C.text_mm(fig, x + gw / 2 + A_LEAN, gy + gh + A_COLLAB + 0.9, C.GROUP_LABEL[g], ha="center",
                  va="bottom", fontsize=C.GROUP_PT, fontweight="bold", color=C.INK)
        x += gw + A_GAP
    for i, lab in enumerate(rows):
        C.text_mm(fig, x0 + A_GUTTER - C.LABEL_GAP, gy + gh - (i + 0.5) * CELL, lab, ha="right",
                  va="center", fontsize=fs.FONT["tick"], color=C.INK)
    # color bar in the free corner above the predictor names
    cax = C.axes_mm(fig, x0 + 7.5, gy + gh + 8.6, 22.0, 2.0)
    cb = fig.colorbar(ScalarMappable(norm=NORM, cmap=CMAP), cax=cax, orientation="horizontal", extend="max",
                      extendfrac=0.07)
    cb.outline.set_visible(False)
    cb.set_ticks([-0.3, 0, 0.3]); cb.set_ticklabels(["−0.3", "0", "0.3"])
    cax.tick_params(length=2, width=0.6, pad=1.5)
    C.text_mm(fig, x0 + 5.6, gy + gh + 9.6, "β", ha="right", va="center", fontsize=fs.FONT["label"], color=C.INK)
    C.panel_label(fig, x0 + C.LEFT, gy + gh + A_COLLAB + A_GROUP + LABEL_BAND - 3.4, "a",
                  "Associations with childhood predictors")


def draw_b(fig, x0, y_top, ax_x, ax_size):
    """Observed against predicted beta for the 100 predictor-by-score associations, with a key."""
    d = C.read("fig2b_decomposition")
    ax_y = y_top - LABEL_BAND - B_CLEAR - B_KEY - ax_size
    ax = C.axes_mm(fig, ax_x, ax_y, ax_size, ax_size)
    lim = (-0.3, 0.4)
    ax.plot(lim, lim, color=C.REFLINE, lw=C.REF_LW, ls=C.DASH, zorder=1)
    for g in C.GROUPS:
        s = d[d["family"] == g]
        ax.plot(s["expected"], s["observed"], ls="none", marker="o", ms=C.DOT, mfc=C.HUE[g], mec="none", alpha=0.9,
                zorder=2)
    ax.set_xlim(*lim); ax.set_ylim(*lim)
    ticks, labels = [-0.2, 0, 0.2, 0.4], ["−0.2", "0", "0.2", "0.4"]
    ax.set_xticks(ticks); ax.set_xticklabels(labels); ax.set_yticks(ticks); ax.set_yticklabels(labels)
    ax.set_xlabel("Predicted from score composition (β)", labelpad=2.0); ax.set_ylabel("Observed β", labelpad=1.5)
    w_fig, h_fig = fig.get_size_inches() / C.MM
    for k, g in enumerate(C.GROUPS):
        ky = y_top - LABEL_BAND - B_CLEAR - 1.2 - k * 3.1
        fig.add_artist(mpl.lines.Line2D([(ax_x + 1.0) / w_fig], [ky / h_fig], marker="s", ms=C.MS - 0.8,
                                        mfc=C.HUE[g], mec=C.darker(C.HUE[g]), mew=0.5, ls="none"))
        C.text_mm(fig, ax_x + 3.0, ky, C.GROUP_LABEL[g], va="center", ha="left", fontsize=fs.FONT["legend"],
                  color=C.INK)
    C.panel_label(fig, x0 + 1.0, y_top - 3.4, "b", "Observed vs. predicted associations")


# ---- bottom row: rows and geometry ---------------------------------------------------
groups = C.read("fig2d_groups")
contrast = C.read("fig2d_contrast")
D_GROUPS = ["Four groups", "2×2 classification"]
d_rows = pd.concat([groups.assign(family="Four groups", name=groups["cell"].map(GROUP_NAME)),
                    contrast.iloc[::-1].assign(family="2×2 classification", name=lambda t: t["group"])],
                   ignore_index=True)
D_ROWS, D_HEADS, CD_AX_H = C.stack_rows(d_rows, pitch=D_PITCH, groups=D_GROUPS)

summary = C.read("fig2c_summary")
summary = summary[summary["main"]].sort_values("pillai_partial", ascending=False)
points = C.read("fig2c_points")
points = points[points["main"]]
C_ROWS, _, _ = C.stack_rows(summary, pitch=(CD_AX_H - 0.6) / len(summary), groups=None)   # same axes height as (d)
H_ROW2 = LABEL_BAND + SUB_BAND + CD_AX_H + BELOW


def row_color(r):
    return C.INK if r["kind"] == "benchmark" else C.HUE[r["kind"]]


def draw_c(fig, x0, y0):
    """Variance explained. The model names share the heatmap's predictor-name column."""
    ay = y0 + BELOW
    ax = C.dot_axes(fig, x0 + A_GUTTER, ay, C1_W, CD_AX_H, C_ROWS, (-0.4, 11.0), [0, 5, 10], ["0", "5", "10"],
                    "Adjusted ΔR² (%)")
    ax.spines["bottom"].set_bounds(0, 11.0)
    for r, y in C_ROWS:     # the eight outcomes, pale, behind the mean
        v = points.loc[points["model"] == r["model"], "adj_delta_r2"]
        ax.plot(v, [y] * len(v), ls="none", marker="o", ms=2.6, mfc=C.pale(row_color(r), 0.55), mec="none",
                zorder=2.5)
    C.estimates(ax, C_ROWS, "mean_adj_delta_r2", "min_adj_delta_r2", "max_adj_delta_r2", color=row_color, caps=False)
    ax = C.dot_axes(fig, x0 + A_GUTTER + C1_W + C_COLGAP, ay, C2_W, CD_AX_H, C_ROWS, (-0.012, 0.26), [0, 0.1, 0.2],
                    ["0", ".10", ".20"], "Pillai’s trace")
    ax.spines["bottom"].set_bounds(0, 0.26)
    C.estimates(ax, C_ROWS, "pillai_partial", color=row_color)
    C.row_names(fig, C_ROWS, [], x0 + C.LEFT, x0 + A_GUTTER - C.LABEL_GAP, ay,
                name=lambda r: r["label"][0].upper() + r["label"][1:])
    for cx, subheader in ((x0 + A_GUTTER + C1_W / 2, "Individual outcomes"),
                          (x0 + A_GUTTER + C1_W + C_COLGAP + C2_W / 2, "All outcomes jointly")):
        C.text_mm(fig, cx, ay + CD_AX_H + 1.3, subheader, fontsize=fs.FONT["label"], ha="center", va="baseline",
                  color=C.INK)
    C.panel_label(fig, x0 + C.LEFT, y0 + H_ROW2 - 3.4, "c", "Variance explained in adult outcomes")


def draw_d(fig, x0, y0, ax_w):
    """The four adversity-by-diagnosis groups, then the classification that pools three of them."""
    ay = y0 + BELOW
    ax = C.dot_axes(fig, x0 + D_GUTTER, ay, ax_w, CD_AX_H, D_ROWS, (-0.5, 0.4), [-0.4, -0.2, 0, 0.2, 0.4],
                    ["−0.4", "−0.2", "0", "0.2", "0.4"], "Adult functioning (SD)", zero=0)
    C.estimates(ax, D_ROWS, "mean", "lo", "hi",
                color=lambda r: C.INK if r["family"] == "Four groups" else C.HUE["Adversity x diagnosis"])
    C.row_names(fig, D_ROWS, D_HEADS, x0 + 0.8, x0 + D_GUTTER - C.LABEL_GAP, ay, name=lambda r: r["name"],
                head_ha="right")
    C.panel_label(fig, x0 + 0.8, y0 + H_ROW2 - 3.4, "d", "Adult functioning by adversity and diagnosis")


# ---- layout: (a) and (b) on top; (c) and (d) below ---------------------------------------
H_ROW1 = A_BOTTOM + 10 * CELL + A_COLLAB + A_GROUP + LABEL_BAND
GRID_RIGHT = A_GUTTER + 10 * CELL + 2 * A_GAP
NAMES_RIGHT = max(GRID_RIGHT - CELL / 2 + 12.6, GRID_RIGHT - CELL + A_LEAN + 12.4)   # right edge of the leaning names
B_X = NAMES_RIGHT + 1.0 + B_LEFT
B_SIZE = FIG_WIDTH - 2.5 - B_X
ROW_GAP = 2.0
H = H_ROW1 + ROW_GAP + H_ROW2
D_X0 = A_GUTTER + C1_W + C_COLGAP + C2_W + 5.0
D_AX_W = FIG_WIDTH - 2.5 - D_X0 - D_GUTTER          # the axes of (d) end where the axes of (b) end

assert abs(H - 134.0) < 0.05, H
fig = C.new_figure(FIG_WIDTH, H)
draw_a(fig, 0.0, H_ROW2 + ROW_GAP)
draw_b(fig, NAMES_RIGHT + 1.0, H, B_X, B_SIZE)
draw_c(fig, 0.0, 0.0)
draw_d(fig, D_X0, 0.0, D_AX_W)
C.save(fig, "Figure2")
