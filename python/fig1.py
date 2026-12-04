"""Figure 1. Resilience scores identify different youth and weight adversity and symptoms differently.

(a) Youth at each combination of adversity count and wave-1 symptom count, one facet per approach:
    bubble area is the weighted number of youth, shading is the share classified as resilient, and
    the line is the classification rule.
(b) Each score's weight on adversity (x) and on low symptom burden (y).
(c) Percentage classified as resilient by each dichotomous classification, with 95% CIs.

Inputs   figure_inputs/fig1a_cells.csv, fig1a_guides.csv, fig1b_composition.csv,
         fig1c_prevalence.csv, score_order.csv
Output   <figure_dir>/Figure1.pdf, Figure1.png (183 x 120.2 mm)
Run      python python/fig1.py
"""
import matplotlib.patheffects as pe
import numpy as np
from matplotlib.colors import LinearSegmentedColormap

import figure_common as C
from figure_common import fs

FIG_WIDTH = fs.WIDTH_DOUBLE

# ---- geometry (mm) ----------------------------------------------------------------
LABEL_BAND, BELOW = 5.0, 9.3
A_LEFT, A_GAP, A_AX_H, A_HEAD = 13.0, 4.0, 44.0, 6.6     # panel a: y-axis margin, facet gap, axes height, facet header
A_AX_W = (FIG_WIDTH - A_LEFT - 2 * A_GAP - 2.5) / 3
H_ROW1 = LABEL_BAND + A_HEAD + A_AX_H + BELOW
ROW_GAP = 2.0

# Facets of (a): approach, score, and the column holding the share classified as resilient.
FACETS = [("Adversity x diagnosis", "A3_2x2_w1", "share_2x2"), ("Residual", "R2_resid_bin", "share_residual"),
          ("Absence of diagnosis", "N2_nodx_w1", "share_nodx")]
FACET_NAME = {"A3_2x2_w1": "Wave-1 2×2", "R2_resid_bin": "Dichotomized wave-1 residual",
              "N2_nodx_w1": "Wave-1 no-diagnosis"}
NONE_GRAY = "#D6D6D6"            # a cell in which no youth is classified as resilient
MAX_DIAM, MIN_DIAM = 9.2, 0.9    # pt: bubble diameter of the largest cell, and a floor so every occupied cell shows


def draw_a(fig, x0, y0):
    cells = C.read("fig1a_cells")
    guide = C.read("fig1a_guides").iloc[0]
    w = cells["weight"]
    diam = np.maximum(MAX_DIAM * np.sqrt(w / w.max()), MIN_DIAM)      # area proportional to the weighted number
    order = np.argsort(-w.to_numpy())                                 # large bubbles first, small ones on top
    xs = cells["adversity"].to_numpy(); ys = np.sqrt(cells["symptoms"].to_numpy())
    for j, (group, spec, share_col) in enumerate(FACETS):
        ramp = LinearSegmentedColormap.from_list("share", [NONE_GRAY, C.HUE[group]])
        ax_x = x0 + A_LEFT + j * (A_AX_W + A_GAP)
        ax = C.axes_mm(fig, ax_x, y0 + BELOW, A_AX_W, A_AX_H)
        share = cells[share_col].to_numpy(dtype=float)                # a fraction of the ramp, not a color index
        ax.scatter(xs[order], ys[order], s=(diam.to_numpy()[order]) ** 2, c=ramp(share[order]),
                   marker="o", linewidths=0, zorder=2)
        if spec == "R2_resid_bin":       # youth below the fitted line are classified as resilient
            xx = np.linspace(-0.7, 14.7, 200)
            ax.plot(xx, np.sqrt(np.clip(guide["intercept"] + guide["slope"] * xx, 0, None)), color=C.INK,
                    lw=C.CI_LW, zorder=3)
        if spec == "A3_2x2_w1":          # youth at or above the adversity threshold are exposed
            ax.plot([guide["adversity_threshold"] - 0.5] * 2, [-0.25, 4.75], color=C.INK, lw=C.CI_LW, zorder=3)
        ax.set_xlim(-0.7, 14.7); ax.set_ylim(-0.25, 4.75)
        ax.set_xticks([0, 4, 8, 12]); ax.set_xlabel("Adversity count", labelpad=2.0)
        ax.set_yticks(np.sqrt([0, 1, 4, 9, 16])); ax.set_yticklabels(["0", "1", "4", "9", "16"] if j == 0 else [])
        if j == 0:
            ax.set_ylabel("Wave-1 symptom count (√ scale)", labelpad=1.5)
        top = y0 + BELOW + A_AX_H
        C.text_mm(fig, ax_x, top + 4.1, C.GROUP_LABEL[group], ha="left", va="baseline", fontsize=C.GROUP_PT,
                  fontweight="bold", color=C.INK)
        C.text_mm(fig, ax_x, top + 1.4, FACET_NAME[spec], ha="left", va="baseline", fontsize=fs.FONT["tick"],
                  color=C.INK)
        # small ramp: share of the youth in a cell who are classified as resilient
        rax = C.axes_mm(fig, ax_x + A_AX_W - 16.0, top + 1.7, 9.0, 1.5)
        rax.imshow(np.linspace(0, 1, 64)[None, :], aspect="auto", cmap=ramp, extent=[0, 1, 0, 1]); rax.axis("off")
        C.text_mm(fig, ax_x + A_AX_W - 16.8, top + 2.45, "0", ha="right", va="center", fontsize=5, color=C.INK)
        C.text_mm(fig, ax_x + A_AX_W - 6.2, top + 2.45, "100", ha="left", va="center", fontsize=5, color=C.INK)
        C.text_mm(fig, ax_x + A_AX_W - 11.5, top + 4.1, "% resilient", ha="center", va="baseline",
                  fontsize=fs.FONT["tick"], color=C.INK)
    C.panel_label(fig, x0 + C.LEFT, y0 + H_ROW1 - 3.4, "a", "Children classified as resilient")


composition = C.grouped(C.read("fig1b_composition"))
prevalence = C.grouped(C.read("fig1c_prevalence"))
ROW2_AX_H = 39.0
C_PITCH = (ROW2_AX_H - 0.6 - 3 * C.HEAD - 2 * C.GROUP_GAP) / len(prevalence)   # (c) fills the same axes height as (b)
ROWS, HEADS, AX_H = C.stack_rows(prevalence, pitch=C_PITCH)
H_ROW2 = LABEL_BAND + AX_H + BELOW
H = H_ROW1 + ROW_GAP + H_ROW2
B_LEFT, B_AX_W = 11.0, 66.0
C_GUTTER = 27.2
C_X0 = B_LEFT + B_AX_W + 5.0
C_AX_W = FIG_WIDTH - 2.5 - C_X0 - C_GUTTER
B_XLIM, B_YLIM = (-0.32, 1.15), (-0.05, 1.12)      # the x-range beyond 0.8 holds labels only

# Direct labels for (b). Every label sits to the right of its point at the same distance; four are
# moved up or down so that none touches a marker or another label. The wave-1 and whole-childhood
# residuals nearly coincide, so their labels are stacked to the right of the pair, each joined to
# its marker by a hairline.
LABEL_DX = 2.0
LABEL_DY = {"A2_2x2_cum": 2.4, "R2_resid_bin": -1.2, "N2_nodx_w1": -1.4, "N1_nodx_cum": 2.0}
# score: (label x offset from the marker, label y offset, where the hairline meets the marker), in mm
STACKED = {"R5_resid_cumulative": (4.3, 1.6, (0.78, 0.0)), "R1_resid": (5.2, -0.6, (0.0, -0.78))}
HAIR = dict(color="#555555", lw=0.35, solid_capstyle="butt", zorder=2.5)


def draw_b(fig, x0, y0):
    """One point per score, labeled on its right."""
    ax = C.axes_mm(fig, x0 + B_LEFT, y0 + BELOW, B_AX_W, ROW2_AX_H)
    ax.set_xlim(*B_XLIM); ax.set_ylim(*B_YLIM)
    ax.plot([0, 0], B_YLIM, color=C.REFLINE, lw=C.REF_LW, ls=C.DASH, zorder=1)
    kx = (B_XLIM[1] - B_XLIM[0]) / B_AX_W; ky = (B_YLIM[1] - B_YLIM[0]) / ROW2_AX_H     # data units per mm
    for _, r in composition.iterrows():
        col = C.HUE[r["family"]]
        ax.plot([r["w_adversity"]], [r["w_symptoms"]], marker="s", ms=C.MS, mfc=col, mec=C.darker(col), mew=0.5,
                ls="none", zorder=3)
        if r["spec"] in STACKED:
            dx, dy, (ex, ey) = STACKED[r["spec"]]
            lx, ly = r["w_adversity"] + dx * kx, r["w_symptoms"] + dy * ky
            ax.plot([r["w_adversity"] + ex * kx, lx - 0.5 * kx], [r["w_symptoms"] + ey * ky, ly], **HAIR)
        else:
            lx, ly = r["w_adversity"] + LABEL_DX * kx, r["w_symptoms"] + LABEL_DY.get(r["spec"], 0.0) * ky
        ax.text(lx, ly, C.SHORT[r["spec"]], ha="left", va="center", fontsize=fs.FONT["tick"], color=C.INK, zorder=4,
                path_effects=[pe.withStroke(linewidth=1.6, foreground="white")])   # legible over the zero line
    ax.set_xticks([-0.25, 0, 0.25, 0.5, 0.75]); ax.set_xticklabels(["−0.25", "0", "0.25", "0.50", "0.75"])
    ax.spines["bottom"].set_bounds(B_XLIM[0], 0.80)
    ax.set_yticks([0, 0.25, 0.5, 0.75, 1.0]); ax.set_yticklabels(["0", "0.25", "0.50", "0.75", "1.00"])
    ax.set_xlabel("Weight on adversity (β)", labelpad=2.0, x=(0.24 - B_XLIM[0]) / (B_XLIM[1] - B_XLIM[0]))
    ax.set_ylabel("Weight on low symptoms (β)", labelpad=1.5)
    C.panel_label(fig, x0 + C.LEFT, y0 + H_ROW2 - 3.4, "b", "Score composition")


def draw_c(fig, x0, y0):
    """Prevalence as thin bars from zero, with 95% CIs."""
    ay = y0 + BELOW
    ax = C.dot_axes(fig, x0 + C_GUTTER, ay, C_AX_W, AX_H, ROWS, (0, 100), [0, 25, 50, 75, 100],
                    ["0", "25", "50", "75", "100"], "Classified as resilient (%)")
    for r, y in ROWS:
        col = C.HUE[r["family"]]
        ax.barh(y, r["pct"], height=1.7, left=0, color=C.pale(col, 0.62), edgecolor=col, linewidth=0.6, zorder=2)
        ax.plot([r["lo"], r["hi"]], [y, y], color=col, lw=C.CI_LW, solid_capstyle="butt", zorder=3)
        for xv in (r["lo"], r["hi"]):
            ax.plot([xv, xv], [y - C.CAP, y + C.CAP], color=col, lw=C.CI_LW, solid_capstyle="butt", zorder=3)
    C.row_names(fig, ROWS, HEADS, x0 + 0.8, x0 + C_GUTTER - C.LABEL_GAP, ay, head_ha="right")
    C.panel_label(fig, x0 + 0.8, y0 + H_ROW2 - 3.4, "c", "Prevalence of resilience")


assert abs(H - 120.2) < 0.05, H
fig = C.new_figure(FIG_WIDTH, H)
draw_a(fig, 0.0, H_ROW2 + ROW_GAP)
draw_b(fig, 0.0, 0.0)
draw_c(fig, C_X0, 0.0)
C.save(fig, "Figure1")
