"""Shared drawing rules for the figures.

Every plotted value is read from <output_dir>/figure_inputs/*.csv, written by run_all.R.
Figures are built at print size with axes placed in millimeters, and saved as a vector PDF
(editable text) and a 600 dpi PNG in <figure_dir>.
"""
import matplotlib
matplotlib.use("Agg")   # fixed canvas size, independent of the display
import matplotlib.pyplot as plt
import pandas as pd
from matplotlib.colors import to_rgb

import figstyle as fs
from paths import FIGURE_DIR, FIGURE_INPUT_DIR

fs.set_style()
MM = fs.MM

# ---- color -------------------------------------------------------------------
INK, REFLINE = "#222222", "#555555"
# One hue per approach; none is blue or red, so the hues stay apart from the red-blue heatmap.
HUE = {"Adversity x diagnosis": "#A86800", "Residual": "#782087", "Absence of diagnosis": "#3E8E55"}
# Heatmap scale: muted blue, warm off-white midpoint, muted red.
HEAT = ["#316DA6", "#6798C0", "#A8C4DB", "#DAE5ED", "#F6F1E7", "#F3D8CB", "#E7AA94", "#D4705F", "#BA403A"]


def darker(color, k=0.62):
    """The thin darker edge used on every square marker."""
    return tuple(c * k for c in to_rgb(color))


def pale(color, mix):
    """The color mixed toward white; `mix` is the share of white."""
    return tuple(c + (1 - c) * mix for c in to_rgb(color))


# ---- approaches and score names -------------------------------------------------
# Approaches run from most to least weight on adversity; within an approach, scores keep the
# order of score_order.csv.
GROUPS = ["Adversity x diagnosis", "Residual", "Absence of diagnosis"]
GROUP_LABEL = {"Adversity x diagnosis": "Adversity × diagnosis", "Residual": "Residual",
               "Absence of diagnosis": "Absence of diagnosis"}
# Score names shortened within their approach (the approach name carries the rest).
SHORT = {
    "A3_2x2_w1": "Wave-1 2×2", "A2_2x2_cum": "Whole-childhood 2×2", "A1_copeland": "Copeland classification",
    "R4_resid_anchored_bin": "Anchored, dichotomized", "R3_resid_anchored": "Anchored",
    "R5_resid_cumulative": "Whole-childhood", "R1_resid": "Wave-1", "R2_resid_bin": "Wave-1, dichotomized",
    "N2_nodx_w1": "Wave-1", "N1_nodx_cum": "Whole-childhood",
}

# ---- mark weights ------------------------------------------------------------------
MS = 4.4        # pt, filled square for an estimate
CI_LW = 0.9     # pt, interval
REF_LW = 0.6    # pt, zero and identity lines (dashed, dark gray)
GROUP_PT = 6.5  # pt, approach names: bold, half a point larger than row labels
CAP = 0.60      # mm, half-length of an interval end cap
DOT = 2.4       # pt, small round marker for an individual value
DASH = (0, (3, 2))

LEFT = 1.5          # mm, left edge shared by panel letters, approach names and the longest row label
LABEL_GAP = 1.4     # mm between a right-aligned row label and its axis
PITCH, HEAD, GROUP_GAP = 2.4, 3.2, 2.4   # mm: row pitch, approach-name line, extra gap between approaches


def read(name):
    return pd.read_csv(FIGURE_INPUT_DIR / f"{name}.csv")


_order = read("score_order").set_index("spec")["order"]


def grouped(df):
    """Rows of df (one per score) sorted by approach, then by score_order.csv within each approach."""
    df = df.assign(_o=df["spec"].map(_order), _g=df["family"].map(GROUPS.index))
    return df.sort_values(["_g", "_o"]).drop(columns=["_o", "_g"])


def new_figure(width_mm, height_mm):
    fig = plt.figure(figsize=(width_mm * MM, height_mm * MM))
    fig.set_layout_engine("none")
    return fig


def axes_mm(fig, left, bottom, width, height, **kw):
    """Axes at a fixed position in millimeters from the figure's bottom-left corner."""
    w, h = fig.get_size_inches() / MM
    return fig.add_axes([left / w, bottom / h, width / w, height / h], **kw)


def text_mm(fig, x, y, s, **kw):
    w, h = fig.get_size_inches() / MM
    return fig.text(x / w, y / h, s, **kw)


def panel_label(fig, x, y_base, letter, title):
    """Bold 8 pt letter followed by a short title in 7 pt regular, on one baseline."""
    text_mm(fig, x, y_base, letter, fontsize=fs.FONT["panel"], fontweight="bold", va="baseline", ha="left", color=INK)
    text_mm(fig, x + 3.6, y_base, title, fontsize=fs.FONT["label"], va="baseline", ha="left", color=INK)


def stack_rows(d, pitch=PITCH, head=HEAD, gap=GROUP_GAP, groups=GROUPS):
    """Vertical layout of a dot plot. Returns ([(record, y)], [(group, y)], axes height), with y in
    mm from the bottom of the axes. Rows are stacked under the name of their group (column
    `family`); with groups=None the rows are taken in the order given, without group names."""
    y, rows, heads = 0.0, [], []
    if groups is not None:
        for g in groups:
            sub = d[d["family"] == g]
            if sub.empty:
                continue
            if heads:
                y += gap
            heads.append((g, y + head / 2)); y += head
            for _, r in sub.iterrows():
                rows.append((r, y + pitch / 2)); y += pitch
    else:
        for _, r in d.iterrows():
            rows.append((r, y + pitch / 2)); y += pitch
    y += 0.6
    return [(r, y - yy) for r, yy in rows], [(g, y - yy) for g, yy in heads], y


def estimates(ax, rows, value, lo=None, hi=None, color=lambda r: HUE[r["family"]], caps=True):
    """Filled square for each estimate, with a capped line for a confidence interval or an uncapped
    line when lo and hi are a range."""
    for r, y in rows:
        col = color(r)
        if lo is not None:
            ax.plot([r[lo], r[hi]], [y, y], color=col, lw=CI_LW, solid_capstyle="butt", zorder=2)
            if caps:
                for xv in (r[lo], r[hi]):
                    ax.plot([xv, xv], [y - CAP, y + CAP], color=col, lw=CI_LW, solid_capstyle="butt", zorder=2)
        ax.plot([r[value]], [y], marker="s", ms=MS, mfc=col, mec=darker(col), mew=0.5, ls="none", zorder=3)


def dot_axes(fig, x, y, w, h, rows, xlim, ticks, ticklabels, xlabel, zero=None):
    """One column of a stacked dot plot: left and bottom spines and a tick for every row."""
    ax = axes_mm(fig, x, y, w, h)
    ax.set_xlim(*xlim); ax.set_ylim(0, h)
    if zero is not None:
        ax.plot([zero, zero], [0, h], color=REFLINE, lw=REF_LW, ls=DASH, zorder=1)
    ax.set_yticks([yy for _, yy in rows]); ax.set_yticklabels([]); ax.tick_params(axis="y", length=1.8)
    ax.set_xticks(ticks); ax.set_xticklabels(ticklabels)
    ax.set_xlabel(xlabel, labelpad=2.0)
    return ax


def row_names(fig, rows, heads, x_left, x_right, y_axes, name=lambda r: SHORT[r["spec"]], head_ha="left"):
    """Row labels right-aligned at x_right (mm). Bold group names are left-aligned at x_left or,
    with head_ha="right", right-aligned at x_right so that each sits directly above its rows."""
    for r, y in rows:
        text_mm(fig, x_right, y_axes + y, name(r), ha="right", va="center", fontsize=fs.FONT["tick"], color=INK)
    for g, y in heads:
        text_mm(fig, x_right if head_ha == "right" else x_left, y_axes + y - 0.3, GROUP_LABEL.get(g, g),
                ha=head_ha, va="center", fontsize=GROUP_PT, fontweight="bold", color=INK)


def save(fig, name):
    """Vector PDF with editable text and a 600 dpi PNG, at exactly the size the figure was built."""
    FIGURE_DIR.mkdir(parents=True, exist_ok=True)
    for ext in (".pdf", ".png"):
        fig.savefig(FIGURE_DIR / f"{name}{ext}", dpi=600, transparent=False, facecolor="white")
    w, h = fig.get_size_inches() / MM
    print(f"{name}: {w:.1f} x {h:.1f} mm -> {FIGURE_DIR}")
    plt.close(fig)
