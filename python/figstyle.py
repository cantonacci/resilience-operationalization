"""House style for the figures: type sizes, the millimeter unit, and the matplotlib style sheet.

Figures are built at their printed size (89 mm or 183 mm wide) in a sans-serif face, with 7 pt
axis labels, 6 pt tick labels, 8 pt bold panel letters, 0.6 pt axes, and text kept editable in
the PDF. The rules themselves are in nature.mplstyle, in the same folder.
"""
import os
import warnings

import matplotlib as mpl
import matplotlib.pyplot as plt

MM = 1.0 / 25.4                 # multiply a length in millimeters by MM to get inches
WIDTH_SINGLE = 89.0             # mm, single column
WIDTH_DOUBLE = 183.0            # mm, double column

FONT_STACK = ["Arial", "Helvetica", "Liberation Sans"]
FONT = {
    "label": 7.0,    # axis labels and panel titles
    "tick": 6.0,     # tick labels and row labels
    "legend": 6.0,   # key text
    "panel": 8.0,    # panel letters, bold
}

_STYLE_PATH = os.path.join(os.path.dirname(os.path.abspath(__file__)), "nature.mplstyle")


def set_style():
    """Apply the style sheet. Call once, before any figure is created."""
    plt.style.use(_STYLE_PATH)
    available = {font.name for font in mpl.font_manager.fontManager.ttflist}
    if not any(name in available for name in FONT_STACK):
        warnings.warn("None of Arial, Helvetica, or Liberation Sans is installed; matplotlib will "
                      "substitute its default face and the figures will differ from the published ones.")
