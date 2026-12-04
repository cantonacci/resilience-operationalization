"""Paths for the figure and table scripts, read from config/config.yml.

Paths in the configuration file are absolute or relative to the repository root.
"""
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[1]
CONFIG_FILE = ROOT / "config" / "config.yml"


def _resolve(path):
    path = Path(str(path)).expanduser()
    return path if path.is_absolute() else ROOT / path


if not CONFIG_FILE.exists():
    raise SystemExit("config/config.yml not found. Copy config/config.example.yml to config/config.yml "
                     "and set the paths.")
with open(CONFIG_FILE) as handle:
    _config = yaml.safe_load(handle)

OUTPUT_DIR = _resolve(_config["output_dir"])
FIGURE_DIR = _resolve(_config["figure_dir"])
TABLE_DIR = OUTPUT_DIR / "tables"                         # result tables written by run_all.R
FIGURE_INPUT_DIR = OUTPUT_DIR / "figure_inputs"           # one file per figure panel, written by run_all.R
SUPPLEMENT_DIR = OUTPUT_DIR / "supplementary_tables"      # formatted Tables S1-S7
