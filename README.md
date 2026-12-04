# Operationalizing Resilience to Early Adversity

Analysis code for "Operationalizing Resilience to Early Adversity: Implications for Childhood Predictors and Adult Functioning" (Antonacci, Borchers, Giampetruzzi, Copeland & Gotlib; manuscript submitted — citation to be added on publication).

Using the Great Smoky Mountains Study (GSMS; N = 1,323, assessed from ages 9 to 30), the study compares ten operationalizations of resilience: their prevalence, agreement, and composition, their associations with ten childhood predictors, and how well they predict eight indices of adult functioning. Nine of the ten scores are computed from the same childhood measures of adversity, symptoms, and diagnosis; the tenth is the classification published in this cohort by Copeland et al. (2023).

This repository contains **code only**. It contains no GSMS data, no participant-level derived data, and no result tables or figures; all of these are written to directories that are not tracked by git.

---

## Requirements

- **R 4.4.2.** Package versions are pinned in `renv.lock` (survey 4.4-8, haven 2.5.5, janitor 2.2.1, dplyr 1.1.4, tidyr 1.3.1, purrr 1.1.0, tibble 3.3.0, readr 2.1.5, effectsize 1.0.1, yaml 2.3.10). `sessionInfo.txt` records the session that produced the reported results.
- **Python 3.11.7.** Package versions are pinned in `requirements.txt` (Matplotlib 3.10.0, NumPy 1.26.4, pandas 2.3.3, python-docx 1.2.0, PyYAML 6.0.2).
- **Arial** (or Helvetica) for the figures.

```bash
Rscript -e 'install.packages("renv"); renv::restore()'      # R packages, from renv.lock

python -m venv .venv && source .venv/bin/activate           # Python packages
pip install -r requirements.txt
```

---

## Data access

The GSMS datasets analyzed in this study are not publicly available because of participant privacy, institutional review board restrictions, and agreements protecting the confidentiality of rural and tribal study communities. De-identified data may be available from the GSMS principal investigators (Duke University Center for Child and Family Policy; <https://childandfamilypolicy.duke.edu/signature-programs/gsms/>) upon reasonable request and execution of an approved Data Use Agreement.

The pipeline reads five SAS files from the configured data directory: `gotlibchild.sas7bdat`, `gotlib.sas7bdat`, `riskfactors.sas7bdat`, `gotlib2.sas7bdat`, and `adult30.sas7bdat`.

---

## Configuration

All paths are set in one file, read by both the R and the Python code:

```bash
cp config/config.example.yml config/config.yml      # then edit config/config.yml
```

| Key | Contents |
|---|---|
| `data_dir` | directory holding the GSMS data files |
| `output_dir` | result tables, figure inputs, formatted supplementary tables |
| `figure_dir` | rendered figures |

Paths are absolute or relative to the repository root. `config/config.yml` is not tracked by git.

---

## Running the analyses

From the repository root:

```bash
make              # R analyses, then figures and supplementary tables
```

or step by step:

```bash
Rscript run_all.R         # all analyses: <output_dir>/tables and <output_dir>/figure_inputs
make figures              # Figures 1-2 and S1-S3: <figure_dir>
make tables               # Supplementary Tables S1-S7: <output_dir>/supplementary_tables
```

Figures 1 and 2 in the manuscript were finished by hand in Adobe Illustrator from the output of `python/fig1.py` and `python/fig2.py`; the data shown are identical.

`run_all.R` sources the numbered scripts in order in one session (about 1 minute). Interpreters other than `Rscript` and `python3` are set with `make RSCRIPT=... PYTHON=...`. The only use of random numbers is the Rao–Wu bootstrap in `R/06_difference_tests.R`, which sets its seed (20261203) before each set of replicate weights is drawn.

---

## Scripts and the outputs they produce

| Script | Manuscript and supplement outputs |
|---|---|
| `R/01_build_data.R` | Analytic sample and measures (Methods: Participants; Measures) |
| `R/02_score_resilience.R` | The ten resilience scores (Table 1; Supplementary Methods: Residual-Based Scores) |
| `R/03_sample_description.R` | Table 2 (sample characteristics); Table S3; assessments completed, adult follow-up, and outcome intercorrelations reported in Methods |
| `R/04_prevalence_agreement_composition.R` | Table 2 (classified as resilient); Table S5; prevalence, κ, and composition results (Figures 1b–c, S1) |
| `R/05_associations.R` | The 180 associations of scores with predictors and adult outcomes (Figures 2a–b, S2); Table S4; variance in associations explained by score composition |
| `R/06_difference_tests.R` | Differences between operationalizations (Δβ, Rao–Wu bootstrap) |
| `R/07_moderation.R` | Moderation of the adversity–symptom association |
| `R/08_adult_outcomes.R` | Adjusted ΔR², partial Pillai's trace, and joint Wald tests (Figures 2c, S3; Table S6); four-group versus binary classification (Figure 2d) |
| `R/09_adversity_count_ses.R` | Tables S1–S2; analyses with socioeconomic indicators removed from the adversity count |
| `R/10_assessment_count_sensitivity.R` | Adjustment for the number of childhood assessments |
| `R/11_threshold_sensitivity.R` | Table S7 (adversity threshold of the 2×2 classifications) |
| `R/12_copeland_reproduction.R` | Reproduction of the Copeland classification |
| `R/13_figure_inputs.R` | One input file per figure panel |
| `python/fig1.py`, `python/fig2.py` | Figures 1 and 2 |
| `python/figS1_agreement.py`, `python/figS2_peer_victimization.py`, `python/figS3_variance_explained.py` | Figures S1–S3 |
| `python/tables_S1_S4.py`, `python/tables_S5_S7.py` | Supplementary Tables S1–S7 (Word and CSV) |

---

## Repository structure

```
resilience-operationalization/
├── run_all.R                 # runs the R pipeline in order
├── Makefile                  # full pipeline: R, then figures and tables
├── config/
│   └── config.example.yml    # template for config/config.yml (paths)
├── R/
│   ├── functions.R           # configuration, data access, shared estimators
│   └── 01_ ... 13_*.R        # numbered analysis scripts (table above)
├── python/
│   ├── paths.py              # reads config/config.yml
│   ├── figstyle.py           # figure style module
│   ├── nature.mplstyle       # matplotlib style sheet
│   ├── figure_common.py      # shared drawing functions
│   ├── fig*.py               # one script per figure
│   ├── tables_common.py      # shared table formatting
│   └── tables_S*.py          # supplementary tables
├── renv.lock                 # pinned R environment
├── requirements.txt          # pinned Python environment
├── sessionInfo.txt           # R session that produced the reported results
├── LICENSE
└── README.md
```

---

## License

Released under the MIT License. See [`LICENSE`](LICENSE) for details.

---

## Contact

Chase Antonacci — cantonac@stanford.edu
[Stanford Neurodevelopment, Affect, and Psychopathology Lab](https://snaplab.stanford.edu/) (PI: Gotlib), Department of Psychology, Stanford University
