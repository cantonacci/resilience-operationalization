# Full pipeline: R analyses, then the Python figures and supplementary tables.
#   make            run everything
#   make analysis   R analyses only (tables and figure inputs)
#   make figures    Figures 1-2 and S1-S3 (requires `make analysis`)
#   make tables     Supplementary Tables S1-S7 (requires `make analysis`)

RSCRIPT ?= Rscript
PYTHON  ?= python3

.PHONY: all analysis figures tables

all: analysis figures tables

analysis:
	$(RSCRIPT) run_all.R

figures:
	$(PYTHON) python/fig1.py
	$(PYTHON) python/fig2.py
	$(PYTHON) python/figS1_agreement.py
	$(PYTHON) python/figS2_peer_victimization.py
	$(PYTHON) python/figS3_variance_explained.py

tables:
	$(PYTHON) python/tables_S1_S4.py
	$(PYTHON) python/tables_S5_S7.py
