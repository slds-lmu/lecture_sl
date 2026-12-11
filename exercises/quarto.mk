# Build targets of one chapter folder, included by its Makefile (`include ../quarto.mk`).
# Synced from lecture_service (exercises-template/, see README.md); don't edit it here.

.PHONY: all solhtml solpdf exhtml expdf clean copy-all notebooks

# The targets share ../.quarto (deleted by clean) and must run in the given order.
.NOTPARALLEL:

SHEETS := $(wildcard *.qmd)
# not the sol_*.out.ipynb that an interrupted render leaves behind (clean deletes them)
NOTEBOOKS := $(sort $(filter-out %.out.ipynb,$(wildcard sol_*.ipynb)))
JUPYTER ?= jupyter

# the committed outputs: <sheet>.html, <sheet>_ex.pdf, <sheet>_all.pdf
all: expdf solhtml solpdf clean copy-all

# every loop stops at the first failed render (|| exit 1), so make reports it;
# compact-html.ts then makes the HTML ~40% smaller (comments in the script)
solhtml:
	for file in $(SHEETS); do \
		quarto render $$file --profile=solution --to html || exit 1; \
	done
	quarto run ../_quarto/compact-html.ts $(SHEETS:.qmd=.html)

solpdf:
	for file in $(SHEETS); do \
		quarto render $$file --profile=solution --to pdf --output "$${file%.qmd}_all.pdf" || exit 1; \
	done

# exercise-only HTML (not committed, not part of all): make exhtml
# --profile=exercise: without solutions, whatever profile the environment sets
# cleans up itself: in "make all exhtml clean", make would skip the second clean
exhtml:
	for file in $(SHEETS); do \
		quarto render $$file --profile=exercise --to html --output "$${file%.qmd}_ex.html" || exit 1; \
	done
	quarto run ../_quarto/compact-html.ts $(SHEETS:.qmd=_ex.html)
	"$(MAKE)" clean

expdf:
	for file in $(SHEETS); do \
		quarto render $$file --profile=exercise --to pdf --output "$${file%.qmd}_ex.pdf" || exit 1; \
	done

# (<sheet>.tex, .log, .aux: left behind by a failed PDF render)
clean:
	rm -rf *_files
	rm -rf *-preview.html
	rm -rf *.out.ipynb
	rm -rf ../.quarto
	rm -rf *.rmarkdown
	rm -f $(SHEETS:.qmd=.tex) $(SHEETS:.qmd=.log) $(SHEETS:.qmd=.aux)

# only the PDFs of the sheets in this folder (none in a folder without sheets)
copy-all:
	mkdir -p ../../exercises-pdf
	$(if $(SHEETS),cp $(SHEETS:.qmd=_ex.pdf) $(SHEETS:.qmd=_all.pdf) ../../exercises-pdf/)

# run the solution notebooks top to bottom and save them with their outputs, the figures
# as compact 256-color PNGs (_quarto/compact_png.py; README.md#notebooks); needs Jupyter
# with the kernels they declare, and Pillow.
# A kernel that waits for input would make nbconvert wait forever: TORCH_INSTALL=0 stops the
# R package torch (loaded by mlr3verse) from asking whether to download libtorch, and a cell
# that runs longer than 30 minutes (timeout, in seconds) stops with an error.
# One BLAS/OpenMP thread unless set (e.g. make notebooks OMP_NUM_THREADS=4): the exercise data
# are small, and multithreaded BLAS on small matrices made notebooks many times slower (one
# logistic regression: 1.3 s with 1 thread, 45 s with 8); parallel code uses processes
# (n_jobs, future), which this doesn't limit.
notebooks:
	for nb in $(NOTEBOOKS); do \
		TORCH_INSTALL=0 OMP_NUM_THREADS=$${OMP_NUM_THREADS:-1} \
			OPENBLAS_NUM_THREADS=$${OPENBLAS_NUM_THREADS:-1} MKL_NUM_THREADS=$${MKL_NUM_THREADS:-1} \
			$(JUPYTER) nbconvert --to notebook --execute --inplace \
			--ExecutePreprocessor.timeout=1800 --config ../_quarto/compact_png.py $$nb || exit 1; \
	done

# one solution HTML for a quick check, e.g. make classification_1: the same file as
# make solhtml writes (compacted), then clean up
# (terminal rule: only for names with a .qmd file, so a typo is an error)
%:: %.qmd
	quarto render $< --profile=solution --to html
	quarto run ../_quarto/compact-html.ts $*.html
	"$(MAKE)" clean
