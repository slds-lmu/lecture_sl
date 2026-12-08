# Targets for all exercise sheets of the lecture; run them in exercises/.
# Synced from lecture_service (exercises-template/, see README.md); don't edit it here.
# The targets of a single chapter are in quarto.mk (e.g. make -C trees all).

.PHONY: help all new-sheet deps check update

# chapter folders: those whose Makefile includes quarto.mk (not data/, *-tex/, ...)
CHAPTERS := $(patsubst %/Makefile,%,$(shell grep -l 'quarto\.mk' */Makefile 2> /dev/null))

# GitHub repo and default branch of the lecture, for the notebook links of a new sheet
REPO = $(or $(shell basename -s .git "$$(git remote get-url origin 2> /dev/null)"),$(notdir $(abspath ..)))
BRANCH = $(or $(shell git symbolic-ref --short refs/remotes/origin/HEAD 2> /dev/null | cut -d/ -f2-),main)

help:
	@echo "Targets for all exercise sheets (run in exercises/):"
	@echo "  all        build the committed outputs of every chapter, one after the other"
	@echo "             (in a single chapter: make -C <chapter> all, see quarto.mk)"
	@echo "  new-sheet  create a sheet and its notebooks from _quarto/example/:"
	@echo "             make new-sheet chapter=<chapter> sheet=<sheet>"
	@echo "  deps       install the missing R packages the sheets need to render"
	@echo "  check      render check as in CI: [chapters=\"<changed entries of exercises/>\"], default all chapters"
	@echo "  update     update the shared files from lecture_service: [branch=main]"
	@echo "See README.md for the rules and details."

# one chapter after the other: they share ../.quarto, which clean deletes
all:
	@for dir in $(CHAPTERS); do \
		echo "== $$dir"; \
		"$(MAKE)" -C "$$dir" all || exit 1; \
	done

# copies the example sheet and its notebooks, with the names of the new sheet filled in
new-sheet:
	@if [ -z "$(chapter)" ] || [ -z "$(sheet)" ]; then \
		echo "usage: make new-sheet chapter=<chapter> sheet=<sheet>"; exit 1; \
	fi
	@for file in $(sheet).qmd sol_$(sheet)_R.ipynb sol_$(sheet)_py.ipynb; do \
		if [ -e "$(chapter)/$$file" ]; then echo "$(chapter)/$$file exists already, nothing was created"; exit 1; fi; \
	done
	@mkdir -p "$(chapter)"
	@[ -e "$(chapter)/Makefile" ] || echo "include ../quarto.mk" > "$(chapter)/Makefile"
	@grep -q 'quarto\.mk' "$(chapter)/Makefile" || echo "warning: $(chapter)/Makefile doesn't include ../quarto.mk, so make can't build the sheet there"
	@sed -e 's|lecture_example/blob/main/exercises/example/|$(REPO)/blob/$(BRANCH)/exercises/$(chapter)/|' \
		-e 's|sol_example_|sol_$(sheet)_|g' _quarto/example/example.qmd > "$(chapter)/$(sheet).qmd"
	@cp _quarto/example/sol_example_R.ipynb "$(chapter)/sol_$(sheet)_R.ipynb"
	@cp _quarto/example/sol_example_py.ipynb "$(chapter)/sol_$(sheet)_py.ipynb"
	@echo "created $(chapter)/$(sheet).qmd, sol_$(sheet)_R.ipynb, sol_$(sheet)_py.ipynb; notebook links (check repo and branch):"; grep 'url:' "$(chapter)/$(sheet).qmd"

deps:
	Rscript _quarto/deps.R

# make check [chapters="<entries>"]: the changed top-level entries of exercises/ (CI: those of
# the pull request, plus latex-math). A shared entry among them checks every chapter; otherwise
# the chapters among them are checked (none if e.g. only legacy folders changed). Without
# chapters=, every chapter.
SHARED := _quarto _quarto.yml _lecture.yml _lecture quarto.mk Makefile data latex-math
CHECKED = $(if $(strip $(chapters)),$(if $(filter $(SHARED),$(chapters)),$(CHAPTERS),$(filter $(CHAPTERS),$(chapters))),$(CHAPTERS))

# Renders the outputs of these chapters and fails if a render fails (also: a formula with a
# command MathJax doesn't know, filters.lua), an exercise PDF has a "Solution" label, i.e. a
# solution block the exercise profile didn't remove, a PDF shows Jupyter's placeholder for an
# HTML-only output (a widget), or text runs into the right margin of a PDF (_quarto/margins.awk:
# long inline code or formulas, formulas or tables wider than the line; reported for all
# sheets of the chapter). -layout keeps the label on a line of its own (Xpdf's pdftotext, e.g.
# in Git for Windows, joins lines).
check:
	@command -v pdftotext > /dev/null || { echo "make check needs pdftotext (poppler or Xpdf)"; exit 1; }
	@if [ -z "$(strip $(CHAPTERS))" ]; then echo "no chapter with Quarto sheets yet (folder whose Makefile includes quarto.mk): nothing checked"; \
	elif [ -z "$(strip $(CHECKED))" ]; then echo "no chapter to check (changed: $(chapters))"; fi
	@for dir in $(CHECKED); do \
		echo "== $$dir"; \
		"$(MAKE)" -C "$$dir" expdf solhtml solpdf clean || { "$(MAKE)" -C "$$dir" clean; exit 1; }; \
		for sheet in "$$dir"/*.qmd; do pdf="$${sheet%.qmd}_ex.pdf"; all="$${sheet%.qmd}_all.pdf"; \
			if pdftotext -layout "$$pdf" - | grep -qxE '[[:space:]]*Solution[[:space:]]*'; then \
				echo "FAILED: $$pdf contains a \"Solution\" label: a solution block in the exercise PDF"; exit 1; \
			fi; \
			if pdftotext "$$all" - | grep -qE 'Unable to display output for mime type|<IPython\.core\.display\.'; then \
				echo "FAILED: $$all shows a notebook output the PDF can't display (HTML/JavaScript only): use a static plot"; exit 1; \
			fi; \
			for p in "$$pdf" "$$all"; do \
				pdftotext -bbox "$$p" - | awk -v pdf="$$p" -f _quarto/margins.awk || margin=1; \
			done; \
		done; \
		[ -z "$$margin" ] || { echo "split long formulas over lines, shorten inline code (README: Math, Code)"; exit 1; }; \
	done

update:
	cd .. && bash exercises/_quarto/update-exercises.sh $(branch)
