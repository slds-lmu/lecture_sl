@AGENTS.md
@AGENTS.d/rules-slides.md
@AGENTS.d/rules-rcode.md
@AGENTS.d/rules-math.md

# lecture_sl — Supervised Learning

Repo-specific notes. The shared rules above came with the old lecture_service setup and were adapted to
the slidemk build; this section is owned by this repo.

## Structure

- `slides/<NN>-<chapter>/<NN>-<topic>.tex` — one slide set ("chunk", deck) per file; the numbers give the
  order (there is no `chapter-order.tex` any more). `chapter.tex` in each chapter folder holds
  `\chaptertitle{...}`, `local/local.tex` the lecture title.
- `slides/<NN>-<chapter>/rsrc/*.R` — scripts that generate `figure/`; `figure_man/` holds manual figures
- `slides/<NN>-<chapter>/references.bib` — the chapter's references (citation buttons, literature list)
- `exercises/<chapter>/` — Quarto sheets in the exercise template format (lecture_service `exercises-template`;
  rules in `exercises/README.md`), `make` via `exercises/quarto.mk`. `<chapter>` is the slides chapter name.
  Converted so far: `cod/cod_1`. Ask before converting or restructuring a sheet. Their math macros are in
  `exercises/_lecture/latex-math-combined.qmd` (where `exercises/README.md` says `latex-math/combined.qmd`;
  see `CONTRIBUTING.md`, "Exercises and cheatsheets").
- `exercises/<chapter>-tex/` — Rnw exercises (`ex_*`, `sol_*`, `ic_*` for in-class sheets), build with `make`
  (see `exercises/chapter.mk`); home sheets move to `exercises/<chapter>/` when converted
- `exercises/<chapter>-quarto/inserted/` — built outputs of the older Quarto sheets, kept only because the course
  website links them; their sources are in `attic/exercises-pre-template/`
- `quizzes/` — Particify quizzes: YAML source per chapter, generated import files per quiz set,
  see `quizzes/README.md`. Edit only the YAML, then run `make` in `quizzes/`.
  To rework a chapter's quiz, follow the skill `/quiz-review`.
- `slides-pdf/`, `exercises-pdf/` — compiled PDFs, committed to git. Deck PDFs are
  `slides-pdf/<NN>-<chapter>/<NN>-<chapter>-<NN>-<topic>.pdf`: keep the chapter prefix (the course
  website downloads PDFs under their bare file name, so names from different chapters would collide).
- `slidemk/`, `latexmkrc` — read-only copy of the central style and macros for Overleaf; never edit
- `attic/` — parked material, do not touch unless asked

## Build commands

Slides build with `slidemk`, the central build in
[`lecture_service_2`](https://github.com/slds-lmu/lecture_service_2) (put its `bin/` on `PATH`). Output goes
to `build/` (ignored by git).

- `slidemk` in the repo root builds every deck and the chapter literature; in `slides/<NN>-<chapter>/`
  that chapter; `slidemk slides/<NN>-<chapter>/<NN>-<topic>.tex` one deck. `slidemk -c` removes `build/`.
- `slidemk --bundle <all|NN-chapter|name>`: one PDF of several decks (`build/bundles/`).
- `slidemk --release`: build, then copy deck and literature PDFs to `slides-pdf/` (names above).
- R scripts, in `slides/<NN>-<chapter>/rsrc/`: run each with `Rscript <name>.R` from that folder (it writes
  to `../figure/`). The per-chapter `make all`/`make deps` (lese) went away with the old build.
- On Overleaf: open the deck and recompile (see `README.md`, "Overleaf").
- CI: `slide-check` builds all decks and bundles on PRs and on pushes to `main`; status page
  https://slds-lmu.github.io/lecture_sl/.

