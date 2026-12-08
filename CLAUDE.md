@AGENTS.md
@AGENTS.d/rules-slides.md
@AGENTS.d/rules-rcode.md
@AGENTS.d/rules-math.md

# lecture_sl — Supervised Learning

Repo-specific notes. The shared rules above come from lecture_service; this section is owned by this repo.

## Structure

- `slides/<chapter>/slides-<chapter>-<topic>.tex` — one slide set ("chunk") per file
- `slides/<chapter>/rsrc/*.R` — scripts that generate `figure/`; `figure_man/` holds manual figures
- `slides/<chapter>/chapter-order.tex`, `slides-order.txt` — chapter order (may be outdated, check against existing files)
- `exercises/<chapter>/` — Quarto sheets in the exercise template format (lecture_service `exercises-template`;
  rules in `exercises/README.md`), `make` via `exercises/quarto.mk`. `<chapter>` is the slides chapter name.
  Converted so far: `cod/cod_1`. Ask before converting or restructuring a sheet.
- `exercises/<chapter>-tex/` — Rnw exercises (`ex_*`, `sol_*`, `ic_*` for in-class sheets), build with `make`
  (see `exercises/chapter.mk`); home sheets move to `exercises/<chapter>/` when converted
- `exercises/<chapter>-quarto/inserted/` — built outputs of the older Quarto sheets, kept only because the course
  website links them; their sources are in `attic/exercises-pre-template/`
- `quizzes/` — Particify quizzes: YAML source per chapter, generated import files per quiz set,
  see `quizzes/README.md`. Edit only the YAML, then run `make` in `quizzes/`.
  To rework a chapter's quiz, follow the skill `/quiz-review`.
- `slides-pdf/`, `exercises-pdf/` — compiled PDFs, committed to git
- `attic/` — parked material, do not touch unless asked

## Build commands

- Slides, in `slides/<chapter>/`: `make slides` (compile), `make release` (compile + literature + copy to `slides-pdf/`),
  `make texclean`, `make check-files-missing`, `make audit`. Run `make help` for all targets.
- R scripts, in `slides/<chapter>/rsrc/`: `make all` (runs all scripts via the `lese` R package), `make deps`.
- Repo root: `make slides` (all chapters), `make update-service`, `make update-latex-math`, `make help`.

