# AGENTS.md — SLDS lecture repos

Shared rules for all SLDS lecture repositories (slides, exercises, R scripts).
Detailed rules live in `AGENTS.d/`:

- LaTeX slides: `AGENTS.d/rules-slides.md`
- R scripts in `slides/<NN>-<chapter>/rsrc/`: `AGENTS.d/rules-rcode.md`
- Math notation: `AGENTS.d/rules-math.md`

Read the relevant file before working on that kind of content.

## Shared files — do not edit here

- The slide style and the `latex-math` macros are central: `style/` and `latex-math/` in
  [`lecture_service_2`](https://github.com/slds-lmu/lecture_service_2), shared by all SLDS lectures.
  `slidemk/` in this repo is a read-only copy for Overleaf (the `sync-slidemk` workflow refreshes it),
  and the root `latexmkrc` puts it on LaTeX's search path: never edit either. Propose style or macro
  changes in `lecture_service_2` instead.
- Use the `latex-math` macros for notation (`slidemk/latex-math/*.tex` shows them). If a frequently
  used expression is missing, say so and propose adding it to `lecture_service_2`; do not define
  ad-hoc local macros.
- There is no lecture-local slide preamble or `latex-math/`; the local `style/` only holds the
  exercise and cheatsheet preambles.

## Working style

- Change only what the task asks for. Keep diffs small and reviewable.
- Do not regenerate or commit PDFs (`slides-pdf/`, `exercises-pdf/`) unless asked.
- After editing slides, compile the affected deck (`slidemk slides/<NN>-<chapter>/<NN>-<topic>.tex`,
  see `CLAUDE.md`) and check its log (`build/slides/<NN>-<chapter>/<NN>-<topic>.log`) for errors and
  overfull boxes.
- After editing an R script, run it and check that the expected figure in `figure/` is produced.
- Never stage files with `git add .`; add the files you changed explicitly.
- If something is unclear (content, notation, which exercise group), ask instead of guessing.
