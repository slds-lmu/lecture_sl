---
name: sheet-review
description: Review and fix an exercise or in-class sheet (Rnw) in an SLDS lecture repo before it is handed out - correctness of the solution, notation consistency with the slides, math and style rules, code chunks, compile check. Use when asked to review, check, or prepare an exercise/IC sheet, e.g. "/sheet-review information-theory ic 1".
---

# Review an exercise / in-class sheet

Input: chapter and sheet, e.g. `information-theory ic 1` or a path like `exercises/information-theory-tex/ic_information_theory_1.Rnw`.
If unclear which sheet (ex vs. ic, number), ask.

Scope: **Rnw sheets only** (in `exercises/<chapter>-tex/`). Quarto sheets (`exercises/<chapter>/*.qmd`, older ones in
`exercises/<chapter>-quarto/`) are out of scope; if the user asks for one, say so and ask how to proceed
(target format: `exercises/README.md`).
For home exercises (`ex_`/`sol_`), several chapters also have a Quarto version: ask which version is currently
handed out before reviewing the Rnw one.

## 1. Locate all files

- Wrapper files live in `exercises/<chapter>-tex/`: `ic_<chapter>_<n>.Rnw` (task), `ic_sol_<chapter>_<n>.Rnw` (solution),
  analogously `ex_<chapter>_<n>.Rnw` / `sol_<chapter>_<n>.Rnw`.
- Wrappers only include children via `<<child="ex_rnw/...Rnw">>=`. The actual content is in `exercises/<chapter>-tex/ex_rnw/`.
  Child names do not follow the wrapper type (IC sheets often include `ex_*` children).
- Review and edit **only the children that the wrapper(s) under review actually include**. Similarly named files in
  `ex_rnw/` (e.g. an `ex_` variant of an included `ic_` child) are out of scope; do not compare, edit, or report on them.
- **Shared children:** for every included child, find all wrappers that include it
  (`grep -l 'child="ex_rnw/<child>.Rnw"' exercises/<chapter>-tex/*.Rnw`), including `collection_<chapter>.Rnw`.
  A change to the child changes all of these sheets: list them in the report and compile them in step 6.
- Collect the slides the sheet relies on: `slides/<NN>-<chapter>/<NN>-<topic>.tex` (the deck numbers give the order;
  use it and the topic to pick the relevant chunks).

## 2. Check content (most important)

- Re-derive every solution step yourself. Do not trust the existing solution.
- Check that the task is solvable with what is on the slides; flag anything that needs material not covered.
- Check that task and solution match (same parameters, same subtasks, numbering).
- Check general claims in solutions for hidden assumptions (example of a past error: "if ε = ψ(x) then H(ε) = H(x)"
  is false in general; only H(ε) ≤ H(x)).
- Check signs, factors, and definitions of intermediate quantities (e.g. a term defined with "+" but later used with "−").
- **Code chunks** (common in `ex_`/`sol_` children): run them (via the compile in step 6 or in R directly), check that
  the output matches the text (numbers, plots, conclusions), and that the code follows `AGENTS.d/rules-rcode.md`
  where reasonable for a sheet (seed set, `=` for assignment, readable).

## 3. Check notation against the slides

Build a short table: concept | notation on slides | notation on sheet. Typical mismatches:

- names of densities/distributions (e.g. slides `p`, `q_\thetav`; sheet `g`, `f_\theta`)
- divergence/entropy notation (`D_{KL}(p \| q)` vs. `D(p, q)`; `H(p \| q)`)
- expectation subscripts (`\E_{X \sim p}` vs. `\E_g`)
- bold vectors (`\thetav`, `\xv`) vs. plain symbols
- `\log` vs. `log`

Use the `latex-math` macros (central in `lecture_service_2`; this repo's read-only copy `slidemk/latex-math/*.tex`
lists them). For the macro check, use the skill `slds-lecture-skills:slds-lecture-notation-check`
instead of duplicating it. It writes a report file `*.notation-check.md` next to the sheet: use it, then delete it;
never commit it.

## 4. Check math and style rules

Follow `AGENTS.d/rules-math.md` and the language rules in `AGENTS.d/rules-slides.md`; do not restate them here.
In addition, for sheets:
- partial derivatives as `\partial^2 f / \partial \mu^2` (not `\partial^2 \mu`)
- "differentiate" (not "derive") for taking derivatives
- remove stray typos like `\\\`

## 5. Report before changing

Report findings grouped as:
1. **Content errors** (wrong results, false claims, unsolvable tasks, code output not matching the text)
2. **Notation mismatches** (table from step 3)
3. **Math/style issues**
4. **Slide issues found on the way** (errors on slides; do not fix slides in this skill, list file and line)

Also list the other sheets affected by changes to shared children (step 1).
Then ask: "Apply all fixes, or only some?" Content changes always need confirmation.

## 6. Apply fixes and compile

- Work on a new branch (e.g. `review-ic-<chapter>-<n>`); never on `main`.
- Keep diffs minimal; change only the included children and the wrappers themselves.
- **Compile only the affected sheets, by target**, in `exercises/<chapter>-tex/`:
  ```bash
  make --always-make ic_<chapter>_<n>.pdf ic_sol_<chapter>_<n>.pdf   # in-class sheet + solution
  make --always-make ex_<chapter>_<n>.pdf sol_<chapter>_<n>.pdf      # home exercise + solution
  ```
  Add every other wrapper that includes a changed child (step 1).
  `--always-make` (short: `-B`) is needed because the Makefile only knows the wrapper `.Rnw` as prerequisite:
  after changing a child alone, `make` would consider the PDF up to date and do nothing.
  Do **not** run plain `make` there: it deletes and rebuilds all PDFs of the chapter, copies all of them into
  `exercises-pdf/` (tracked), and deletes all `*.tex` in the folder.
- Check the log for errors and undefined macros. Then `make texclean` removes intermediate files
  (`*.log`, `*.aux`, generated `*.tex`; no `.tex` files are tracked in the chapter folders).
- Afterwards run `git status`: knitr may regenerate tracked figures in `figure/`. Restore generated files that are not
  part of the change (ask before discarding anything you did not create). Do not commit PDFs unless asked.
- Commit with explicit `git add <files>` (never `git add .`), one commit per logical change.
- End with a short summary: what changed, what is left open, slide issues to handle separately.
- Then offer to push the branch and open a pull request (`gh pr create`) with that summary as description.
  Only do it after confirmation.
