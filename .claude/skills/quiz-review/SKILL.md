---
name: quiz-review
description: Review and rework the Particify quiz of one lecture chapter in quizzes/ - migrate an export, check statements against the current slides, draft instructive true/false statements in slide order with explanations and slide references, check coverage, and hand over for review. Use when the user wants to work on quiz questions for a chapter.
---

# Skill: Quiz review for one chapter

Goal: a set of instructive true/false statements for one chapter, each with truth value,
explanation (`why`), and precise slide reference, maintained in `quizzes/<chapter>/<chapter>.yml`.

Repo content (YAML, README, commits) is English.

## Step 0: Orient

1. Read `quizzes/README.md` (format, `make` targets, `anchor`, `reserve`, semester plans, migration table).
2. Run `git status` and `git branch`; work on a feature branch, never on `main`.
3. Ask which chapter (its folder name in `slides/` without the number, e.g. `regularization`) and whether there is
   a fresh Particify export.
   Prefer a fresh export over the 2024 CSVs in `quizzes/` (they may be outdated).
4. Ask how many statements the chapter should have in the end. Default: the current number.

## Step 1: Get the current statements

- No YAML yet: `make import EXPORT=<export.csv> UNIT=<chapter>` (in `quizzes/`).
  Two exports for one chapter: import the second one elsewhere
  (`Rscript quiz.R import <export.csv> <scratch>/<chapter>/<chapter>.yml`) and merge the questions by hand.
- YAML exists: work on it directly.

## Step 2: Read the slides

- Chunk order: the deck numbers in `slides/<NN>-<chapter>/`; a chunk is the deck's path there without `.tex`,
  e.g. `05-regularization/02-l2` (there is no `chapter-order.tex` since the slidemk migration).
  Section numbers on the I2ML website (https://slds-lmu.github.io/i2ml/) can differ in order; the timetable uses them.
- Chunks that were in no `chapter-order.tex` before the slidemk migration are not taught; they come last in their
  chapter: `03-information-theory/12-kl-ment`, `13-kl-ml`; `05-regularization/15-bias-var-ridge-deepdive` to
  `18-l2-nonlin`; `08-boosting/13-lgm-ctbm`, `14-xgboost-deepdive`. Do not write statements on them.
- Read every taught chunk (skip figure/layout lines). Collect frame titles and the key facts per frame.
  Frames with `\framebreak` span several pages: note a verbatim plain-text snippet per page for `anchor`.

## Step 3: Assess existing statements

For each statement decide: keep, rephrase, replace, or drop. Criteria:

- **Not (or no longer) in the slides: drop directly**, no discussion needed (e.g., only in `attic/`)
- Truth value correct and unambiguous under the slides' definitions? Ambiguous statements are replaced, not patched
- Instructive? Pure lists, definitions without insight, formula recall, and distractors that only work by
  confusing symbols are weak
- Is the `why` precise, and do the slide references (chunk, frame, anchor) point to the right page?

Report to the user as a compact table (statement | verdict | reason).

## Step 4: Draft the target set

- Number of statements as agreed in Step 0, grouped into questions of 4 statements,
  `body: 'Which statements are true?'`
- **Ordered by slide occurrence**, across and within questions; a YAML comment per question names the topic
  and section numbers, e.g. `# weight decay, early stopping (15.9-15.12)`
- True/false balance does not matter; only avoid questions whose statements are all true or all false.
  Never flip a statement just to balance (the pattern within a question follows the slide order)
- Cover every taught chunk if reasonable; optional deep dives may be skipped
- Level: like the existing quizzes (conceptual, about one reasoning step, no long calculations)
- **Instructive first**: answering a statement should test or build understanding (why something holds,
  how two concepts connect, what a common misconception gets wrong), not recall of details one would
  look up in the slides anyway (exact formulas, constants, names). Put the formula in the `why`, not the
  `text`, unless the statement is about the formula's meaning

Good statement patterns:
- swapped roles (e.g., lasso/ridge behavior for correlated features exchanged)
- correct fact with a wrong reason (e.g., "not convex, hence no closed form")
- wrong factor or direction (e.g., weight decay multiplies by lambda instead of 1 - alpha * lambda)
- tempting overgeneralization or a plausible procedure that fails (e.g., tuning lambda on training data)
- true statements that connect two concepts (e.g., early stopping approximately corresponds to L2)

Avoid: claims stronger than the slides support ("exact", "always", "prevents"), vague qualifiers that make the
truth value debatable, double negations, statements that need material not in the slides.

Writing conventions:
- American English, lowercase method names (lasso, ridge regression, elastic net), Taylor capitalized
- LaTeX in `$...$` renders in Particify and in the solution sheet; bold vectors/matrices via `\boldsymbol{}`
  (not `\bm`); keep notation consistent with the slides
- Use `>-` blocks; statement texts must be unique within a question
- `why`: why the statement is true or false, with the key formula; for false ones, the correct version
- `slides`: chunk + frame title, plus `anchor` when the frame spans several pages
- Good extra statements go to `reserve:` (validated, listed in the solution sheet, not exported)

## Step 5: Build and check

In `quizzes/`:
1. `make` must run **without warnings** (missing why/slides, unknown chunk, frame, or anchor)
2. `make coverage UNIT=<chapter>`: every taught chunk should be referenced; report gaps and propose
   statements (or reserve entries) for them
3. Check that `make` assigned the questions to the expected quiz set(s) in `sessions/<semester>/`;
   if the semester plan `schedule-<semester>.yml` does not fit, propose a change to the user

## Step 6: Slide errors

While checking statements against the slides, errors in the slides show up (wrong constants, overstated claims).
Do not edit slides unless the user asks. Tell the user and offer a ready-to-paste GitHub issue text
(English: file, frame, what is wrong, short derivation, possible fixes). Keep the quiz statement
independent of the error (e.g., avoid the wrong constant).

## Step 7: Review with the user

- Tell the user to open `quizzes/<chapter>/<chapter>-solutions.md` in VS Code with `Cmd+K V`
  (math renders via built-in KaTeX). The YAML must be saved before `make`; if the preview looks stale,
  close all tabs of the `.md` (Don't Save), reopen it from the Explorer, then `Cmd+K V`
- The user may edit the YAML at the same time: read the file before editing, insert changes surgically,
  and never overwrite the whole file without merging their edits (keep a backup in the scratchpad)
- Iterate until the user is satisfied

## Step 8: Commit

Only when the user says so. Commit with explicit `git add <files>` (never `git add .`),
one commit per logical change, e.g., tooling (`quiz.R`, `Makefile`, `README.md`) separately from content
(`<chapter>.yml`, `<chapter>-solutions.md`, `sessions/<semester>/*-particify.csv`).
Push only with the user's go. Delete migrated legacy CSVs / raw exports only when asked,
and update the migration table in `quizzes/README.md`.

## Step 9: Summary

End with a short summary: what changed, what is left open, and slide issues to handle separately.
