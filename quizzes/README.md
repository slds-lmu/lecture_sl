# Quizzes (Particify)

In-class quiz questions for [Particify](https://particify.de), versioned here.
Each statement carries its truth value, an explanation, and the slides it refers to.

**Edit questions only in the YAML files, never directly in Particify.**
The Particify import files and solution sheets are generated from the YAML.

## Structure

```
quizzes/
  Makefile, quiz.R                              # tooling
  <chapter>/<chapter>.yml                       # SOURCE: one file per chapter (folder name as in slides/)
  <chapter>/<chapter>-solutions.md              # generated: solution sheet per chapter
  schedule-<semester>.yml                       # semester plan: slide chunks -> quiz sets
  sessions/<semester>/<nn-set>-particify.csv    # generated: Particify import file, one per quiz set
```

Generated files are committed, so you can import them from any machine without running R.
Requirements for building: R with the package `yaml`.

## Quick reference

Run in `quizzes/`:

| Command | Effect |
|---|---|
| `make` | validate all YAMLs, build solution sheets and Particify files |
| `make -B` | force rebuild of everything |
| `make import EXPORT=<export.csv> UNIT=<chapter>` | Particify export -> YAML skeleton (one-off, never overwrites) |
| `make new UNIT=<chapter>` | empty YAML template (never overwrites) |
| `make clean` | remove generated files |
| `make help` | overview |

## Question format

```yaml
title: 'C16-Regularization'
defaults:              # apply to all questions, can be overridden per question
  multiple: true       # multiple correct answers allowed
  abstentions: true
  duration: 0

questions:
  - body: 'Which statements are true?'
    # session: 07-regu  # optional: force this question into a quiz set (see below)
    statements:
      - text: >-
          The closer the control parameter $\lambda$ is to 1, the more the regularized model tends
          to overfit.
        correct: false
        why: >-
          $\lambda \geq 0$ has no special value at 1. The higher $\lambda$, the more complexity is
          penalized.
        slides:
          - chunk: slides-regu-intro        # .tex file name in slides/<chapter>/, without extension
            frame: 'Regularized Empirical Risk Minimization'   # frame title (part of it is enough)
```

- `text` is what students see in Particify; `why` and `slides` go to the solution sheet
- **LaTeX** (`$...$`) works in Particify and in the solution sheets on GitHub.
  Use `\boldsymbol{}` for bold symbols (`\bm` may not render)
- Use `>-` for longer texts: no quoting or escaping needed, line breaks are joined with spaces
- `correct` must be `true` or `false`
- Statement texts must be unique within a question (Particify matches correct answers by text)
- Reference slides by chunk and frame title, not by page number (page numbers change)
- YAML comments (`# REVIEW: ...`) are fine for open points; they do not show up anywhere else

## Quiz sets and semester plans

Content is organized by chapter, but a lecture session may cover only part of a chapter, or several chapters.
A semester plan `schedule-<semester>.yml` lists the quiz sets and which slide chunks each one covers:

```yaml
semester: 'WS 2026/27'
sessions:
  - id: 07-regu                 # file name: sessions/ws2627/07-regu-particify.csv
    date: 2026-12-11
    topic: 'Regularization (Parts 1 + 2), 15.2-15.14'
    chunks:
      - slides-regu-l2
      - slides-regu-l1
      # ...
```

- **Assignment rule:** a question goes to the set of its *last* referenced chunk,
  i.e., it is asked once all of its material has been covered.
  New questions therefore sort themselves into the right set.
- **Override:** `session: <id>` on a question
- A set may span several lecture sessions (e.g., a whole chapter); each chunk may appear in only one set
- Section numbers in `topic` refer to the [I2ML website](https://slds-lmu.github.io/i2ml/);
  its order may differ from `chapter-order.tex` (e.g., Gaussian processes)

## Workflows

**Change a question:** edit the YAML, run `make`, check `<chapter>-solutions.md`,
import the affected `sessions/<semester>/<set>-particify.csv` into Particify.

**Migrate a chapter from Particify:** export the question set in Particify (CSV), then

```bash
make import EXPORT=~/Downloads/C17-LinearSVM_12345678_20270108-1000.csv UNIT=linear-svm
```

This creates `linear-svm/linear-svm.yml` with empty `why` and `slides`. Fill them in, then run `make`.

**New chapter from scratch:** `make new UNIT=<chapter>`, then edit the template.

**New semester:** copy the last plan (e.g., `schedule-ws2627.yml` -> `schedule-ws2728.yml`),
adapt the sets to the new timetable, run `make`. Old semesters stay untouched in their own `sessions/` folder.

**Import into Particify:** in the room, import `sessions/<semester>/<set>-particify.csv` as a new content group.

## Warnings and errors

`make` stops on structural errors (missing fields, `correct` not `true`/`false`, duplicate statement texts,
unknown or duplicate chunks in a semester plan). It warns about:

- empty `why` or `slides` (normal right after `make import`)
- a slide chunk or frame title that cannot be found in `slides/`
- questions that belong to no quiz set (chunk missing from the plan, or no slide references)

## Particify file format

For reference, as exported by Particify (2026): tab-separated despite the `.csv` extension,
UTF-16 LE with BOM, LF line endings, 8 columns
(`format, body, additionalText, options, correctOptions, multiple, abstentionsAllowed, duration`),
options and correct options as newline-separated full texts.
Only `CHOICE` questions are supported; survey-type questions (binary, scale, free text) are out of scope.
