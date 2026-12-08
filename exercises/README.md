# Exercise sheets (Quarto template)

This folder is the shared setup of the exercise sheets of the SLDS lectures. It is copied into a lecture's `exercises/` folder ([Adopting the template](#adopting-the-template)). This document defines the format of the sheets: what a sheet contains, how its source is written, which notebooks belong to it and which outputs are built from it. Authors and LLM agents follow it when they write a new sheet or convert an existing one from LaTeX, Rnw or Rmd.

Where to start:

- Writing a sheet: [What you get](#what-you-get) and [Writing a new sheet](#writing-a-new-sheet); then [Markup rules](#markup-rules), [Notebooks](#notebooks) and [Outputs and build](#outputs-and-build) as reference, and the [checklist](#checklist-before-committing) before committing.
- Converting a sheet: in addition, [Converting existing sheets](#converting-existing-sheets).
- Setting up a lecture: [Adopting the template](#adopting-the-template).
- Changing the template: [Files and ownership](#files-and-ownership), the [design decision](#design-decision-code-lives-in-notebooks) and the comments in the files of `_quarto/`.

Further:

- **See it live (I2ML):** CART sheet as [HTML](https://html-preview.github.io/?url=https://raw.githubusercontent.com/slds-lmu/lecture_i2ml/refs/heads/master/exercises/trees/trees.html), [exercise PDF](https://github.com/slds-lmu/lecture_i2ml/blob/master/exercises/trees/trees_ex.pdf), [PDF with solutions](https://github.com/slds-lmu/lecture_i2ml/blob/master/exercises/trees/trees_all.pdf) and [source](https://github.com/slds-lmu/lecture_i2ml/blob/master/exercises/trees/trees.qmd)
- **How to apply:** these rules are binding. Where existing sheets differ from them, the rules win; do not copy deviations. If a sheet has to deviate, give the reason in the PR description.
- **Changing the template:** only in lecture_service (`exercises-template/`), never in a lecture's copy, which `make update` overwrites ([Files and ownership](#files-and-ownership)).
- **Open points** (infrastructure) are collected in the lecture_service wiki, page [Exercises](https://github.com/slds-lmu/lecture_service/wiki/Exercises#open-points).
- **Origin:** generalized from I2ML's `EXERCISE_SPEC.md` (branch `optimize_html`, commit `48c2fe43`). I2ML still uses its own copy of the setup, and its `EXERCISE_SPEC.md` stays authoritative for I2ML until it switches to the template; the differences are listed in the wiki, page [Exercises](https://github.com/slds-lmu/lecture_service/wiki/Exercises#i2ml).

## What you get

- Covers the exercise sheets of a lecture, weekly and in-class sheets alike: every `.qmd` in a chapter folder is a sheet, follows these rules and is built and checked. Out of scope: slides (stay LaTeX/beamer), exams.
- Goals: one source file per sheet, a print-quality PDF, an interactive HTML with collapsible solutions, R and Python side by side.
- All R and Python code lives in one Jupyter notebook per language and is embedded into the sheet ([design decision](#design-decision-code-lives-in-notebooks)).

One `.qmd` produces an interactive HTML and two PDFs.

- **HTML** (on screen, for the exercise session and self-study):
  - Solutions and hints are collapsed, framed like the callouts (solutions blue, hints amber; on screen only, printed as in the PDF). Open them one by one; "Show All Solutions" opens (or closes) every solution at once, including everything nested in a solution, but no hints outside solutions.
  - Code appears in R and Python tabs. Choosing a language in one tabset switches every tabset on the page, and the choice carries over to the next sheet (Quarto's tabset group `language`, remembered by the browser).
  - "Print…" opens the print options: Hints, Solutions, R, Python (each only if the sheet has it), then prints (or saves as PDF) the student's own version. Checked hints and solutions are printed expanded, checked languages one after the other (labeled if both), other tabsets (e.g. "Quick solution" / "Detailed solution") with all their tabs, labeled, as in the PDF; everything unchecked is left out, regardless of what is open on screen. The choice also applies to the browser's own print command and is remembered for the next sheet (all checked by default). If a part is unchecked, the button says so, e.g. "Print… (no Python)"; a sheet with none of these parts gets a plain "Print" button. Collapsed callouts are printed expanded. Toolbar, table of contents and sidebars are left out.
  - Table of contents and a "Notebooks" list linking to the sheet's notebooks on GitHub (to run the code of the tasks and solutions).
  - A single self-contained file (`embed-resources: true`) that can be passed on as one file. Formulas need internet: MathJax (version 4, fixed in `_quarto.yml`) loads from jsDelivr when the page opens. The text uses the reader's system font.
  - A displayed formula wider than the text column is drawn smaller (down to 80%) or, if much wider, broken across lines; on a phone it keeps its lines and scrolls sideways. A `\tag{…}` with text (a reason for a step) becomes a number over the relation of its row and a note below the formula ("(1) normalized weights"); equation numbers such as `\tag{1}` stay. The PDF keeps the tags as written.
- **PDFs** (handout, website):
  - `_ex.pdf`: tasks and hints, no solutions.
  - `_all.pdf`: tasks, hints and all solutions, both languages one after the other.
  - They look like the HTML printed from the browser: A4, sans-serif text at 10pt, 2 cm margins, title and subtitle left-aligned, headings not bold, callouts in the HTML's colours, solutions marked by a line on the left.
  - Page breaks are handled by the template: code of any length breaks across pages, figures stay where they are written, and headings, labels ("Solution", "Hint", tab titles) and lines that lead into what follows (ending with ":") are kept with it. No raw LaTeX for page breaks is needed ([Layout](#layout)).
  - With the `exercise` profile (the `_ex` outputs), solutions are removed from the output, not just hidden, so solution-free versions can be published before the solution release.
  - Rendering an unchanged sheet again gives the same PDF file, byte for byte (no date or ID in it), so git shows only real changes. (The HTML too, except for sheets with interactive widgets, e.g. plotly, which get new random IDs at every render.)

## Files and ownership

- Per chapter, in `exercises/<chapter>/` (`<chapter>` as in the slides, e.g. `supervised-regression`):
  - `<sheet>.qmd`: the single source (tasks, hints, solutions, embeds)
  - `sol_<sheet>_R.ipynb`, `sol_<sheet>_py.ipynb`: the code of the sheet (code handed out with the tasks, solution code), run and saved with outputs ([Notebooks](#notebooks)); pen-and-paper sheets have none
  - `figure/`: static images used by the sheet
  - `Makefile`: one line, `include ../quarto.mk`
  - committed outputs: `<sheet>.html`, `<sheet>_ex.pdf`, `<sheet>_all.pdf` ([Outputs and build](#outputs-and-build))
- Names: `<sheet>` in lowercase with underscores (e.g. `classification_2`); in-class sheets end with `_ic_<n>` (e.g. `boosting_ic_1`); its notebooks are named after it. (Older sheets may use a shorter name for their notebooks, e.g. I2ML's `evaluation_1` with `sol_eval_1_R.ipynb`.)
- Shared files in `exercises/`, and who owns them:

  | File or folder | Belongs to | `make update` |
  |---|---|---|
  | `_quarto.yml` (formats, theme, filters), `quarto.mk` (targets of a chapter), `Makefile` (targets for all sheets), `.gitignore`, `README.md` (this file) | template | replaces them; names files of the same name the lecture had itself |
  | `_quarto/`: sheet header with the math macros (`header.qmd`), HTML toolbar (`toolbar.html`), MathJax options (`mathjax.html`), CSS (`theme.scss`), LaTeX preamble, Lua filters (`filters.lua`), helper scripts, example sheet that new sheets are copied from (`example/`) | template | replaces the folder; files that are not in the template are deleted (and named) |
  | `.github/workflows/pr-exercise-check.yaml` (in the lecture root): the render check of CI | template | installs and replaces it |
  | `_lecture.yml`: course subtitle and further lecture-wide Quarto options ([Adopting the template](#adopting-the-template)) | lecture | never touches it |
  | `_lecture/` (optional): lecture-specific files referenced in `_lecture.yml` or sourced by sheets, e.g. extra CSS or R helpers | lecture | never touches it |
  | chapter folders, `data/`, environment files, legacy folders (e.g. `*-tex/`, `chapter.mk`) | lecture | never touches them |

- Nothing lecture-specific goes into `_quarto/`; it belongs in `_lecture.yml` or `_lecture/`.

## Writing a new sheet

The template of a sheet is the example sheet `_quarto/example/example.qmd` with its two notebooks. Start every sheet from it with `make new-sheet`, not by copying another sheet, and keep its structure:

1. In `exercises/`: `make new-sheet chapter=<chapter> sheet=<sheet>` (names as in [Files and ownership](#files-and-ownership)). It copies the example to `<chapter>/<sheet>.qmd` with notebook links and embeds filled in, copies the two notebooks with their example cells, and creates the chapter's `Makefile`; it never overwrites a file. For a pen-and-paper sheet, delete the two notebooks and, in the `.qmd`, the `notebook-view` block, the libraries hint and the code tabsets.
2. In the `.qmd`, replace the placeholders, which are written as `[…]` so the new sheet renders right away, and leave out what the sheet does not need (rules in [Markup rules](#markup-rules)). The code tabset under b) is only for code handed out with a task (e.g. data generation); most code tasks have code only in the solution.
3. In the notebooks, fill in the `import` cell, keep the `setup` cell, and replace the example cells with the labeled cells the sheet embeds, with the same labels in R and Python ([Notebooks](#notebooks)).
4. In the chapter folder: `make notebooks` runs the notebooks and saves their outputs; `make <sheet>` renders the solution HTML for a quick look; `make all` builds the three outputs and copies the PDFs to `exercises-pdf/` ([Outputs and build](#outputs-and-build)).
5. In `exercises/`: `make check`, the render check of CI.
6. Go through the [checklist](#checklist-before-committing), then commit the `.qmd`, the notebooks, `figure/` and the outputs, including the copies in `exercises-pdf/`.

## Markup rules

### YAML header

- Only `title` and, if the sheet embeds notebooks, `notebook-view`. No `format:` block and no other per-sheet options: a sheet-level `format:` changes what `quarto render` builds.
- `title: "Exercise <N> -- <Topic>"`: `<N>` is the number of the sheet as the lecture counts its sheets (in the course, or per chapter); two hyphens. In-class sheets use the lecture's word for them instead of "Exercise" (e.g. I2ML's `"Live Session <N> -- <Topic>"`).
- The subtitle (course name linked to the course website) is set once for all sheets in `_lecture.yml` ([Adopting the template](#adopting-the-template)); so is anything else every sheet shows, e.g. a semester in the subtitle.
- `notebook-view` (filled in by `make new-sheet`): one entry per notebook the sheet embeds, in the order `sol_<sheet>_R.ipynb`, `sol_<sheet>_py.ipynb`, with the titles of the template and the URL `https://github.com/slds-lmu/<repo>/blob/<branch>/exercises/<chapter>/<notebook>` (`<repo>`: the lecture repo, e.g. `lecture_i2ml`; `<branch>`: its default branch, `master` or `main`).
  - Why: `notebook-links: global` in `_quarto.yml` lists every embedded notebook in the HTML's "Notebooks" section; `notebook-view` gives each entry its title and a link to GitHub. Without it, the link points to a generated `<notebook>-preview.html`, which is not part of the self-contained HTML (and `make clean` deletes it): a dead link for students. An embedded notebook without an entry is missing from the list.
  - Quarto 1.7 ignores `url` and still links to the preview file; render with Quarto 1.10 ([Outputs and build](#outputs-and-build)).

### Sheet header

- First line after the YAML header, verbatim as in the template: `{{< include /_quarto/header.qmd >}}`. It loads the math macros for the HTML (for the PDF, Pandoc expands them). The leading `/` means the project root (`exercises/`), so the line is the same at any folder depth. The toolbar of the HTML comes from `_quarto/toolbar.html` (included by `_quarto.yml`), not from the sheet.

### Libraries hint

- Sheets with code: directly after the sheet header, before Exercise 1, as in the template: `::: {.hint label="Hint: Useful libraries"}` with a tabset that embeds the `import` cell of both notebooks.

### Exercises

- Heading `## Exercise <N>: <Title>`, numbered 1, 2, … in order of appearance. These are the only headings; `### R` / `### Python` inside tabsets and title lines inside callouts are not headings.
- Directly after the heading: the learning goals callout of the template with 1 to 4 goals as a numbered list (`1.`, `2.`), each starting with a verb ("Compute …", "Explain …").
- Then the introduction (setting, data, notation), then the subtasks.
- Exercise for only part of the students (e.g. one of I2ML's lecture groups): directly after the heading, before the learning goals, `::: {.callout-tip icon=false title="<for whom>"}`, e.g. `title="The whole exercise is only for lecture group A!"`.
- Bonus exercise: directly after the heading, `::: {.callout-tip icon=false title="Bonus exercise"}` with one sentence on who it is for and whether it is discussed in the session. A single bonus subtask starts with `**Bonus:**` after its letter.
- An exercise without subtasks (one task): the task text, then one `::: {.sol}`; no `a)`.
- Other callouts, mainly inside solutions: `callout-tip` for procedures and background, `callout-warning` for pitfalls and caveats.

### Subtasks

- `a)`, `b)`, `c)` at the start of the line, one per task. Letters continue through the exercise, although solution blocks interrupt the list, and restart at `a)` in the next exercise (and in each tab of an exercise written once for R and once for Python). Write every letter as it should appear: the outputs use the letters of the source. Both outputs show them as `a)` (Safari shows `a.` in the HTML).
- Everything that belongs to a subtask (further paragraphs, sub-items, tables, hints) is indented 3 spaces, aligned with the text after `a) `. Exception: embeds and figures go into an `.indent` block ([Code](#code), [Figures](#figures-and-tables)), and whatever of the subtask follows such a block goes into the same block, not indented.
- Sub-items: `(i)`, `(ii)`, … or `-` bullets, indented 3 spaces, i.e. a nested list of the subtask. They get no solution blocks of their own ([Solutions](#solutions)).
- Text that introduces the following subtasks (new data, a new assumption) stands at the start of the line, between two subtasks.
- Text that leads into an embed, figure, table or list ends with ":" ("… to the following figure:"); the PDF keeps it on the same page as what follows.

### Hints

- Inside the subtask, indented 3 spaces (like the subtask's other content): `::: {.hint}`, the hint, `:::`, with a blank line before the opening fence.
- Labels: "Hint" (the default) for subtasks, `::: {.hint label="Hint: Useful libraries"}` for the sheet-level hint. No other labels (`R Hint`, `Hint 1`, …).
- A hint for the whole exercise goes at the start of the line, directly before `a)`. Steps numbered `(i)`, `(ii)` … without `a)` are written as subtasks `a)`, `b)`, …, so their hints are indented 3 spaces like any subtask's.
- Optional background that should not be a hint (e.g. details about hyperparameters) is a callout, also with `collapse="true"`; it is printed expanded.
- Language-specific hint: a tabset with both tabs (`### R` / `### Python`, as under [Code](#code)) inside the hint.
- Hints are part of the task: they appear expanded in `_ex.pdf` and must not give away the solution.

### Solutions

- Every subtask has exactly one solution block, `::: {.sol}` … `:::`, directly after the subtask (after its hint), starting at the beginning of the line (as in the template). Not `.solution`: Quarto reserves that class for proofs. Exception: in-class sheets whose solutions are only discussed in the session have no solution blocks.
- Text a solution needs for several subtasks (e.g. a common setup) goes into the solution of the first of them; later solutions refer to it ("as in a)").
- No solution content outside this block; anything outside also ends up in `_ex.pdf`.
- Do not indent text inside the block (the block does that); 4 leading spaces turn Markdown into a code block.
- Sub-items are answered in the subtask's solution, in order and with their labels: as a list (`(i) …`, `(ii) …`) if every answer is one paragraph, otherwise with bold labels at the start of a paragraph (`**(i)** …`), because math, figures and embeds after an answer would have to be indented to the list item, and embeds cannot be.
- Text that applies to both languages (derivations, interpretation) appears once, outside the tabs; tabs hold only code and language-specific remarks.
- Optional extras inside a solution (an alternative derivation, an illustration): a nested `<details>` with a bold, descriptive summary, e.g. `<summary>**Alternative: componentwise derivation**</summary>`.
- Callouts inside a solution are short: in the PDF, a callout there that doesn't fit on the current page starts on the next one and leaves the rest of the page empty. Write long remarks and proofs as text with a bold label.

### Code

- All code comes from notebooks ([design decision](#design-decision-code-lives-in-notebooks)): `{{< embed <notebook>.ipynb#<label> echo=true >}}`. Always `echo=true`; without it only the output is shown. Exception: task material that is the output of code the students don't need to see (e.g. a model summary to interpret) is embedded without `echo=true`, not pasted as an image. Other options of the shortcode, e.g. `eval=false`, have no effect: to show only the code of a cell, add `#| output: false` to the cell.
- Always in a tabset `::: {.panel-tabset group="language"}` with exactly two tabs, `### R` first, then `### Python`. Every task that asks for code has both tabs; language-specific remarks without the other language go outside a tabset. The group switches all such tabsets together and makes the browser remember the choice for the next sheet ([What you get](#what-you-get)); the print options find the R and Python tabs by their titles, so the titles must be exactly `R` and `Python`. Other tabsets (e.g. "Quick solution" / "Detailed solution") get no group. A tab title below a line of text needs a blank line before it (not below an embed or the opening `:::`); otherwise it is text of that paragraph, and the render stops with an error.
- Code handed out with a task: labeled cells of the notebooks, in a tabset wrapped in `::: {.indent}`, outside the solution block ([Layout](#layout) explains why); code of the exercise's introduction (before `a)`) needs no `.indent`. Their output appears in `_ex.pdf` too; if it would give away part of a solution, add `#| output: false` to the cell, and the sheet shows only the code. Hand out only the code the task needs (e.g. the stubs of the functions to write), not whole skeleton files in both languages. Students copy it from `_ex.pdf`: the sheet links the solution notebooks, which they get only with the solutions. For starter notebooks, hand out `ex_<sheet>_R.ipynb` / `ex_<sheet>_py.ipynb` as further notebooks ([Notebooks](#notebooks)). A stub must not fail when the notebook runs top to bottom: it fails only when called (e.g. `stop("to do")` / `raise NotImplementedError` in the body of the function).
- A task that names a tool names it for both languages, e.g. "with `CVXR` (R) / `cvxpy` (Python)"; a language-specific hint is a tabset inside the hint ([Hints](#hints)).
- Two embeds directly after each other fail; put a line of text between them that says what the next cell does.
- Nothing is executed at render; embeds show the code and output saved in the notebook. Embeds show what a cell prints and returns, not what it writes to stderr: messages and warnings (e.g. of `library()` or an optimizer) don't reach the sheet; print what the solution needs to show.
- Code with placeholders that can't run (a skeleton to complete, e.g. `<learner>$param_set$values$<hyperparameter> <- …`) can't be a notebook cell: write it as a fenced block with its language (```` ```r ````, ```` ```python ````) in the tabset, where an embed would be.
- No `{python}` chunks. `{r}` chunks only for figures (below), never for solution code.

### Figures and tables

- Generated figure: a hidden R chunk; load packages inside it and set a seed if it draws random numbers. Load every package the plot needs with `library()`, also those a function only uses internally (e.g. `library(quantreg)` for `geom_quantile()`, `library(kknn)` for `lrn("classif.kknn")`): `make deps` and CI install only the packages a chunk names, and a missing one either stops the render or, with ggplot2, silently drops a layer (the warning is hidden by `warning=FALSE`):

  ````md
  ```{r, echo=FALSE, message=FALSE, warning=FALSE, fig.align="center", fig.height=3.5, fig.width=3.5}
  library(ggplot2)
  <plot code>
  ```
  ````

- Static image: a PNG in `figure/`, included as `![<caption, may be empty>](figure/<name>.png){width=50%}`. Convert PDF figures to PNG; browsers do not display PDF images.
- Inside a subtask, put a figure chunk into `::: {.indent}`, like an embed ([Layout](#layout) explains why). Inside a solution, nothing extra is needed.
- Figures from notebooks get their size from the notebooks' `setup` cell (5 x 3.5 inches in both languages, [Notebooks](#notebooks)); change it there, the same in R and Python.
- Figures stay where they are written in the PDF, also grids of figures (`layout-nrow`); no `fig-pos` needed.
- Figure chunks of a sheet run in order in one R session, so a chunk may use what an earlier one created (e.g. data drawn once for several figures).
- Figures side by side: `layout-ncol` (or a `layout-nrow` grid), not `::: {.columns}`, which the PDF stacks.
- Tables: Markdown pipe tables; math in cells is fine, but a `|` splits the cell: in text write `\|`, inside math `\vert`, `\mid` or `\lvert … \rvert` (there `\|` is the norm ‖). The sheets have no space for answers (empty lines, fill-in tables with tall rows): `\lz` and the like are dropped, and tables get rows of one line.

### Math

- Inline `$…$`; display math as `$$…$$` or `\begin{align*} … \end{align*}`, with a blank line before and after. In the PDF, a formula after a paragraph continues that paragraph (no empty line above it, never on another page than the line leading to it).
- No line inside `align*` / `gather*` ends with a control space `\ ` (Pandoc then breaks the PDF and shows the raw LaTeX in the HTML); use `\quad`.
- Displayed formulas must fit the text width of the PDF: 17 cm, inside a solution or `.indent` block about 16 cm (sheets converted from 17.5 cm layouts may not); split wider ones over lines, at a relation (`=`, `\leq`). `make check` fails on text that runs more than 3.5 mm into the right margin of a PDF (formulas, but also long inline code or inline formulas, which LaTeX can't break: write a long one as a displayed formula, or shorten it). The HTML column is narrower (about 13 cm of the PDF line); there a slightly wider formula is drawn smaller and a much wider one broken at its relations.
- `\tag{…}` texts stay short (a word or two): the PDF moves a tag that doesn't fit next to the formula onto a line of its own. In the HTML, a tag with text becomes a numbered note below the formula (`filters.lua`), so it may also be a short formula, e.g. `\tag{$\Xmat^\top \Xmat = \id$}`.
- Formulas use amsmath and amssymb commands and the macros of the lecture's `latex-math/`, nothing else: MathJax (the HTML) knows no other packages, e.g. not graphicx's `\scalebox`, mathtools' `\coloneqq` or `\mathclap`, `\vspace` or `\emph` in a formula. The render of the HTML stops on such a command and says what to write instead (`filters.lua`). latex-math's macros are the same as in the slides (`\xv`, `\risk`, `\Np`, …): `_quarto/header.qmd` includes `latex-math/combined.qmd`, which latex-math generates from its `.tex` files. Before using a macro, check that it is defined in `latex-math/combined.qmd`; otherwise write it out (e.g. `\mathcal{N}`). No `\newcommand` in a sheet.
- `\bm` and `\mathds` are mapped to `\boldsymbol` and `\mathbb` (in `header.qmd`): MathJax and Quarto's LaTeX template have neither package; `\hdots` (used by latex-math) to `\ldots`. The PDF fonts have no double-struck digits, so `\mathds{1}` comes out wrong; for an indicator, use latex-math's `\I`.
- Macros built on `\ifthenelse` (e.g. `\pert`) work neither in MathJax nor in the PDF; write such formulas out.
- Put the argument of an accent or command in braces when it is a macro: `\hat{\thetav}`, not `\hat\thetav` (Pandoc expands the macro, and LaTeX then fails with "Extra }"); or use latex-math's own macro (e.g. `\thetavh`).
- No LaTeX `\label` / `\ref`. Refer to equations and figures in words ("the model from a)"), or with Quarto's cross-references, which work in HTML and PDF: `{#eq-<name>}` after a `$$…$$` formula, `#| label: fig-<name>` and `#| fig-cap:` in a figure chunk, and `@eq-<name>` / `@fig-<name>` in the text.

### Layout

- Block types: only `::: {.sol}` ([Solutions](#solutions)), `::: {.indent}` ([Code](#code), [Figures](#figures-and-tables)) and `::: {.hint}` ([Hints](#hints)). `.sol` and `.indent` are written at the start of the line and indent themselves by one list level in HTML and PDF. No hand-made `content-visible` / `<details>` wrappers around solutions or hints (only extras inside a solution use `<details>`).
- Why `.indent`: Quarto pastes the cells of `{{< embed >}}` into the Markdown before Pandoc reads it, without the indentation of the shortcode, so an indented embed ends the subtask's list item and breaks a tabset around it. A figure chunk would stay in the list item, but in the PDF a tall figure inside the list can push a whole exercise to the next page.
- Implementation: `_quarto/filters.lua` turns the blocks into `<details>` (HTML) and LaTeX environments (PDF: `.sol` an mdframed frame, `.indent` a list environment) and keeps headings, labels, small tables (with the paragraph before them), caption lines, bold run-in labels and lines ending with ":" with what follows, and in the HTML turns tags with text into notes below their formula; `_quarto/toolbar.html` is the toolbar of the HTML; `_quarto/mathjax.html` the MathJax options (line breaking, typesetting again when a solution opens); `_quarto/theme.scss` (flatly's light theme only, system font) and `_quarto/pdf-preamble.tex` hold the CSS (indentation, frames of solutions and hints, toolbar, printing) and the LaTeX setup (breakable code, figures in place, page breaks, Unicode characters). Their comments explain the details.
- No raw LaTeX for layout (`\vspace`, `\newpage`, `\hfill`, `\\`, `\noindent`); the HTML drops it. If the PDF needs a page break, use `{{< pagebreak >}}` between blocks; inside `.sol` and `.indent` it has no effect in the PDF.
- Links: `[text](url)`. Data files link to `https://github.com/slds-lmu/<repo>/blob/<branch>/exercises/data/<file>`.
- Language: English.

## Notebooks

- **Kernels:** R notebooks use `ir` (IRkernel), Python notebooks the standard kernel `python3` ("Python 3 (ipykernel)"), no other names; `make new-sheet` sets them. `make notebooks` runs each notebook with the kernel it declares, so a wrong kernel shows up there; select the right one in Jupyter or VS Code and save the notebook. Scripts that rewrite the kernels of all notebooks to another name (e.g. for a learning platform) don't belong in the repo.
- **Labels:** every cell the sheet embeds starts with `#| label: <label>` (Quarto also reads `# | label:`, as black or ruff write it). Labels are lowercase with hyphens and unique within a notebook. Corresponding R and Python cells get the same label.
- **Content** of `sol_<sheet>_R.ipynb` and `sol_<sheet>_py.ipynb`:
  - an import cell at the top, labeled `import` (embedded by the libraries hint)
  - the `setup` cell of the template right after it, never embedded: in R `options(jupyter.rich_display = FALSE, repr.plot.width = 5, repr.plot.height = 3.5, repr.plot.res = 192)` plus the lines that record base R figures at that size (`grDevices::pdf.options(width = 5, height = 3.5)` and the `has_ragg` line; without them `legend()` and `text()` of base R figures overlap and overflow, since R lays them out for a 7 x 7 inch recording device), in Python figure size 5 x 3.5 inches, constrained layout, no cropping and twice the resolution (`figure.dpi` 96 and the `retina` format; see the example notebook). R output then looks as R prints it (the rich display shows e.g. `6` as `5.9999999999949`), and figures, also with several panels, have the same size, font size and resolution in both languages: 5 inches wide in the PDF (without it, R figures come out at about 0.7 of the Python ones). Other display options go here as well, not into the `import` cell, which the sheet shows.
  - a figure of another size: an unlabeled cell right before it sets the size, and one after it sets it back, in both notebooks (R `options(repr.plot.width = w, repr.plot.height = h); grDevices::pdf.options(width = w, height = h)`, Python `plt.rcParams["figure.figsize"] = …`); unlabeled cells don't appear in the sheet. Plotting functions that set their own size (e.g. shap's plots) get it passed explicitly, e.g. `plt.gcf().set_size_inches(5, 3.5)` before `plt.show()`.
  - code that shows an error on purpose is wrapped in `try()` (R) or `try` / `except` (Python): an error stops `make notebooks`.
  - per exercise a Markdown cell `## Solution <N>: <Title>`, followed by the cells of the exercise in the order of the sheet: code handed out with a task and solution code
  - run top to bottom and saved with outputs before the sheet is rendered: `make notebooks` in the chapter folder runs `jupyter nbconvert --to notebook --execute --inplace` on every `sol_` notebook of the chapter. Its config `_quarto/compact_png.py` stores the figures as 256-color PNGs: much smaller notebooks, HTML and PDFs, no visible change. To compact a notebook without running it again, see the comment in that file. A cell that runs longer than 30 minutes stops `make notebooks` with an error instead of letting it wait forever, e.g. for a kernel that asks for input (`quarto.mk` explains the case of torch). To run only the notebooks of one sheet: `make notebooks NOTEBOOKS="sol_<sheet>_R.ipynb sol_<sheet>_py.ipynb"`. `make notebooks` uses one BLAS/OpenMP thread unless set otherwise (`make notebooks OMP_NUM_THREADS=4`): multithreaded BLAS made notebooks with small data many times slower. A notebook that needs more threads (e.g. for torch or keras) sets them in its `setup` cell.
- **Outputs** that are only HTML or JavaScript (widgets, `IPython.display.HTML`, R's `display_html()`) show in the HTML, but the PDF prints a placeholder instead ("Unable to display output for mime type(s): text/html", "<IPython.core.display.HTML object>"), and `make check` fails on it. Use a static plot (for LIME `exp.as_pyplot_figure()`; its `show_in_notebook()` doesn't run with IPython 9).
- **Further notebooks:** a lecture may hand out more notebooks, e.g. I2ML's `ex_` notebooks for students; they are embedded and listed in `notebook-view` like the `sol_` notebooks. `make notebooks` doesn't run them: they are embedded as saved (e.g. handed out without outputs).
- **Packages** the notebooks need beyond the [toolchain](#outputs-and-build) (e.g. CVXR, cvxpy, shap) are listed in the lecture's environment file; `make deps` covers only what rendering needs. R packages that run Python themselves (keras3, reticulate) download their own Python environment on first use (network, about 2 GB) unless they are pointed at an existing one; note this in the environment file.
- **Data:** read from `../data/<file>` (relative to the notebook). R may use built-in data sets of its packages (e.g. mlr3's `tsk("bike_sharing")`). New data sets go into `exercises/data/`, together with the script that generated them, if any (e.g. `data/<name>.csv` and `data/<name>.R`).
- **Randomness:** set a seed in every notebook that draws random numbers: in the `setup` cell, or in the cell that draws if the sheet should show it. R and Python draw different numbers even with the same seed, so both languages use the same data set and the same settings (sample sizes, grids, hyperparameters), and the solution text must not depend on exact random values. Where it does, store the data in `exercises/data/` and read it in both languages.

## Outputs and build

- Profiles (`quarto render --profile ...`; no profile files needed): `solution`, the default (also for a plain `quarto render` and VS Code's preview), gives tasks, hints, solutions and the "Show All Solutions" button; `exercise` (used by `make expdf` and `make exhtml`) leaves the solutions out.
- Committed outputs per sheet:
  - `<sheet>.html` (`make solhtml`): tasks, hints, collapsible solutions, toolbar; for the session on screen
  - `<sheet>_ex.pdf` (`make expdf`): tasks and hints; handout, website before solution release
  - `<sheet>_all.pdf` (`make solpdf`): with solutions; website after release
- Targets, in a chapter folder (`quarto.mk`) or in `exercises/` (`Makefile`, `make help` lists them):

  | Target | Where | Does |
  |---|---|---|
  | `make all` | chapter | builds the three outputs of every sheet in the folder and copies the PDFs to `exercises-pdf/`, which the course website links to; stops at the first failed render |
  | `make <sheet>` | chapter | renders and compacts one solution HTML, the same file as `make solhtml` writes, and cleans up (a name without `.qmd` file is an error) |
  | `make exhtml` | chapter | the exercise-only HTML `<sheet>_ex.html`, for checking (ignored by git), then cleans up |
  | `make notebooks` | chapter | runs the `sol_` notebooks and saves them with their outputs ([Notebooks](#notebooks)) |
  | `make clean` | chapter | removes temporary files |
  | `make all` | `exercises/` | `make all` in every chapter, one after the other; run chapters one after another in any case, since `clean` deletes the shared `exercises/.quarto` |
  | `make new-sheet chapter=<chapter> sheet=<sheet>` | `exercises/` | creates a sheet ([Writing a new sheet](#writing-a-new-sheet)) |
  | `make deps` | `exercises/` | lists the R packages the sheets need to render (knitr, rmarkdown, the packages of the figure chunks) and installs the missing ones (`_quarto/deps.R`) |
  | `make check` | `exercises/` | the render check of CI: renders `_ex.pdf`, HTML and `_all.pdf` of every chapter, or with `chapters="<changed entries of exercises/>"` (CI: what a pull request changes, plus `latex-math`): every chapter if a shared entry is among them (`_quarto`, `_quarto.yml`, `_lecture.yml`, `_lecture`, `quarto.mk`, `Makefile`, `data`, `latex-math`), else the chapters among them (none for e.g. only legacy folders); fails if a render fails (also on a formula command MathJax doesn't know, [Math](#math)), an `_ex.pdf` contains a "Solution" label, an `_all.pdf` shows the placeholder of an output the PDF can't display ([Notebooks](#notebooks)), or text runs into the right margin of a PDF ([Math](#math)). In a lecture without chapters yet it says so and passes: nothing was checked |
  | `make update` | `exercises/` | updates the template files and the CI workflow, and names the lecture's own files it replaced or deleted ([Adopting the template](#adopting-the-template)) |

- Render with Quarto 1.10 (CI uses 1.10.19), after re-running every notebook that changed ([Notebooks](#notebooks)).
- `embed-resources` downloads the scripts a page links to and embeds them. If that fails (e.g. an antivirus scanning HTTPS connections), Pandoc keeps the link and the render log says "Could not fetch resource"; the HTML still works but is not fully self-contained.
- `make solhtml` and `make exhtml` then run `_quarto/compact-html.ts` (with `quarto run`, no extra dependency), which makes every HTML ~540 KB (~40%) smaller; the only visible change is the missing icon in front of the "Notebooks" entries: the theme CSS goes into a `<style>` block instead of a 1.5× larger data URI, and the unused Bootstrap icon font is removed (hence `anchor-sections: false` in `_quarto.yml`). A plain `quarto render` skips this; its HTML is just larger.
- HTML must keep all features listed in [What you get](#what-you-get).
- PDF must print as a handout without manual fixes (no cut-off code, no orphaned headings). Long lines are broken automatically: code at spaces, output at any character. Check both PDFs by eye before committing them.
- pdfLaTeX stops at a Unicode character it has no definition for. `_quarto/pdf-preamble.tex` defines the ones notebooks commonly print (Greek letters, sub- and superscripts, math symbols, check marks); for another one, the render log names it, and it gets one line there (in lecture_service).
- Toolchain: Quarto; R with the packages from `make deps`; LaTeX with pdfLaTeX (with TinyTeX, Quarto installs missing packages itself; a minimal TeX Live also needs `mdframed`, `needspace`, `enumitem`, `fvextra` and `float`; if Quarto reports that TinyTeX is too old to download a package, update it with `quarto update tool tinytex`); `pdftotext` (poppler or Xpdf) for `make check`; Jupyter with the kernels `ir` and `python3` and Pillow (installed with matplotlib) to re-run the notebooks.

## Checklist before committing

- [ ] The sheet follows the template ([Writing a new sheet](#writing-a-new-sheet)) and the [Markup rules](#markup-rules); YAML has no `format:` block.
- [ ] Every subtask has exactly one `.sol` block (sub-items included); `_ex.pdf` contains no solution text.
- [ ] Every code task has an R and a Python tab, R first; all code comes from embeds.
- [ ] The notebooks declare `ir` / `python3`, have the `setup` cell, were run top to bottom with `make notebooks` ([Notebooks](#notebooks)) and saved with their outputs.
- [ ] Every figure chunk loads all packages it needs, also those used only internally ([Figures and tables](#figures-and-tables)).
- [ ] Every embedded cell has a `#| label:`; every embedded notebook has a `notebook-view` entry.
- [ ] Every math macro is defined in `latex-math/combined.qmd`.
- [ ] `<sheet>.html`, `<sheet>_ex.pdf` and `<sheet>_all.pdf` are re-rendered; both PDFs checked by eye; `make check` passes.
- [ ] Conversion: the PR description lists everything added or fixed, and the sheet's legacy sources are deleted ([Converting existing sheets](#converting-existing-sheets)).

## Converting existing sheets

Sheets written in LaTeX, Rnw or Rmd are converted into the format above.

### Source layouts

- I2ML, `exercises/<chapter>-tex/`: a sheet file `*.Rnw` with `\kopf{<N>}{<Topic>}` (`\kopfic` for in-class sheets) and `\aufgabe{<Title>}{…}` blocks that pull in exercises from `ex_rnw/ex_*.Rnw`; solutions are in `ex_rnw/sol_*.Rnw`; R code in knitr chunks.
- IML: homework `hw_<topic>.tex` and in-class `ic_<topic>.tex` sheets (`\kopf{<N>}`, `\kopfic{<N>}`) in the chapter folders, pulling in `\aufgabe{<Title>}{…}` from `ex_tex/`; solutions in `*_sol.tex`, figures in `figure/`, R and Python code in `code/`, `rsrc/` or `*_R_sol.Rmd`.
- Optimization: one folder per sheet, `exercise-<NN>/` with `ex<N>.Rnw` / `sol<N>.Rnw` (`\kopfsl{<N>}{<Topic>}`) and children in `ex_rnw/`; R only.
- SL: `ex_<sheet>.Rnw` / `sol_<sheet>.Rnw` (and in-class `ic_…`) with children in `ex_rnw/`, plus Quarto companions in `<chapter>-quarto/` that hold only the code parts of a sheet (their texts are inserted from `*_texts.ipynb` by `replace_texts.py` into `inserted/`): both are merged into one sheet.
- AppML: one `.Rmd` per sheet (prettydoc HTML), solutions switched by a `show.solution` variable, Python in `<name>_py.ipynb`.

### Procedure

1. Collect everything that belongs to the sheet: exercise text, solutions (often in a separate file), figures, data and code. Compare the sources with the committed PDF in `exercises-pdf/` (`git log` of both): they may have drifted apart in either direction (a PDF built from hand-edited `.tex` files, or a PDF older than the sources). Convert the newer one and list the differences in the PR description. If the folder holds several versions of the sheet (e.g. `ex4.tex`, `ex4_alt.Rnw`, `ex4_old.tex`), convert the one the committed PDF shows; older versions are dropped (git keeps them). A pool of exercises to choose from is not a sheet: it stays in the legacy folder until an exercise is used, since every `.qmd` in a chapter is built and published.
2. Convert, don't rewrite: keep the tasks, their order, the solution steps and the numbers. Fix only clear errors and list them in the PR description.
3. Create the files with `make new-sheet` ([Writing a new sheet](#writing-a-new-sheet)), in the chapter folder named as in the slides, next to the legacy `<chapter>-tex/`. If the legacy folder has the chapter's name itself, rename it first with `git mv <chapter> <chapter>-tex` (same depth, so its relative paths keep working; a plain `mv` loses the files the lecture's `.gitignore` ignores, e.g. `exercises/*/*.tex`). Sheets numbered instead of grouped by chapter, or covering two chapters, go to the chapter of their main topic. Build the `.qmd` from the template: one `## Exercise <N>` per source exercise, subtasks as `a)`, `b)`, and each solution moved directly below its subtask. A sheet split into parts (e.g. `ex14_a` / `ex14_b` for two sessions) becomes one sheet per part, `<topic>_1`, `<topic>_2`, titled with the lecture's numbering ("Exercise 14a"); fix references across the parts.
4. Move all code into the two notebooks ([Notebooks](#notebooks)), run them, embed the cells. The `setup` cell gives every notebook figure the default size: check each figure, and give a tall one (e.g. a graph) its own size.
5. Add what the format requires but the source lacks: learning goals, and the second language for every code task (write it, run it, check the results agree; port numerical code with the same settings, e.g. scipy's Nelder–Mead needs R's initial simplex, `initial_simplex`, or the fit barely moves). Add hints only if the source has them. List everything you added in the PR description so it gets reviewed.
6. Build and check ([Writing a new sheet](#writing-a-new-sheet), steps 4 to 6).
7. In the same PR, delete the legacy sources of the converted sheet: its sheet file, exercise and solution files (e.g. `ex_rnw/ex_*.Rnw`, `ex_rnw/sol_*.Rnw`) and the figures and code only it uses; a child that another legacy sheet still includes stays (`grep -rn <child> exercises/`). The legacy folder stays as long as other sheets (e.g. in-class sheets) are built from it; delete it when it is empty.
8. The new PDFs `<sheet>_ex.pdf` and `<sheet>_all.pdf` replace the old ones in `exercises-pdf/`: update the links of the course website, then delete the old PDFs.

### Mapping

| Source | `.qmd` / notebooks |
|---|---|
| `\kopf{<N>}{<Topic>}`, `\kopfsl{<N>}{<Topic>}`, `\kopfic{<N>}`, Rmd `title`/`subtitle`/`output` | YAML header as in the template (in-class: the lecture's word for them in the title) |
| `\aufgabe{<Title>}{…}`, Rmd `# 1 <Title>` | `## Exercise <N>: <Title>` plus learning goals callout |
| `\aufgabe{}{…}` (no title) | write a title and list it in the PR description |
| a setting for the whole sheet before the first exercise (e.g. Optimization's `allgemein`) | a paragraph with a bold run-in title between the sheet header and Exercise 1 |
| Rmd "Goal" section | learning goals callout |
| `\begin{enumerate}[a)] \item`, `\item[1)]`, Rmd `## 1.1 …` | subtasks `a)`, `b)`, … |
| nested `enumerate` | `(i)`, `(ii)` or `-` bullets, indented 3 spaces |
| separate solution file (`sol_*.Rnw`, `*_sol.tex`), `\begin{loesung}`, Rmd `show.solution` blocks | one `::: {.sol}` block per subtask, directly after it |
| `\textit{Hint:} …`, Rmd `<summary>**Hint 1**</summary>` | `::: {.hint}` block |
| `\textbf{x}`, `\emph{x}` / `\textit{x}` | `**x**`, `*x*` |
| `\texttt{x}`, `\code{x}`, `\verb\|x\|` | `` `x` `` |
| `\url{u}`, `\href{u}{t}` | `<u>`, `[t](u)` |
| `\footnote{t}` | `^[t]` (in a solution, the PDF sets it at the end of the solution block) |
| `tabular` | pipe table |
| `\includegraphics{figure/x.pdf}` | `![](figure/x.png){width=…}` (convert to PNG) |
| TikZ / pgfplots picture | hidden R figure chunk (in ggplot2 4.x, `geom_label()` needs `fill = "white"`), or a PNG in `figure/` made once from it, with its source kept next to it |
| `$…$`, `\[…\]`, `equation`, `align` | `$…$`, `$$…$$`, `\begin{align*}…\end{align*}` (check macros, [Math](#math)) |
| `\label{…}`, `\ref{…}` | reference in words |
| knitr chunk that draws a figure (`<<…, echo=FALSE>>=`) | hidden `{r}` chunk ([Figures and tables](#figures-and-tables)) |
| knitr or Rmd chunk with task or solution code | labeled cell in `sol_<sheet>_R.ipynb`, embedded (task code outside the solution) |
| Rmd `setup.R` / package chunk | `import` cell in the notebooks |
| Python notebook with tasks and solutions | its code in `sol_<sheet>_py.ipynb`, the task text in the `.qmd` |
| `\Sexpr{expr}` | the computed value, written out |
| `algorithm` / `algorithmic` (pseudocode) | numbered list |
| theorem, lemma | paragraph starting with `**Theorem (<Name>).**` |
| proof | `::: {.proof}` |
| `\fbox{…}`, framed remarks | callout |
| `\newcommand` in the sheet | written out (or the latex-math macro) |
| an exercise without `enumerate` | task text, then one `.sol` ([Exercises](#exercises)) |
| widget output (HTML/JavaScript only) | static plot ([Notebooks](#notebooks)) |
| `\\`, `\vspace`, `\lz`, `\dlz`, `\newpage`, `\hfill`, `\noindent`, `center` | drop; `{{< pagebreak >}}` only if the PDF needs it |

### Quarto sheets

Sheets that are Quarto already (e.g. I2ML's sheets, SL's `-quarto` companions) mostly need small changes. List the deviations from the rules, in `exercises/`:

```sh
grep -nE '\{=latex\}|\\(needspace|vspace|newpage|noindent|bigbreak|lz|dlz|textit|textbf|emph)\b|group="|when-profile|eval=(false|FALSE)|label="|fig-pos|\.columns|mathds\{1\}|\\(hat|tilde|bar)\\|^\*\*\*|\*Hint|^ *[0-9]\) |^# |INSERT_' */*.qmd
```

| Found | Fix |
|---|---|
| raw LaTeX: `{=latex}` blocks, `\needspace`, `\vspace`, `\newpage`, `\noindent` | delete; the template keeps blocks together ([Layout](#layout)) |
| `\textit{x}`, `\textbf{x}`, `\emph{x}` in text | `*x*`, `**x**` (the HTML drops raw LaTeX); inside math (e.g. in `\tag{…}`) `\textit` and `\textbf` are fine, `\emph` isn't (MathJax) |
| tabset `group=` other than `language` | `group="language"` on R/Python tabsets, none on others |
| `when-profile` other than `solution` / `exercise` | the build renders only these two profiles; for a lecture group use the callout ([Exercises](#exercises)) |
| `eval=false` on an embed | `#\| output: false` in the notebook cell |
| `{r, eval=FALSE}` / `{eval=FALSE}` chunk with code that can't run (placeholders) | a fenced block ([Code](#code)) |
| a notebook cell labeled `setup` that the sheet shows | libraries into `import`, seed and settings into the template's `setup` cell (never embedded) or into the cell that uses them |
| hint `label=` other than the libraries hint | `::: {.hint}`; the language in the text or a tabset |
| `fig-pos` on figures | delete (figures stay in place) |
| learning goals `1)`, `2)` | `1.`, `2.` |
| `# …` headings | `## Exercise <N>: <Title>` (the grep also lists comments in code chunks; skip those) |
| `\bigbreak`, `\lz`, `***` (rules) | delete |
| `*Hint:* …` in the text | `::: {.hint}` |
| `::: {.columns}` | `layout-ncol` ([Figures and tables](#figures-and-tables)) |
| `\mathds{1}` | `\I` ([Math](#math)) |
| `\hat\thetav` (unbraced macro argument) | `\hat{\thetav}` or `\thetavh` ([Math](#math)) |
| `INSERT_<key>` placeholders (SL) | the text from the texts notebook, written into the sheet |
| an include of a math macro file | only the sheet header |

Also check what the grep can't find: figure chunks that load packages only implicitly ([Figures and tables](#figures-and-tables)), the notebooks' kernels and `setup` cell, and that every notebook runs top to bottom with `make notebooks` (this finds cells that were run out of order).

## Adopting the template

Rolling the template out to a lecture (`lecture_<name>`) is done in a branch of the lecture repo: the setup (steps 1 to 4) in one commit, then one chapter at a time.

- **Requirements:** bash, curl and tar (Git Bash is enough on Windows), the toolchain in [Outputs and build](#outputs-and-build), and the packages the lecture's notebooks need (its environment file, [Notebooks](#notebooks)).

1. **Before the setup**, look at `exercises/`:
   - The setup replaces `exercises/Makefile`, `README.md`, `quarto.mk`, `_quarto.yml` and `.gitignore` ([Files and ownership](#files-and-ownership)). If the lecture has its own files of these names that are still needed (e.g. a `Makefile` that builds the legacy sheets), rename them first, e.g. `git mv exercises/Makefile exercises/legacy.mk`. The script names the files it replaced.
   - Every folder whose `Makefile` includes `../quarto.mk` becomes a chapter that `make all` and `make check` build. If an earlier Quarto setup of the lecture has such folders that hold no sheets (e.g. SL's `-quarto` folders, inputs of a text generator), remove the include there.
2. **Set up**, from the lecture root: create `exercises/_lecture.yml` with the course subtitle, then copy the template files into `exercises/` and the CI workflow into `.github/workflows/`. Chapters, data and legacy folders are not touched.

   ```sh
   mkdir -p exercises
   echo 'subtitle: "[<course name>](<course website>)"' > exercises/_lecture.yml
   curl -fsSL -o update-exercises.sh https://raw.githubusercontent.com/slds-lmu/lecture_service/main/exercises-template/_quarto/update-exercises.sh
   bash update-exercises.sh
   rm update-exercises.sh
   ```

   Without a course website: `subtitle: "<course name>"`. Keep the quotes: YAML reads a value starting with `[` as a list. To use a lecture_service branch, give it as the argument of `bash update-exercises.sh`.
   The script lists the files of an earlier `exercises/_quarto/` that it deleted. A sheet that still uses one of them (an include, a sourced R helper) stops every render of the project: restore what the lecture needs with git into `exercises/_lecture/` and change the paths in the sheets; an old copy of the math macros is replaced by the sheet header ([Sheet header](#sheet-header)).
3. **Check the whole project:** `make deps` and `make check` in `exercises/`. Quarto reads every `.qmd` of the project at each render, so one broken include stops all renders; fix such errors before converting sheets. Without chapters, `make check` passes and says that nothing was checked.
4. **Lecture documents:** add to the lecture's `AGENTS.md` (if any) that exercise sheets follow `exercises/README.md`, and update what contradicts this README, e.g. a rule against committing `exercises-pdf/` or a README describing the old build. Remove scripts that rewrite notebook kernels ([Notebooks](#notebooks)).
5. **Sheets, one chapter at a time:** LaTeX, Rnw or Rmd sheets as in [Converting existing sheets](#converting-existing-sheets), sheets in Quarto as in [Quarto sheets](#quarto-sheets). Then `make notebooks`, `make all`, compare the new PDFs page by page with the old ones (every exercise, solution, figure and number is there) and `make check`.
6. **Afterwards:** point the course website to the new PDFs, delete the old ones and what the template replaces (e.g. the lecture's old setup documentation, unused environment files).

- **`_lecture.yml`** holds what differs between lectures. Example (I2ML):

  ```yaml
  subtitle: "[Introduction to Machine Learning](https://slds-lmu.github.io/i2ml/)"
  ```

  Further Quarto options for all sheets of the lecture can go here as well. The file is merged into `_quarto.yml`: single values set in `_lecture.yml` win, lists are combined (e.g. `filters: [_lecture/extra.lua]` runs in addition to the shared filters). Write options that `_quarto.yml` sets as a list as a list as well, e.g. an extra LaTeX package for all PDFs:

  ```yaml
  format:
    pdf:
      include-in-header:
        - text: \usepackage{<package>}
  ```

  Without the `-`, the entry replaces the template's LaTeX preamble and the render fails. Files these options refer to belong in `exercises/_lecture/`. Without `_lecture.yml`, Quarto renders the sheets without the subtitle and without a warning.
  Quarto treats a value that matches the name of a file or folder as a path, so a subtitle without link that equals a chapter name (e.g. `Demo` next to `demo/`) comes out as `../Demo`.
- **Update** with `make update` in `exercises/` (`branch=<name>` for a lecture_service branch). It downloads lecture_service, replaces the template files and the CI workflow ([Files and ownership](#files-and-ownership)) and names the lecture's own files it replaced or deleted. Review the changes with `git diff`, re-render the sheets if the layout changed, and commit.
- **CI:** the workflow `.github/workflows/pr-exercise-check.yaml`, installed by the setup and by every update, runs the render check (`make check`, [Outputs and build](#outputs-and-build)) on pull requests that change `exercises/` or `latex-math/` and uploads the rendered files. Change it only in the template.

## Design decision: code lives in notebooks

- **Rule:** all R and Python code of a sheet (code handed out with a task and solution code) is stored in one Jupyter notebook per language, `sol_<sheet>_R.ipynb` and `sol_<sheet>_py.ipynb`, and embedded into the `.qmd`. The `.qmd` holds text, math and tables, plus hidden `{r}` chunks that only draw figures ([Figures and tables](#figures-and-tables)).
- **Why not code chunks in the `.qmd`:**
  - *Both languages run natively.* A `.qmd` runs one engine with one kernel: under knitr (the engine of the sheets), Python runs through reticulate inside R; under the Jupyter engine with a Python kernel, R chunks are not executed but come out as plain text (tested with Quarto 1.7.27). The notebooks run in the kernels `ir` and `python3` ([Notebooks](#notebooks)), as students run them.
  - *Students get the code as notebooks* from the sheet's "Notebooks" list. With code in the `.qmd`, a generator would have to split it back into notebooks.
  - *Rendering does not run solution code:* it is fast, needs neither the R nor the Python ML environment, gives the same results every time (no newly drawn random numbers) and doesn't repeat slow computations (tuning, nested resampling, neural networks). Quarto's `freeze` doesn't help: it is skipped when single files are rendered, as the Makefile does.
- **Accepted costs** (handled by [Notebooks](#notebooks) and the [checklist](#checklist-before-committing)): embedded output can be out of date (re-run the notebooks before rendering), and embeds need cell labels and, inside a subtask, an `.indent` block ([Layout](#layout)).
