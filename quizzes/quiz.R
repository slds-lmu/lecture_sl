# Used in: quizzes/Makefile
#
# Quiz sources live in one YAML file per unit (<unit>/<unit>.yml). This script
#   - build:  validates a YAML source and writes <unit>-solutions.md (human-readable solution sheet)
#   - import: converts a Particify export into a YAML skeleton (one-off migration;
#             `why` and `slides` are left empty)
#   - new:    creates an empty YAML template for a new unit
#   - sessions: splits all units into one Particify import file per session (TSV, UTF-16 LE with
#             BOM), following a semester plan schedule-<semester>.yml; output: sessions/<semester>/
# import and new never overwrite an existing YAML source.
#
# Usage (working directory: quizzes/; <unit> = chapter name: its folder in slides/ without the number,
# e.g. regularization for slides/05-regularization; a slide chunk is a deck's path in slides/ without
# .tex, e.g. 05-regularization/02-l2):
#   Rscript quiz.R build  <unit>/<unit>.yml
#   Rscript quiz.R import <particify-export.csv> <unit>/<unit>.yml
#   Rscript quiz.R new    <unit>/<unit>.yml
#   Rscript quiz.R sessions schedule-<semester>.yml
#   Rscript quiz.R coverage <unit>/<unit>.yml     (slide references per chunk of the chapter)

options(warn = 1L)
suppressWarnings(library(yaml))

particify_cols = c("format", "body", "additionalText", "options", "correctOptions", "multiple",
  "abstentionsAllowed", "duration")
slides_dir = file.path("..", "slides")
slides_pdf_dir = file.path("..", "..", "slides-pdf") # relative to the generated solutions file
# deck slides/<NN>-<chapter>/<NN>-<topic>.tex is published as slides-pdf/<NN>-<chapter>/<NN>-<chapter>-<NN>-<topic>.pdf
utf16_bom = as.raw(c(0xff, 0xfe))

fail = function(where, msg) stop(sprintf("%s: %s", where, msg), call. = FALSE)

# ---- Encoding helpers ------------------------------------------------------------------------

# Particify exports are UTF-16 LE with BOM; some older exports are plain UTF-8
read_text = function(path) {
  raw = readBin(path, "raw", file.info(path)$size)
  has_bom = length(raw) >= 2L && identical(raw[1:2], utf16_bom)
  text = if (has_bom) iconv(list(raw[-(1:2)]), from = "UTF-16LE", to = "UTF-8") else rawToChar(raw)
  Encoding(text) = "UTF-8"
  text
}

write_utf16 = function(text, path) {
  writeBin(c(utf16_bom, iconv(text, from = "UTF-8", to = "UTF-16LE", toRaw = TRUE)[[1]]), path)
}

# ---- Read and validate a YAML source ---------------------------------------------------------

# chunk: deck path in slides/ without .tex, e.g. 05-regularization/02-l2
find_chunk = function(chunk) {
  tex = file.path(slides_dir, paste0(chunk, ".tex"))
  tex[grepl("^[0-9]{2}-[^/]+/[0-9]{2}-[^/]+$", chunk) & file.exists(tex)]
}

# chapter folder of a unit: slides/<NN>-<unit>
chapter_dir = function(unit) Sys.glob(file.path(slides_dir, paste0("[0-9][0-9]-", unit)))

is_flag = function(x) is.logical(x) && length(x) == 1L && !is.na(x)
is_string = function(x) is.character(x) && length(x) == 1L && !is.na(x)

check_statement = function(s, where) {
  if (!is_string(s$text)) fail(where, "`text` missing")
  if (grepl("\n", s$text, fixed = TRUE)) fail(where, "`text` must not contain line breaks (use `>-`)")
  if (!is_flag(s$correct)) fail(where, "`correct` must be true or false")
  if (is.null(s$why)) s$why = ""
  if (!nzchar(s$why)) warning(where, ": `why` is empty", call. = FALSE)
  if (length(s$slides) == 0L) warning(where, ": `slides` is empty", call. = FALSE)
  for (ref in s$slides) {
    tex = find_chunk(ref$chunk)
    if (length(tex) == 0L) {
      warning(where, ": slide chunk `", ref$chunk, "` not found", call. = FALSE)
      next
    }
    src = read_tex(tex[1])
    if (!is.null(ref$frame) && !grepl(ref$frame, src, fixed = TRUE)) {
      warning(where, ": frame `", ref$frame, "` not found in ", ref$chunk, call. = FALSE)
    }
    if (!is.null(ref$anchor) && !grepl(squish(ref$anchor), src, fixed = TRUE)) {
      warning(where, ": anchor `", ref$anchor, "` not found in ", ref$chunk, call. = FALSE)
    }
  }
  s
}

# slide source without comment lines, whitespace normalized (anchors may span line breaks)
read_tex = function(path) {
  lines = readLines(path, warn = FALSE)
  squish(paste(lines[!grepl("^\\s*%", lines)], collapse = " "))
}

squish = function(x) gsub("\\s+", " ", trimws(x))

read_quiz = function(path) {
  quiz = read_yaml(path)
  if (!is_string(quiz$title)) fail(path, "`title` missing")
  if (length(quiz$questions) == 0L) fail(path, "no `questions`")
  defaults = modifyList(list(multiple = TRUE, abstentions = TRUE, duration = 0L), as.list(quiz$defaults))

  quiz$questions = lapply(seq_along(quiz$questions), function(i) {
    q = modifyList(defaults, quiz$questions[[i]])
    where = sprintf("%s, question %i", path, i)
    if (!is_string(q$body)) fail(where, "`body` missing")
    if (is.null(q$additional_text)) q$additional_text = ""
    if (!is_flag(q$multiple) || !is_flag(q$abstentions)) fail(where, "`multiple`/`abstentions` must be true/false")
    if (length(q$statements) < 2L) fail(where, "needs at least 2 statements")

    q$statements = lapply(seq_along(q$statements), function(j) {
      check_statement(q$statements[[j]], sprintf("%s, statement %i", where, j))
    })

    texts = vapply(q$statements, `[[`, "", "text")
    if (anyDuplicated(texts)) fail(where, "statement texts must be unique (Particify matches answers by text)")
    n_correct = sum(vapply(q$statements, `[[`, TRUE, "correct"))
    if (!q$multiple && n_correct != 1L) fail(where, "single-choice question needs exactly one correct statement")
    q
  })

  # optional pool of spare statements: validated and listed in the solution sheet, never sent to Particify
  quiz$reserve = lapply(seq_along(quiz$reserve), function(j) {
    check_statement(quiz$reserve[[j]], sprintf("%s, reserve statement %i", path, j))
  })
  quiz
}

# ---- Writers ---------------------------------------------------------------------------------

quote_field = function(x) paste0("\"", gsub("\"", "\"\"", x, fixed = TRUE), "\"")
format_flag = function(x) if (x) "true" else "false"

write_particify = function(quiz, path) {
  rows = vapply(quiz$questions, function(q) {
    texts = vapply(q$statements, `[[`, "", "text")
    correct = vapply(q$statements, `[[`, TRUE, "correct")
    fields = c(
      "CHOICE",
      quote_field(q$body),
      if (nzchar(q$additional_text)) quote_field(q$additional_text) else "",
      quote_field(paste(texts, collapse = "\n")),
      quote_field(paste(texts[correct], collapse = "\n")),
      format_flag(q$multiple),
      format_flag(q$abstentions),
      as.character(q$duration)
    )
    paste(fields, collapse = "\t")
  }, "")
  write_utf16(paste0(paste(c(paste(particify_cols, collapse = "\t"), rows), collapse = "\n"), "\n"), path)
}

format_slide_ref = function(ref) {
  chapter = dirname(ref$chunk)
  pdf = file.path(slides_pdf_dir, chapter, paste0(chapter, "-", basename(ref$chunk), ".pdf"))
  out = sprintf("[%s](%s)", ref$chunk, pdf)
  if (!is.null(ref$frame)) out = sprintf("%s, frame \u201c%s\u201d", out, ref$frame)
  if (!is.null(ref$anchor)) out = sprintf("%s: \u201c\u2026%s\u2026\u201d", out, squish(ref$anchor))
  out
}

format_statement = function(s, label) {
  verdict = if (s$correct) "true \u2705" else "false \u274c"
  slides = if (length(s$slides) == 0L) "_(missing)_" else paste(vapply(s$slides, format_slide_ref, ""), collapse = "; ")
  c("",
    sprintf("### %s: %s", label, verdict),
    "",
    s$text,
    "",
    sprintf("**Why:** %s", if (nzchar(s$why)) s$why else "_(missing)_"),
    "",
    sprintf("**Slides:** %s", slides))
}

write_solutions = function(quiz, path, source) {
  lines = c(
    sprintf("# %s: solutions", quiz$title),
    "",
    sprintf("<!-- Generated from %s by quiz.R. Do not edit; edit the YAML source instead. -->", basename(source))
  )
  for (i in seq_along(quiz$questions)) {
    q = quiz$questions[[i]]
    lines = c(lines, "", sprintf("## Question %i: %s", i, q$body))
    if (nzchar(q$additional_text)) lines = c(lines, "", q$additional_text)
    for (j in seq_along(q$statements)) lines = c(lines, format_statement(q$statements[[j]], sprintf("%i.%i", i, j)))
  }
  if (length(quiz$reserve) > 0L) {
    lines = c(lines, "", "## Reserve (not used in Particify)")
    for (j in seq_along(quiz$reserve)) lines = c(lines, format_statement(quiz$reserve[[j]], sprintf("R%i", j)))
  }
  writeLines(lines, path, useBytes = TRUE)
}

build = function(source) {
  quiz = read_quiz(source)
  stem = sub("\\.ya?ml$", "", source)
  write_solutions(quiz, paste0(stem, "-solutions.md"), source)
  message("Built ", stem, "-solutions.md")
}

# ---- Import a Particify export into a YAML skeleton -------------------------------------------

yaml_quote = function(x) paste0("'", gsub("'", "''", x, fixed = TRUE), "'")

# folded block scalar: readable for long texts, no escaping needed (also for LaTeX)
yaml_folded = function(key, value, indent) {
  pad = strrep(" ", indent)
  if (!nzchar(value)) return(paste0(pad, key, ": ''"))
  c(paste0(pad, key, ": >-"), paste0(pad, "  ", strwrap(value, width = 100L - indent - 2L)))
}

# protect existing sources from being overwritten; units should match a slides chapter
check_new_target = function(target) {
  if (file.exists(target)) fail(target, "already exists, not overwriting (edit it directly or delete it first)")
  unit = basename(dirname(target))
  if (length(chapter_dir(unit)) != 1L) fail(unit, "no chapter folder slides/<NN>-<unit>/")
  dir.create(dirname(target), showWarnings = FALSE, recursive = TRUE)
}

# whitespace is normalized (double spaces, line ends) so the YAML can be wrapped safely
split_options = function(x) squish(strsplit(x, "\n", fixed = TRUE)[[1]])

import_particify = function(export, target) {
  check_new_target(target)
  text = read_text(export)
  sep = if (grepl("\t", sub("\n.*", "", text), fixed = TRUE)) "\t" else ","
  df = read.table(text = text, sep = sep, header = TRUE, quote = "\"", colClasses = "character",
    comment.char = "", na.strings = character(0L), check.names = FALSE, encoding = "UTF-8")
  if (!all(c("format", "body", "options", "correctOptions") %in% names(df))) fail(export, "unexpected columns")
  if (any(df$format != "CHOICE")) fail(export, "only CHOICE questions are supported")
  if (is.null(df$duration)) df$duration = "0"

  defaults = list(
    multiple = names(which.max(table(df$multiple))) == "true",
    abstentions = names(which.max(table(df$abstentionsAllowed))) == "true",
    duration = as.integer(names(which.max(table(df$duration))))
  )
  title = sub("_[0-9]+_[0-9]{8}-[0-9]{4}$", "", tools::file_path_sans_ext(basename(export)))

  lines = c(
    paste0("title: ", yaml_quote(title)),
    "defaults:",
    paste0("  multiple: ", format_flag(defaults$multiple)),
    paste0("  abstentions: ", format_flag(defaults$abstentions)),
    paste0("  duration: ", defaults$duration),
    "",
    "questions:"
  )
  for (i in seq_len(nrow(df))) {
    row = df[i, ]
    options = split_options(row$options)
    correct = split_options(row$correctOptions)
    if (!all(correct %in% options)) fail(export, sprintf("row %i: correct option not among options", i))
    lines = c(lines, paste0("  - body: ", yaml_quote(trimws(row$body))))
    if (!is.null(row$additionalText) && nzchar(trimws(row$additionalText))) {
      lines = c(lines, yaml_folded("additional_text", trimws(row$additionalText), 4L))
    }
    if ((row$multiple == "true") != defaults$multiple) lines = c(lines, paste0("    multiple: ", row$multiple))
    if ((row$abstentionsAllowed == "true") != defaults$abstentions) {
      lines = c(lines, paste0("    abstentions: ", row$abstentionsAllowed))
    }
    if (as.integer(row$duration) != defaults$duration) lines = c(lines, paste0("    duration: ", row$duration))
    lines = c(lines, "    statements:")
    for (opt in options) {
      st = yaml_folded("text", opt, 8L)
      st[1] = sub("^        ", "      - ", st[1])
      lines = c(lines, st,
        paste0("        correct: ", format_flag(opt %in% correct)),
        "        why: ''",
        "        slides: []",
        "")
    }
  }
  writeLines(sub("\\s+$", "", lines[seq_len(length(lines) - 1L)]), target, useBytes = TRUE)

  # sanity check: re-read the skeleton and compare with the export
  quiz = suppressWarnings(read_quiz(target))
  for (i in seq_len(nrow(df))) {
    texts = vapply(quiz$questions[[i]]$statements, `[[`, "", "text")
    if (!identical(texts, split_options(df$options[i]))) {
      file.remove(target)
      fail(target, sprintf("question %i does not round-trip, nothing written", i))
    }
  }
  message("Wrote ", target, " (", nrow(df), " questions)")
}

# ---- Template for a new unit ----------------------------------------------------------------

new_quiz = function(target) {
  check_new_target(target)
  statement = function(j) c(
    "      - text: >-",
    sprintf("          TODO statement %i", j),
    "        correct: false",
    "        why: ''",
    "        slides: []",
    "")
  lines = c(
    "# Fields per statement: text (shown in Particify, LaTeX allowed), correct (true/false),",
    "# why (explanation for the solution sheet), slides (list of chunk + frame title), e.g.",
    "#   slides:",
    "#     - chunk: 05-regularization/02-l2",
    "#       frame: 'Ridge Regression / L2 Penalty'",
    paste0("title: ", yaml_quote(basename(dirname(target)))),
    "defaults:",
    "  multiple: true",
    "  abstentions: true",
    "  duration: 0",
    "",
    "questions:",
    "  - body: 'Which statements are true?'",
    "    statements:",
    unlist(lapply(1:4, statement))
  )
  writeLines(lines[seq_len(length(lines) - 1L)], target, useBytes = TRUE)
  message("Wrote ", target)
}

# ---- Split questions into lecture sessions --------------------------------------------------

read_schedule = function(path) {
  schedule = read_yaml(path)
  ids = vapply(schedule$sessions, `[[`, "", "id")
  if (anyDuplicated(ids)) fail(path, "session ids must be unique")
  chunks = unlist(lapply(schedule$sessions, `[[`, "chunks"))
  if (anyDuplicated(chunks)) fail(path, paste("chunk scheduled twice:", chunks[duplicated(chunks)][1]))
  missing = chunks[lengths(lapply(chunks, find_chunk)) == 0L]
  if (length(missing) > 0L) fail(path, paste("chunk not found in slides/:", paste(missing, collapse = ", ")))
  schedule
}

question_chunks = function(q) {
  unique(unlist(lapply(q$statements, function(s) vapply(s$slides, `[[`, "", "chunk"))))
}

# a question belongs to the session of its last referenced chunk, unless it sets `session`
assign_session = function(q, schedule) {
  ids = vapply(schedule$sessions, `[[`, "", "id")
  if (!is.null(q$session)) {
    if (!q$session %in% ids) return(list(id = NA, reason = paste0("unknown session `", q$session, "`")))
    return(list(id = q$session))
  }
  chunks = question_chunks(q)
  if (length(chunks) == 0L) return(list(id = NA, reason = "no slide references"))
  pos = vapply(chunks, function(ch) {
    hit = which(vapply(schedule$sessions, function(se) ch %in% se$chunks, TRUE))
    if (length(hit) == 0L) NA_integer_ else hit
  }, 1L)
  if (anyNA(pos)) return(list(id = NA, reason = paste("not scheduled:", paste(chunks[is.na(pos)], collapse = ", "))))
  list(id = ids[max(pos)])
}

build_sessions = function(schedule_path) {
  pattern = "^schedule-(.+)\\.ya?ml$"
  if (!grepl(pattern, basename(schedule_path))) fail(schedule_path, "must be named schedule-<semester>.yml")
  out_dir = file.path("sessions", sub(pattern, "\\1", basename(schedule_path)))
  schedule = read_schedule(schedule_path)
  ids = vapply(schedule$sessions, `[[`, "", "id")
  by_session = setNames(vector("list", length(ids)), ids)

  for (source in Sys.glob("*/*.yml")) {
    quiz = suppressWarnings(read_quiz(source)) # content warnings are reported by `build`
    for (i in seq_along(quiz$questions)) {
      a = assign_session(quiz$questions[[i]], schedule)
      if (is.na(a$id)) {
        warning(sprintf("%s, question %i: no session (%s)", source, i, a$reason), call. = FALSE)
      } else {
        by_session[[a$id]] = c(by_session[[a$id]], list(quiz$questions[[i]]))
      }
    }
  }

  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  file.remove(Sys.glob(file.path(out_dir, "*-particify.csv"))) # drop stale sessions
  for (id in ids) {
    n = length(by_session[[id]])
    if (n == 0L) next
    write_particify(list(questions = by_session[[id]]), file.path(out_dir, paste0(id, "-particify.csv")))
    message(sprintf("%-40s %i question(s)", file.path(out_dir, id), n))
  }
}

# ---- Coverage: how often each slide chunk of the chapter is referenced -------------------------

coverage = function(source) {
  quiz = suppressWarnings(read_quiz(source))
  unit = basename(dirname(source))
  dir = chapter_dir(unit)
  if (length(dir) != 1L) fail(unit, "no chapter folder slides/<NN>-<unit>/")
  # decks in the order of their numbers (there is no chapter-order.tex since the slidemk migration)
  chunks = file.path(basename(dir), sub("\\.tex$", "", basename(Sys.glob(file.path(dir, "[0-9][0-9]-*.tex")))))
  refs = function(sts) unlist(lapply(sts, function(s) vapply(s$slides, `[[`, "", "chunk")))
  used = refs(unlist(lapply(quiz$questions, `[[`, "statements"), recursive = FALSE))
  reserve = refs(quiz$reserve)
  for (ch in chunks) {
    message(sprintf("%-50s %3i in questions, %i in reserve", ch, sum(used == ch), sum(reserve == ch)))
  }
}

# ---- CLI -------------------------------------------------------------------------------------

args = commandArgs(trailingOnly = TRUE)
if (length(args) == 2L && args[1] == "build") {
  build(args[2])
} else if (length(args) == 3L && args[1] == "import") {
  import_particify(args[2], args[3])
} else if (length(args) == 2L && args[1] == "new") {
  new_quiz(args[2])
} else if (length(args) == 2L && args[1] == "sessions") {
  build_sessions(args[2])
} else if (length(args) == 2L && args[1] == "coverage") {
  coverage(args[2])
} else {
  stop("Usage: Rscript quiz.R build <unit>/<unit>.yml | import <export.csv> <unit>/<unit>.yml | ",
    "new <unit>/<unit>.yml | sessions schedule-<semester>.yml | coverage <unit>/<unit>.yml", call. = FALSE)
}
