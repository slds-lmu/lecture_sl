# Text that runs into the right margin of a PDF (make check): the words of
# `pdftotext -bbox` whose right end lies more than 10 pt (3.5 mm) beyond the
# text area (A4 with 2 cm margins, _quarto.yml): long inline code or an inline
# formula that LaTeX can't break, a displayed formula or a table wider than the
# line. Up to 10 pt is accepted (e.g. an equation number, a closing bracket).
# Prints one line per page with the words in the margin; exit status 1 if any.
# Usage: pdftotext -bbox <file>.pdf - | awk -v pdf=<file>.pdf -f margins.awk
/<page / {
  page++
  match($0, /width="[0-9.]+"/)
  limit = substr($0, RSTART + 7, RLENGTH - 8) - 56.69 + 10
}
/<word / {
  match($0, /xMax="[0-9.]+"/)
  if (substr($0, RSTART + 6, RLENGTH - 7) + 0 > limit) {
    word = $0
    sub(/^.*">/, "", word)
    sub(/<\/word>.*$/, "", word)
    words[page] = words[page] " " word
    bad = 1
  }
}
END {
  for (p = 1; p <= page; p++)
    if (p in words)
      printf "FAILED: %s p. %d: text runs into the right margin:%s\n", pdf, p, substr(words[p], 1, 160)
  exit bad
}
