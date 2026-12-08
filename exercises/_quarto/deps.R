# Used in: exercises/Makefile (make deps), .github/workflows/pr-exercise-check.yaml
#
# Installs the missing R packages the exercise sheets need to render: knitr and rmarkdown
# (Quarto's knitr engine) plus every package loaded in an R chunk of a sheet or in an R helper
# in _lecture/, found as library(), require(), requireNamespace() or pkg::. All R chunks count,
# whatever their chunk options, since e.g. eval=knitr::is_html_output() runs in the HTML render
# (renv::dependencies() skips such chunks). The notebooks are not scanned: rendering doesn't
# run them. Run it in exercises/: Rscript _quarto/deps.R

# lines of the R chunks of a sheet: the lines whose last code fence opens an R chunk
r_chunks = function(path) {
  lines = readLines(path, warn = FALSE, encoding = "UTF-8")
  fences = grep("^\\s*```", lines)
  last_fence = c(NA, fences)[findInterval(seq_along(lines), fences) + 1L]
  lines[grepl("^\\s*```+\\s*\\{r[ ,}]", lines[last_fence])]
}

helpers = unlist(lapply(Sys.glob("_lecture/*.R"), readLines, warn = FALSE))
text = paste(c(unlist(lapply(Sys.glob("*/*.qmd"), r_chunks)), helpers), collapse = "\n")
load_call = "\\b(library|require|requireNamespace)\\s*\\(\\s*[\"']?[A-Za-z][A-Za-z0-9.]*"
loaded = regmatches(text, gregexpr(load_call, text, perl = TRUE))[[1]]
namespaced = regmatches(text, gregexpr("\\b[A-Za-z][A-Za-z0-9.]*(?=:::?)", text, perl = TRUE))[[1]]
pkgs = unique(c("knitr", "rmarkdown", sub("^.*\\(\\s*[\"']?", "", loaded), namespaced))
pkgs = sort(setdiff(pkgs, rownames(installed.packages(priority = "base"))))
missing = setdiff(pkgs, rownames(installed.packages()))

cat("Packages the sheets need:", paste(pkgs, collapse = ", "), "\n")
cat("Not installed:", if (length(missing) > 0L) paste(missing, collapse = ", ") else "none", "\n")
if (length(missing) > 0L) {
  if (!requireNamespace("pak", quietly = TRUE)) {
    # pak's own repository has binaries for every platform, so CI doesn't compile it
    pak_repo = "https://r-lib.github.io/p/pak/stable/%s/%s/%s"
    pak_repo = sprintf(pak_repo, .Platform$pkgType, R.Version()$os, R.Version()$arch)
    install.packages("pak", repos = c(pak_repo, "https://cloud.r-project.org"))
  }
  pak::pak(missing)
}
