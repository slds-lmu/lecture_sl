#!/usr/bin/env bash
# Copies the exercise template (lecture_service/exercises-template/) into the exercises/
# folder of a lecture: for the first setup and for updates (`make update` in exercises/).
# Run it from the lecture root:
#
#   bash exercises/_quarto/update-exercises.sh [<branch>]    # <branch> of lecture_service, default main
#
# Replaces _quarto.yml, quarto.mk, Makefile, .gitignore, README.md and the whole _quarto/
# folder of exercises/, and installs the CI workflow .github/workflows/pr-exercise-check.yaml;
# touches nothing else (README.md#files-and-ownership). Names the lecture's own files it
# replaced or deleted. Needs bash, curl and tar.

set -euo pipefail

# The braces make bash read the whole script before it runs: the update replaces this file.
{
  [[ -d exercises ]] || { echo "error: no exercises/ folder here; run this from the lecture root" >&2; exit 1; }
  tmp="$(mktemp -d)"
  trap 'rm -rf "$tmp"' EXIT
  curl -fsSL "https://api.github.com/repos/slds-lmu/lecture_service/tarball/${1:-main}" |
    tar -xz -C "$tmp" --strip-components=1
  template="$tmp/exercises-template"
  # files of the same name that the lecture had itself (without the "lecture_service" of the
  # template's headers) are replaced below; name them, e.g. a Makefile with a legacy build
  own=""
  for f in _quarto.yml quarto.mk Makefile .gitignore README.md; do
    if [[ -f "exercises/$f" ]] && ! grep -q lecture_service "exercises/$f"; then own+="  exercises/$f"$'\n'; fi
  done
  # files of exercises/_quarto/ that the template doesn't have are deleted below; name them
  # too: a sheet that still uses one stops every render (lecture files belong in _lecture/)
  deleted=""
  if [[ -d exercises/_quarto ]]; then
    deleted=$(cd exercises/_quarto && find . -type f | sed 's|^\./||' |
      while read -r f; do [[ -e "$template/_quarto/$f" ]] || echo "  exercises/_quarto/$f"; done)
  fi
  cp "$template"/{_quarto.yml,quarto.mk,Makefile,.gitignore,README.md} exercises/
  rm -rf exercises/_quarto
  cp -R "$template/_quarto" exercises/_quarto
  mkdir -p .github/workflows
  cp "$template/pr-exercise-check.yaml" .github/workflows/
  echo "Updated exercises/ and .github/workflows/pr-exercise-check.yaml from lecture_service (${1:-main})."
  [[ -z "$own" ]] || printf 'Replaced, they were the lecture'"'"'s own files (old versions: git show HEAD:<file>; keep what is still needed under another name, e.g. exercises/legacy.mk):\n%s' "$own"
  [[ -z "$deleted" ]] || printf 'Deleted, not part of the template (if the lecture uses one: restore it with git into exercises/_lecture/ and change its paths):\n%s\n' "$deleted"
  echo "Review the changes (git diff) before committing them."
  exit
}
