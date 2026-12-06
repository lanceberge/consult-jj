#!/usr/bin/env bash
# Run the CI matrix with ./ci.sh [path-to-emacs-29.3] [path-to-emacs-31.1].
set -euo pipefail

jj --version | grep -Eq '^jj 0\.45\.1([-+ ]|$)' || { echo 'CI requires jj 0.45.1' >&2; exit 1; }
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

# Test the working copy in a plain Git repository, like actions/checkout.
invocation_dir=$PWD
cd "$(dirname "$0")"
git init -q "$work"
tar --exclude='*.elc' -cf - *.el extensions test | tar -xf - -C "$work"
cd "$work"
curl -fsSLo elisp-check.el https://raw.githubusercontent.com/leotaku/elisp-check/master/elisp-check.el

export JJ_CONFIG=/dev/null JJ_USER=CI JJ_EMAIL=ci@example.org GIT_CONFIG_GLOBAL=/dev/null
tests=()
for file in test/*-test.el; do tests+=(-l "$file"); done
status=0

build_melpa_archive() (
  git add -- consult-jj*.el extensions || return
  git -c user.name=CI -c user.email=ci@example.org commit -qm 'Build local consult-jj' || return

  mkdir -p package-build recipes packages || return
  for file in package-build.el package-build-badges.el package-recipe.el; do
    curl -fsSL "https://raw.githubusercontent.com/melpa/melpa/master/package-build/$file" -o "package-build/$file" || return
  done

  "$1" -Q --batch -L package-build -l package-build \
    --eval '(let ((recipe (list (quote consult-jj) :fetcher (quote git)
                               :url default-directory :files (quote (:defaults "extensions/*.el")))))
              (with-temp-file "recipes/consult-jj"
                (prin1 recipe (current-buffer))))' \
    --eval '(package-build-archive "consult-jj")'
)

run_version() {
  local version=$1 emacs=$2
  if [[ $emacs == */* && $emacs != /* ]]; then emacs=$invocation_dir/$emacs; fi
  if [[ $("$emacs" -Q --batch --eval '(princ emacs-version)') != "$version" ]]; then
    echo "CI requires Emacs $version at $emacs" >&2
    status=1
    return
  fi

  echo "Package checks (Emacs $version): load, byte-compile, package-lint, Checkdoc"
  "$emacs" --init-directory="$work/melpa-$version" -Q --batch -l ./elisp-check.el \
    --eval '(setq elisp-check-warnings-as-errors t)' \
    --eval '(elisp-check-run "melpa" "consult-jj.el" t)' || status=1

  echo "ert (Emacs $version)"
  local batch=("$emacs" --init-directory="$work/ert-$version" -Q --batch -l package -f package-initialize)
  "${batch[@]}" -f package-refresh-contents --eval "(mapc #'package-install '(consult embark vertico))" &&
    "${batch[@]}" -L . -L extensions -l consult-jj-embark -l vertico \
      "${tests[@]}" -f ert-run-tests-batch-and-exit || status=1

  if [[ $version == 31.1 ]]; then
    echo "MELPA archive build (Emacs $version)"
    if ! (build_melpa_archive "$emacs"); then status=1; fi
  fi
}

run_version 29.3 "${1:-emacs-29.3}"
run_version 31.1 "${2:-emacs-31.1}"
exit "$status"
