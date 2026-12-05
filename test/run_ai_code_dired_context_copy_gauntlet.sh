#!/usr/bin/env bash

# Gauntlet for the Dired-marked-items support in the "@" context copy actions
# (`ai-code-context-action' -> "Copy context" / "Copy context with full path").
#
# Layers: focused ERT, full ERT suite, byte compilation, checkdoc, whitespace
# check and scripted manual mutation of the changed forms.

set -euo pipefail

script_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
repo_root=$(cd -- "$script_dir/.." && pwd)
task_tmp_dir=$(mktemp -d "${TMPDIR:-/tmp}/ai-code-dired-context-copy-gauntlet.XXXXXX")

cleanup() {
  case "$task_tmp_dir" in
    "${TMPDIR:-/tmp}"/ai-code-dired-context-copy-gauntlet.*)
      rm -rf -- "$task_tmp_dir"
      ;;
  esac
}

trap cleanup EXIT

cd "$repo_root"

emacs --version | sed -n '1p'
git --version
perl -e 'printf "perl %vd\n", $^V'

copy_task_files() {
  local destination=$1

  cp ai-code-file.el "$destination/ai-code-file.el"
  cp test/test_ai-code-file.el "$destination/test_ai-code-file.el"
}

run_focused_tests() {
  local source_dir=$1
  local emacs_home="$task_tmp_dir/emacs.d/"

  emacs -Q --batch \
    --eval "(setq user-emacs-directory \"$emacs_home\" load-prefer-newer t)" \
    -L test/stubs -L "$source_dir" -L "$repo_root" \
    -l ert \
    -l "$source_dir/ai-code-file.el" \
    -l "$source_dir/test_ai-code-file.el" \
    --eval '(ert-run-tests-batch-and-exit
             "ai-code-test-\\(context-action\\|copy-file-context\\|add-context\\)")'
}

run_mutant() {
  local description=$1
  local target_file=$2
  local expression=$3
  local mutant_dir="$task_tmp_dir/mutant"

  rm -rf -- "$mutant_dir"
  mkdir -p "$mutant_dir"
  copy_task_files "$mutant_dir"
  perl -0pi -e "$expression" "$mutant_dir/$target_file"

  if cmp -s "$target_file" "$mutant_dir/$target_file"; then
    echo "Mutation did not change source: $description" >&2
    exit 1
  fi

  if run_focused_tests "$mutant_dir" >/dev/null 2>&1; then
    echo "Mutation survived: $description" >&2
    exit 1
  fi
  echo "Mutation killed: $description"
}

copy_task_files "$task_tmp_dir"

run_focused_tests "$task_tmp_dir"

# Full suite.  The gate compares the failing set against the recorded baseline
# so that pre-existing environment failures do not mask a regression.  The
# baseline is empty because every test passes here now; keep the comparison so
# an environment with its own known failures can record them again.  A suite
# that does not run at all is a failure.
#
# `package-user-dir' is neutralized because `test/test_00-bootstrap.el' crashes
# when more than one versioned copy of a package is installed locally; see the
# evidence report for that pre-existing limitation.
baseline_failures="$task_tmp_dir/baseline-failures.txt"
sort >"$baseline_failures" <<'BASELINE'
BASELINE

full_suite_log="$task_tmp_dir/full-suite.log"
set +e
emacs -batch -L . \
  --eval '(setq package-user-dir (expand-file-name "no-such-elpa" temporary-file-directory))' \
  -l ert \
  --eval "(mapc #'load-file (file-expand-wildcards \"test/test_*.el\"))" \
  -f ert-run-tests-batch-and-exit >"$full_suite_log" 2>&1
set -e

if ! grep -qE '^Ran [0-9]+ tests' "$full_suite_log"; then
  echo "Full suite did not run to completion" >&2
  tail -n 40 "$full_suite_log" >&2
  exit 1
fi

# `grep' finding nothing is the good case here, and `pipefail' would otherwise
# abort the script on an all-green suite.
{ grep -E '^ +FAILED' "$full_suite_log" || true; } \
  | sed -E 's/^ +FAILED +([0-9]+\/[0-9]+ +)?//; s/ +\(.*//' \
  | sort -u >"$task_tmp_dir/failures.txt"

grep -E '^Ran [0-9]+ tests' "$full_suite_log"

if ! new_failures=$(comm -13 "$baseline_failures" "$task_tmp_dir/failures.txt") \
   || [ -n "$new_failures" ]; then
  echo "New test failures versus baseline:" >&2
  echo "$new_failures" >&2
  exit 1
fi
echo "Full suite: no new failures versus the recorded baseline"

emacs -Q --batch \
  --eval "(setq user-emacs-directory \"$task_tmp_dir/emacs.d/\" load-prefer-newer t)" \
  -L test/stubs -L "$task_tmp_dir" -L . \
  -f batch-byte-compile \
  "$task_tmp_dir/ai-code-file.el" \
  "$task_tmp_dir/test_ai-code-file.el"

emacs -Q --batch -L test/stubs -L . -l checkdoc \
  --eval '(progn (checkdoc-file "ai-code-file.el")
                 (checkdoc-file "test/test_ai-code-file.el"))'

git diff --check

run_mutant "join marked Dired items with a space instead of a newline" \
  "ai-code-file.el" \
  's/\Qtargets\E\s+\Q"\n")))\E/targets " ")))/'
run_mutant "copy only the first marked Dired item" \
  "ai-code-file.el" \
  's/\Qtargets\E\s+\Q"\n")))\E/(list (car targets)) "\n")))/'
run_mutant "ignore Dired marks when copying context" \
  "ai-code-file.el" \
  's/\Q(targets (or (ai-code--dired-explicitly-marked-files)\E\s+\Q(list (or (ignore-errors\E/(targets (or nil (list (or (ignore-errors/'
run_mutant "drop the file-at-point fallback when nothing is marked" \
  "ai-code-file.el" \
  's/\Q(list (or (ignore-errors (dired-get-file-for-visit))\E\s+\Q(dired-current-directory))))\E/(list (dired-current-directory))))/'
run_mutant "ignore the full-path prefix argument" \
  "ai-code-file.el" \
  's/\Q(and git-root-truename (not arg))\E/git-root-truename/'
run_mutant "ignore Dired marks when adding context" \
  "ai-code-file.el" \
  's/\Q(targets (or (ai-code--dired-explicitly-marked-files)\E\s+\Q(when file-at-point\E/(targets (or nil (when file-at-point/'

echo "Dired context copy gauntlet passed"
