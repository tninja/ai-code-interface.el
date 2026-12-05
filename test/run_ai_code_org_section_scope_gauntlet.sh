#!/usr/bin/env bash

# Gauntlet for issue #509: choosing the Org section scope for AI prompts
# (`ai-code--org-section-candidates' and the `ai-code-implement-todo' funnel).
#
# Layers: focused ERT, full ERT suite against the recorded baseline, byte
# compilation, checkdoc, whitespace check and scripted mutation of the changed
# forms.

set -euo pipefail

script_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
repo_root=$(cd -- "$script_dir/.." && pwd)
task_tmp_dir=$(mktemp -d "${TMPDIR:-/tmp}/ai-code-org-section-scope-gauntlet.XXXXXX")

cleanup() {
  case "$task_tmp_dir" in
    "${TMPDIR:-/tmp}"/ai-code-org-section-scope-gauntlet.*)
      rm -rf -- "$task_tmp_dir"
      ;;
  esac
}

trap cleanup EXIT

cd "$repo_root"

emacs --version | sed -n '1p'
git --version
perl -e 'printf "perl %vd\n", $^V'

focused_selector='ai-code-test-\\(org-section\\|insert-prompt-org-summary\\|implement-todo-org\\|detect-todo-info-org\\|code-change-all-done\\|prompt-send-block-on-org-headline\\)'

copy_task_files() {
  local destination=$1

  cp ai-code-change.el "$destination/ai-code-change.el"
  cp ai-code-prompt-mode.el "$destination/ai-code-prompt-mode.el"
  cp test/test_ai-code-change.el "$destination/test_ai-code-change.el"
}

run_focused_tests() {
  local source_dir=$1
  local emacs_home="$task_tmp_dir/emacs.d/"

  emacs -Q --batch \
    --eval "(setq user-emacs-directory \"$emacs_home\" load-prefer-newer t)" \
    -L test/stubs -L "$source_dir" -L "$repo_root" \
    -l ert \
    -l "$source_dir/ai-code-change.el" \
    -l "$source_dir/test_ai-code-change.el" \
    --eval "(ert-run-tests-batch-and-exit \"$focused_selector\")"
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

# An empty focused run would make every mutant look dead, so assert the
# selector actually matches tests before trusting the mutation layer.
focused_log="$task_tmp_dir/focused.log"
run_focused_tests "$task_tmp_dir" 2>&1 | tee "$focused_log"
focused_count=$(sed -nE 's/^Ran ([0-9]+) tests.*/\1/p' "$focused_log" | tail -n 1)
if [ -z "$focused_count" ] || [ "$focused_count" -lt 14 ]; then
  echo "Focused selector matched $focused_count tests; expected at least 14" >&2
  exit 1
fi
echo "Focused suite: $focused_count tests"

# Full suite.  The gate compares the failing set against the recorded baseline
# so that pre-existing environment failures do not mask a regression.  The
# baseline is empty because every test passes here now; keep the comparison so
# an environment with its own known failures can record them again.  A suite
# that does not run at all is a failure.
#
# `package-user-dir' is neutralized because `test/test_00-bootstrap.el' crashes
# when more than one versioned copy of a package is installed locally.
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
  "$task_tmp_dir/ai-code-change.el" \
  "$task_tmp_dir/test_ai-code-change.el"

emacs -Q --batch -L test/stubs -L . -l checkdoc \
  --eval '(progn (checkdoc-file "ai-code-change.el")
                 (checkdoc-file "ai-code-prompt-mode.el")
                 (checkdoc-file "test/test_ai-code-change.el"))'

git diff --check

run_mutant "stop at the innermost Org section instead of climbing to ancestors" \
  "ai-code-change.el" \
  's/\Q(setq climbing (and (org-up-heading-safe) t))\E/(setq climbing nil)/'
run_mutant "keep DONE sections among the candidates" \
  "ai-code-change.el" \
  's/\Q(unless (or (org-entry-is-done-p)\E/(unless (or nil/; s/\Q DONE " heading-line\E/ NEVER-DONE " heading-line/'
run_mutant "ask the user to choose even when there is only one section" \
  "ai-code-change.el" \
  's/\Q((null (cdr candidates)) (car candidates))\E/((null (cdr candidates)) nil)/'
run_mutant "reference an unsaved buffer instead of inlining it" \
  "ai-code-change.el" \
  's/\Q(buffer-modified-p)\E/nil/'
run_mutant "hard-code the inline threshold instead of reading the defcustom" \
  "ai-code-change.el" \
  's/\Qai-code-org-section-inline-max-lines)))\E/10)))/'
run_mutant "let the Org section win over an active region" \
  "ai-code-change.el" \
  's/\Q(unless (region-active-p)\E/(progn/'
run_mutant "omit the line reference from the Org scope line" \
  "ai-code-change.el" \
  's/\Q(if org-reference (format " (%s)" org-reference) "")\E/""/'
run_mutant "inline oversized sections instead of pointing at the file range" \
  "ai-code-change.el" \
  's/\Q(unless org-inlined\E/(unless t/'
run_mutant "reject a point inside the section body" \
  "ai-code-change.el" \
  's/\Q(when (and (ignore-errors (org-back-to-heading t) t)\E/(when (and (org-at-heading-p) (ignore-errors (org-back-to-heading t) t)/'
run_mutant "anchor the result summary at point instead of the section end" \
  "ai-code-prompt-mode.el" \
  's/\Q(if anchor\E/(if nil/'

echo "Org section scope gauntlet passed"
