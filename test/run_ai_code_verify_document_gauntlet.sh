#!/usr/bin/env bash
# Gauntlet for the "Generate verification document" task file action.
# Set AI_CODE_PACKAGE_DIR to an isolated package directory that contains
# only the CI dependencies (compat, transient, magit, annotate) when the
# personal ~/.emacs.d/elpa would interfere.

set -euo pipefail

script_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
repo_root=$(cd -- "$script_dir/.." && pwd)
task_tmp_dir=$(mktemp -d "${TMPDIR:-/tmp}/ai-code-verify-document-gauntlet.XXXXXX")

cleanup() {
  case "$task_tmp_dir" in
    "${TMPDIR:-/tmp}"/ai-code-verify-document-gauntlet.*)
      rm -rf -- "$task_tmp_dir"
      ;;
  esac
}

trap cleanup EXIT

cd "$repo_root"

emacs --version | sed -n '1p'
git --version
perl -e 'printf "perl %vd\n", $^V'

package_init="(progn (require 'package)
  $( [ -n "${AI_CODE_PACKAGE_DIR:-}" ] && echo "(setq package-user-dir \"$AI_CODE_PACKAGE_DIR\")" )
  (package-initialize)
  (setq load-prefer-newer t native-comp-enable-subr-trampolines nil))"

run_focused_tests() {
  local source_dir=$1

  emacs -Q --batch --eval "$package_init" \
    -L "$source_dir" -L "$repo_root" -L test \
    -l test/test_00-bootstrap.el -l ert \
    -l "$source_dir/test_ai-code-verify.el" \
    -l "$source_dir/test_ai-code.el" \
    -l "$source_dir/test_ai-code-doc.el" \
    --eval '(ert-run-tests-batch-and-exit
             "\\(generate-document\\|generate-verification-document\\|task-file-action\\|derive-architecture-document\\)")'
}

copy_files() {
  cp ai-code-verify.el ai-code.el ai-code-doc.el \
    test/test_ai-code-verify.el test/test_ai-code.el test/test_ai-code-doc.el "$1/"
}

run_mutant() {
  local description=$1
  local target_file=$2
  local expression=$3
  local mutant_dir="$task_tmp_dir/mutant"

  rm -rf -- "$mutant_dir"
  mkdir -p "$mutant_dir"
  copy_files "$mutant_dir"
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

# Focused tests on an unmutated copy prove the harness itself is green.
copy_files "$task_tmp_dir"
run_focused_tests "$task_tmp_dir"

# Full suite, as in .github/workflows/unit-tests.yml.
emacs -Q -batch -L . --eval "$package_init" \
  -l test/test_00-bootstrap.el -l ert \
  --eval "(mapc #'load-file (file-expand-wildcards \"test/test_*.el\"))" \
  -f ert-run-tests-batch-and-exit

# The changed modules must compile without new warnings of their own.
compile_log="$task_tmp_dir/compile.log"
emacs -Q --batch -L . --eval "$package_init" \
  --eval "(setq byte-compile-dest-file-function
                (lambda (f) (expand-file-name (concat (file-name-nondirectory f) \"c\") \"$task_tmp_dir\")))" \
  --eval '(dolist (f (list "ai-code-verify.el" "ai-code-doc.el"))
            (unless (byte-compile-file f) (kill-emacs 1)))' \
  >"$compile_log" 2>&1
if grep -E '^ai-code-(verify|doc)\.el:[0-9]+:[0-9]+: Warning' "$compile_log" \
    | grep -vE "(when|if)-let. is an obsolete macro"; then
  echo "New byte-compile warnings in changed modules" >&2
  exit 1
fi

git diff --check

run_mutant "default file name is not verify.org" \
  "ai-code-verify.el" \
  's/\Q(expand-file-name "verify.org" dir)\E/(expand-file-name "verify.txt" dir)/'
run_mutant "default directory ignores the task file" \
  "ai-code-verify.el" \
  's/\Q(file-name-directory buffer-file-name)\E/default-directory/'
run_mutant "drop the task context" \
  "ai-code-verify.el" \
  's/\Q(when context\E/(when nil/'
run_mutant "keep skipped (blank) optional answers" \
  "ai-code-verify.el" \
  's/\Q(unless (string-empty-p answer) answer)\E/answer/'
run_mutant "drop the task file action choice" \
  "ai-code.el" \
  's/\Q("Generate deployment verification document" . ai-code-verify-generate-deployment-document)\E//'
run_mutant "drop the target environment" \
  "ai-code-verify.el" \
  's/\Q(when environment\E/(when nil/'
run_mutant "drop the derive document choice" \
  "ai-code-doc.el" \
  's/\Q("Generate Deployment Verification Document" . ai-code-verify-generate-deployment-document)\E//'
run_mutant "keep the architecture-only prompt" \
  "ai-code-doc.el" \
  's/\Q"Derive document: "\E/"Derive architecture document: "/'
run_mutant "keep the architecture-only menu label" \
  "ai-code.el" \
  's/\Q("A" "Derive document"\E/("A" "Derive architecture document"/'

echo "Verify document gauntlet passed"
