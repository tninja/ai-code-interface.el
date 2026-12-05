#!/usr/bin/env bash

# Gauntlet for fixing Ghostel session scroll-to-top on full TUI rebuilds
# (`ai-code-ghostel-image-preview.el').
#
# Layers:
#   1. Focused ERT suite (minimum 45 tests)
#   2. Full ERT suite compared against recorded pre-edit baseline
#   3. Batch byte-compilation (0 warnings gate)
#   4. Checkdoc + whitespace lint (0 warnings gate + `git diff --check')
#   5. Real execution of end-to-end Pi/Ghostel full-rebuild reproduction
#   6. Scripted manual mutation testing (4 non-equivalent mutants)

set -euo pipefail

script_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
repo_root=$(cd -- "$script_dir/.." && pwd)
source_override_dir="${AI_CODE_GAUNTLET_SOURCE_DIR:-}"
skip_full_suite="${AI_CODE_GAUNTLET_SKIP_FULL_SUITE:-0}"
task_tmp_dir=$(mktemp -d "${TMPDIR:-/tmp}/ai-code-ghostel-scroll-gauntlet.XXXXXX")

cleanup() {
  case "$task_tmp_dir" in
    "${TMPDIR:-/tmp}"/ai-code-ghostel-scroll-gauntlet.*)
      rm -rf -- "$task_tmp_dir"
      ;;
  esac
}

trap cleanup EXIT

cd "$repo_root"

emacs --version | sed -n '1p'
git --version
perl -e 'printf "perl %vd\n", $^V'

focused_selector='^test-ai-code-ghostel-image-preview--'

stage_task_files() {
  local destination=$1
  local origin=${2:-$repo_root}

  cp "$origin/ai-code-ghostel-image-preview.el" "$destination/ai-code-ghostel-image-preview.el"
  cp "$origin/test/test_ai-code-ghostel-image-preview.el" "$destination/test_ai-code-ghostel-image-preview.el" 2>/dev/null \
    || cp "$repo_root/test/test_ai-code-ghostel-image-preview.el" "$destination/test_ai-code-ghostel-image-preview.el"
}

run_focused_tests() {
  local source_dir=$1

  emacs -Q --batch \
    --eval '(setq load-prefer-newer t)' \
    -L test/stubs -L "$source_dir" -L "$repo_root" \
    -l ert \
    -l "$source_dir/ai-code-ghostel-image-preview.el" \
    -l "$source_dir/test_ai-code-ghostel-image-preview.el" \
    --eval "(ert-run-tests-batch-and-exit \"$focused_selector\")"
}

check_byte_compile() {
  local source_dir=$1
  local bc_dir="$task_tmp_dir/byte-compile"
  local bc_log="$task_tmp_dir/byte-compile.log"

  rm -rf -- "$bc_dir"
  mkdir -p "$bc_dir"
  stage_task_files "$bc_dir" "$source_dir"

  emacs -Q --batch \
    --eval '(setq load-prefer-newer t)' \
    -L test/stubs -L "$bc_dir" -L "$repo_root" \
    -f batch-byte-compile \
    "$bc_dir/ai-code-ghostel-image-preview.el" \
    "$bc_dir/test_ai-code-ghostel-image-preview.el" >"$bc_log" 2>&1

  local warnings
  warnings=$({ grep -E '(^|/)(ai-code-ghostel-image-preview|test_ai-code-ghostel-image-preview)\.el:[0-9]+:.*Warning:' "$bc_log" || true; } | wc -l | tr -d ' ')
  if [ "$warnings" -ne 0 ]; then
    echo "Byte-compile gate failed: $warnings warning(s)" >&2
    grep -E '(^|/)(ai-code-ghostel-image-preview|test_ai-code-ghostel-image-preview)\.el:[0-9]+:.*Warning:' "$bc_log" >&2 || true
    return 1
  fi
  echo "Byte-compile gate: 0 warnings"
}

check_checkdoc() {
  local source_dir=$1
  local cd_log="$task_tmp_dir/checkdoc.log"

  emacs -Q --batch -L test/stubs -L "$source_dir" -L "$repo_root" -l checkdoc \
    --eval "(dolist (f (list \"$source_dir/ai-code-ghostel-image-preview.el\"
                             \"$source_dir/test_ai-code-ghostel-image-preview.el\"))
              (checkdoc-file f))" >"$cd_log" 2>&1

  local warnings
  warnings=$({ grep -E '\.el:[0-9]+:' "$cd_log" || true; } | wc -l | tr -d ' ')
  if [ "$warnings" -ne 0 ]; then
    echo "Checkdoc gate failed: $warnings warning(s)" >&2
    cat "$cd_log" >&2
    return 1
  fi
  echo "Checkdoc gate: 0 warnings"
}

run_real_execution() {
  local source_dir=$1
  local repro_el="$task_tmp_dir/repro.el"

  cat <<'EOF' > "$repro_el"
(require 'cl-lib)
(let ((buf (generate-new-buffer " *pi-ghostel-repro*"))
      before-start)
  (set-window-buffer (selected-window) buf)
  (with-current-buffer buf
    (insert "\nWarning: MCP status\n\n")
    (dotimes (i 220)
      (insert (if (zerop (% i 5)) "\n" (format "row %03d\n" i))))
    (setq-local ai-code-ghostel-image-preview-mode t)
    (goto-char (point-min))
    (forward-line 123)
    (setq before-start (point)))
  (set-window-start (selected-window) before-start)
  (set-window-point (selected-window) (+ before-start 6))
  (cl-letf (((symbol-function 'ai-code-ghostel-image-preview--window-pixel-anchor-state)
             (lambda (_w) 'preserve))
            ((symbol-function 'ai-code-ghostel-image-preview--refresh-render-region)
             #'ignore))
    (ai-code-ghostel-image-preview--redraw-now-around
     (lambda (b &rest _)
       (with-current-buffer b
         (let ((old (buffer-string)))
           (erase-buffer)
           (insert "\nWarning: MCP status\nextra line\n\n" (substring old 21)))
         (set-window-point (selected-window) (point-min))))
     buf))
  (let ((after-start (window-start (selected-window)))
        (after-point (window-point (selected-window))))
    (unless (and (> after-start 500) (>= after-point after-start))
      (error "Viewport jumped unexpectedly: start=%d point=%d" after-start after-point))
    (princ (format "Real execution: viewport stayed at start=%d point=%d (never 1)\n"
                   after-start after-point))))
EOF

  emacs -Q --batch -L test/stubs -L "$source_dir" -L "$repo_root" \
    -l "$source_dir/ai-code-ghostel-image-preview.el" \
    -l "$repro_el"
}

run_mutant() {
  local base_dir=$1
  local description=$2
  local target_file=$3
  local expression=$4
  local mutant_dir="$task_tmp_dir/mutant"

  rm -rf -- "$mutant_dir"
  mkdir -p "$mutant_dir"
  stage_task_files "$mutant_dir" "$base_dir"
  perl -0pi -e "$expression" "$mutant_dir/$target_file"

  if cmp -s "$base_dir/$target_file" "$mutant_dir/$target_file"; then
    echo "Mutation did not change source: $description" >&2
    return 1
  fi

  if run_focused_tests "$mutant_dir" >/dev/null 2>&1; then
    echo "Mutation survived: $description" >&2
    return 1
  fi
  echo "Mutation killed: $description"
}

stage_dir="$task_tmp_dir/staged"
mkdir -p "$stage_dir"
stage_task_files "$stage_dir" "${source_override_dir:-$repo_root}"

# Layer 1: Focused ERT suite
focused_log="$task_tmp_dir/focused.log"
run_focused_tests "$stage_dir" >"$focused_log" 2>&1
focused_count=$(sed -nE 's/^Ran ([0-9]+) tests.*/\1/p' "$focused_log" | tail -n 1)
if [ -z "$focused_count" ] || [ "$focused_count" -lt 45 ]; then
  echo "Focused selector matched ${focused_count:-0} tests; expected at least 45" >&2
  cat "$focused_log" >&2
  exit 1
fi
echo "Focused suite: $focused_count/$focused_count passed"

# Layer 2: Full ERT suite
if [ "$skip_full_suite" != "1" ]; then
  baseline_failures="$task_tmp_dir/baseline-failures.txt"
  sort >"$baseline_failures" <<'BASELINE'
test-ai-code-editor-viewport-transport--auto-submit-waits-for-helper-release
test-ai-code-editor-viewport-transport--ensure-helper-round-trips-through-pty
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
  echo "Full suite: 0 new failures versus recorded baseline"
fi

# Layer 3: Byte compilation
check_byte_compile "$stage_dir"

# Layer 4: Checkdoc + whitespace lint
check_checkdoc "$stage_dir"
if [ -z "$source_override_dir" ]; then
  git diff --check
  echo "Whitespace gate: clean"
fi

# Layer 5: Real execution
run_real_execution "$stage_dir"

# Layer 6: Scripted manual mutation testing (4 non-equivalent mutants)
killed=0
total=4

run_mutant "$stage_dir" \
  "allow collapsed marker at point-min to match blank/duplicate start row" \
  "ai-code-ghostel-image-preview.el" \
  's/\Q((and (> marker (point-min))\E/((and (>= marker (point-min))/'
killed=$((killed + 1))

run_mutant "$stage_dir" \
  "disable nearby non-blank start-row search after non-identical rebuild" \
  "ai-code-ghostel-image-preview.el" \
  's/\Q(ai-code-ghostel-image-preview--find-nearby-start-row\E\s+\Qposition text)\E/nil/'
killed=$((killed + 1))

run_mutant "$stage_dir" \
  "skip bottom anchor when rebuild shrinks buffer shorter than saved start" \
  "ai-code-ghostel-image-preview.el" \
  's/\Q(> (plist-get state :start-position) (point-max))\E/nil/'
killed=$((killed + 1))

run_mutant "$stage_dir" \
  "restore raw collapsed point marker instead of offset on rebuilt preserve window" \
  "ai-code-ghostel-image-preview.el" \
  's/\Q(not (ai-code-ghostel-image-preview--state-rebuilt-p state))\E/t/'
killed=$((killed + 1))

echo "manual mutation: ${killed}/${total} killed"
