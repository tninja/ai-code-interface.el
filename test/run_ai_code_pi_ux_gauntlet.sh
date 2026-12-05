#!/usr/bin/env bash

# Gauntlet for Pi out-of-the-box UX & MCP codemode improvements
# (`ai-code-mcp-agent.el', `ai-code-backends-infra.el', `ai-code-pi.el').
#
# Layers:
#   1. Focused ERT suite (with minimum test-count gate)
#   2. Full ERT suite compared against recorded pre-edit baseline
#   3. Batch byte-compilation with per-file warning-count gate
#   4. Documentation & whitespace lint (`checkdoc-file' output gate + `git diff --check')
#   5. Real execution (Emacs generates Pi `.js' extension -> Node ESM `import()' +
#      mock `pi.registerMcpServer' runtime check + real `pi --help' flag verification)
#   6. Scripted manual mutation testing (5 non-equivalent mutants across all 3 source files)

set -euo pipefail

script_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
repo_root=$(cd -- "$script_dir/.." && pwd)
source_override_dir="${AI_CODE_GAUNTLET_SOURCE_DIR:-}"
skip_full_suite="${AI_CODE_GAUNTLET_SKIP_FULL_SUITE:-0}"
task_tmp_dir=$(mktemp -d "${TMPDIR:-/tmp}/ai-code-pi-ux-gauntlet.XXXXXX")

cleanup() {
  case "$task_tmp_dir" in
    "${TMPDIR:-/tmp}"/ai-code-pi-ux-gauntlet.*)
      rm -rf -- "$task_tmp_dir"
      ;;
  esac
}

trap cleanup EXIT

cd "$repo_root"

emacs --version | sed -n '1p'
node --version
pi --version
git --version
perl -e 'printf "perl %vd\n", $^V'

focused_selector='^ai-code-test-\\(mcp-agent-pi-\\|pi-\\)'

stage_task_files() {
  local destination=$1
  local origin=${2:-$repo_root}

  cp "$origin/ai-code-mcp-agent.el" "$destination/ai-code-mcp-agent.el"
  cp "$origin/ai-code-backends-infra.el" "$destination/ai-code-backends-infra.el"
  cp "$origin/ai-code-pi.el" "$destination/ai-code-pi.el"
  cp "${origin}/test/test_ai-code-mcp-agent.el" "$destination/test_ai-code-mcp-agent.el" 2>/dev/null \
    || cp "$repo_root/test/test_ai-code-mcp-agent.el" "$destination/test_ai-code-mcp-agent.el"
  cp "${origin}/test/test_ai-code-pi.el" "$destination/test_ai-code-pi.el" 2>/dev/null \
    || cp "$repo_root/test/test_ai-code-pi.el" "$destination/test_ai-code-pi.el"
}

run_focused_tests() {
  local source_dir=$1

  emacs -Q --batch \
    --eval '(setq load-prefer-newer t)' \
    -L test/stubs -L "$source_dir" -L "$repo_root" \
    -l ert \
    -l "$source_dir/ai-code-backends-infra.el" \
    -l "$source_dir/ai-code-mcp-agent.el" \
    -l "$source_dir/ai-code-pi.el" \
    -l "$source_dir/test_ai-code-mcp-agent.el" \
    -l "$source_dir/test_ai-code-pi.el" \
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
    "$bc_dir/ai-code-mcp-agent.el" \
    "$bc_dir/ai-code-backends-infra.el" \
    "$bc_dir/ai-code-pi.el" \
    "$bc_dir/test_ai-code-mcp-agent.el" \
    "$bc_dir/test_ai-code-pi.el" >"$bc_log" 2>&1

  local impl_warnings
  impl_warnings=$({ grep -E '(^|/)(ai-code-mcp-agent|ai-code-backends-infra|ai-code-pi|test_ai-code-pi)\.el:[0-9]+:.*Warning:' "$bc_log" || true; } | wc -l | tr -d ' ')
  local mcp_test_warnings
  mcp_test_warnings=$({ grep -E '(^|/)test_ai-code-mcp-agent\.el:[0-9]+:.*Warning:' "$bc_log" || true; } | wc -l | tr -d ' ')

  if [ "$impl_warnings" -ne 0 ]; then
    echo "Byte-compile gate failed: $impl_warnings warning(s) in touched files" >&2
    grep -E '(^|/)(ai-code-mcp-agent|ai-code-backends-infra|ai-code-pi|test_ai-code-pi)\.el:[0-9]+:.*Warning:' "$bc_log" >&2 || true
    return 1
  fi
  if [ "$mcp_test_warnings" -gt 5 ]; then
    echo "Byte-compile gate failed: test_ai-code-mcp-agent.el warnings grew from 5 to $mcp_test_warnings" >&2
    grep -E '(^|/)test_ai-code-mcp-agent\.el:[0-9]+:.*Warning:' "$bc_log" >&2 || true
    return 1
  fi
  echo "Byte-compile gate: 0 warnings in implementation & test_ai-code-pi.el ($mcp_test_warnings/5 baseline in test_ai-code-mcp-agent.el)"
}

check_checkdoc() {
  local source_dir=$1
  local cd_log="$task_tmp_dir/checkdoc.log"

  emacs -Q --batch -L test/stubs -L "$source_dir" -L "$repo_root" -l checkdoc \
    --eval "(dolist (f (list \"$source_dir/ai-code-mcp-agent.el\"
                             \"$source_dir/ai-code-backends-infra.el\"
                             \"$source_dir/ai-code-pi.el\"
                             \"$source_dir/test_ai-code-mcp-agent.el\"))
              (checkdoc-file f))" >"$cd_log" 2>&1

  local strict_warnings
  strict_warnings=$({ grep -E '\.el:[0-9]+:' "$cd_log" || true; } | wc -l | tr -d ' ')
  if [ "$strict_warnings" -ne 0 ]; then
    echo "Checkdoc gate failed: $strict_warnings warning(s) in strict files" >&2
    cat "$cd_log" >&2
    return 1
  fi

  local pi_test_log="$task_tmp_dir/checkdoc-pi-test.log"
  emacs -Q --batch -L test/stubs -L "$source_dir" -L "$repo_root" -l checkdoc \
    --eval "(checkdoc-file \"$source_dir/test_ai-code-pi.el\")" >"$pi_test_log" 2>&1
  local pi_test_warnings
  pi_test_warnings=$({ grep -E '\.el:[0-9]+:' "$pi_test_log" || true; } | wc -l | tr -d ' ')
  if [ "$pi_test_warnings" -gt 1 ]; then
    echo "Checkdoc gate failed: test_ai-code-pi.el warnings grew from 1 to $pi_test_warnings" >&2
    cat "$pi_test_log" >&2
    return 1
  fi
  echo "Checkdoc gate: 0 warnings in touched implementation & MCP test ($pi_test_warnings/1 baseline in test_ai-code-pi.el)"
}

run_real_execution() {
  local source_dir=$1
  local ext_path_file="$task_tmp_dir/ext-path.txt"

  emacs -Q --batch \
    --eval '(setq load-prefer-newer t)' \
    -L test/stubs -L "$source_dir" -L "$repo_root" \
    -l "$source_dir/ai-code-mcp-agent.el" \
    --eval "(with-temp-file \"$ext_path_file\"
              (insert (ai-code-mcp-agent--pi-extension-file
                       \"http://127.0.0.1:19876/mcp\"
                       \"AI_CODE_MCP_BEARER_TOKEN\")))"

  local ext_file
  ext_file=$(cat "$ext_path_file")
  if [ ! -f "$ext_file" ]; then
    echo "Real execution failed: generated extension file missing" >&2
    return 1
  fi

  AI_CODE_MCP_BEARER_TOKEN="runtime-test-token-42" \
    EXT_FILE="$ext_file" \
    node --input-type=module -e '
      import { pathToFileURL } from "node:url";
      const mod = await import(pathToFileURL(process.env.EXT_FILE).href);
      let registered = null;
      mod.default({
        on() {},
        registerMcpServer(name, cfg) {
          registered = { name, cfg };
        }
      });
      if (!registered || registered.name !== "emacs_tools") {
        throw new Error("MCP server not registered");
      }
      if (registered.cfg.headers.Authorization !== "Bearer runtime-test-token-42") {
        throw new Error("Unexpected Authorization header: " + registered.cfg.headers.Authorization);
      }
      if (registered.cfg.exposure !== "codemode") {
        throw new Error("Expected codemode exposure, got " + registered.cfg.exposure);
      }
      for (const anchor of ["diagnostics_baseline", "get_diagnostics", "get_org_heading_context"]) {
        if (registered.cfg.toolExposure?.[anchor] !== "direct") {
          throw new Error("Missing direct toolExposure for " + anchor);
        }
      }
      console.log("Real execution: Node ESM loaded Pi extension and verified registerMcpServer contract");
    '
  rm -f -- "$ext_file"

  local pi_help
  pi_help=$(pi --help)
  for flag in "--tui-mode" "--approve" "--no-approve" "--extension"; do
    if ! printf '%s\n' "$pi_help" | grep -q -- "$flag"; then
      echo "Real execution failed: pi --help missing expected flag $flag" >&2
      return 1
    fi
  done
  echo "Real execution: pi --help verified --tui-mode, --approve, --no-approve, and --extension"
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
if [ -z "$focused_count" ] || [ "$focused_count" -lt 20 ]; then
  echo "Focused selector matched ${focused_count:-0} tests; expected at least 20" >&2
  cat "$focused_log" >&2
  exit 1
fi
echo "Focused suite: $focused_count/$focused_count passed"

# Layer 2: Full ERT suite (compared against recorded pre-edit baseline)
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

# Layer 6: Scripted manual mutation testing (5 real-bug mutants)
killed=0
total=5

run_mutant "$stage_dir" \
  "hardcode exposure to direct instead of ai-code-mcp-agent-pi-exposure" \
  "ai-code-mcp-agent.el" \
  's/\Q(format "    exposure: %s,\n" exposure-json)\E/"    exposure: \"direct\",\n"/'
killed=$((killed + 1))

run_mutant "$stage_dir" \
  "omit toolExposure direct anchors from Pi extension" \
  "ai-code-mcp-agent.el" \
  's/\Q     tool-exposure-line\E//'
killed=$((killed + 1))

run_mutant "$stage_dir" \
  "ignore ai-code-backends-infra--submit-return-function in submit-prompt" \
  "ai-code-backends-infra.el" \
  's/\Q(funcall (or ai-code-backends-infra--submit-return-function\E\s+#\x27\Qai-code-backends-infra--terminal-send-return))\E/(ai-code-backends-infra--terminal-send-return)/'
killed=$((killed + 1))

run_mutant "$stage_dir" \
  "drop explicit trust switch precedence guard in ai-code-pi--project-trust-switches" \
  "ai-code-pi.el" \
  's/\Q(unless (cl-some #\E\x27\Qai-code-pi--project-trust-switch-p switches)\E\s+\x27\Q("--approve"))\E/\x27("--approve")/'
killed=$((killed + 1))

run_mutant "$stage_dir" \
  "skip MCP source-context refresh when composing from a source buffer" \
  "ai-code-pi.el" \
  's/\Q(unless (eq buffer source-buffer)\E\s+\Q(ai-code-mcp-agent-refresh-source-context buffer source-buffer))\E/nil/'
killed=$((killed + 1))

echo "manual mutation: ${killed}/${total} killed"
