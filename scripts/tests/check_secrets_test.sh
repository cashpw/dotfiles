#!/usr/bin/env bash
# Hermetic tests for .githooks/{check-secrets.sh,pre-commit,pre-push}.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
DOTFILES_DIR="$(cd "${SCRIPT_DIR}/../.." && pwd -P)"
HOOKS_DIR="${DOTFILES_DIR}/.githooks"

TMP_ROOT="$(mktemp -d)"
cleanup() {
  rm -rf -- "${TMP_ROOT}"
}
trap cleanup EXIT

export HOME="${TMP_ROOT}/home"
export GIT_CONFIG_GLOBAL=/dev/null
export GIT_CONFIG_SYSTEM=/dev/null
mkdir -p "${HOME}/.config/dotfiles-local"

REMOTE_DIR="${TMP_ROOT}/remote.git"
REPO_DIR="${TMP_ROOT}/work"

git init --bare -q -b main "${REMOTE_DIR}"
git init -q -b main "${REPO_DIR}"
git -C "${REPO_DIR}" config core.hooksPath "${HOOKS_DIR}"
git -C "${REPO_DIR}" config user.name "Test User"
git -C "${REPO_DIR}" config user.email "test@example.com"
git -C "${REPO_DIR}" remote add origin "${REMOTE_DIR}"

printf 'initial baseline\n' > "${REPO_DIR}/README.md"
git -C "${REPO_DIR}" add README.md
DOTFILES_LOCAL_SECRET_PATTERNS="" git -C "${REPO_DIR}" commit -q -m "chore: initial baseline"
DOTFILES_LOCAL_SECRET_PATTERNS="" git -C "${REPO_DIR}" push -q -u origin main

PASS_COUNT=0
FAIL_COUNT=0

pass() {
  PASS_COUNT=$((PASS_COUNT + 1))
}

fail() {
  echo "FAIL: $1" >&2
  if [ -n "${2:-}" ]; then
    printf '  output: %s\n' "${2}" >&2
  fi
  FAIL_COUNT=$((FAIL_COUNT + 1))
}

reset_repo() {
  git -C "${REPO_DIR}" reset -q --hard origin/main
  git -C "${REPO_DIR}" clean -q -fdx
}

write_and_stage() {
  local rel_path="$1"
  local content="$2"
  mkdir -p "${REPO_DIR}/$(dirname "${rel_path}")"
  printf '%s\n' "${content}" > "${REPO_DIR}/${rel_path}"
  git -C "${REPO_DIR}" add -- "${rel_path}"
}

assert_both_blocked() {
  local name="$1"
  local patterns_file="$2"
  local rel_path="$3"
  local content="$4"
  local out=""

  reset_repo
  write_and_stage "${rel_path}" "${content}"

  if out="$(DOTFILES_LOCAL_SECRET_PATTERNS="${patterns_file}" git -C "${REPO_DIR}" commit -m "test: ${name}" 2>&1)"; then
    fail "[pre-commit] ${name}: expected block, but commit succeeded" "${out}"
  elif [[ "${out}" != *"ERROR [pre-commit]"* ]]; then
    fail "[pre-commit] ${name}: failed without pre-commit error banner" "${out}"
  else
    pass
  fi

  git -C "${REPO_DIR}" commit -q --no-verify -m "test: bypass for push check"
  if out="$(DOTFILES_LOCAL_SECRET_PATTERNS="${patterns_file}" git -C "${REPO_DIR}" push origin main 2>&1)"; then
    fail "[pre-push] ${name}: expected block, but push succeeded" "${out}"
  elif [[ "${out}" != *"ERROR [pre-push]"* ]]; then
    fail "[pre-push] ${name}: failed without pre-push error banner" "${out}"
  else
    pass
  fi

  reset_repo
}

assert_both_allowed() {
  local name="$1"
  local patterns_file="$2"
  local rel_path="$3"
  local content="$4"
  local out=""

  reset_repo
  write_and_stage "${rel_path}" "${content}"

  if out="$(DOTFILES_LOCAL_SECRET_PATTERNS="${patterns_file}" git -C "${REPO_DIR}" commit -m "test: ${name}" 2>&1)"; then
    pass
  else
    fail "[pre-commit] ${name}: expected allow, but commit failed" "${out}"
    reset_repo
    return
  fi

  if out="$(DOTFILES_LOCAL_SECRET_PATTERNS="${patterns_file}" git -C "${REPO_DIR}" push origin main 2>&1)"; then
    pass
  else
    fail "[pre-push] ${name}: expected allow, but push failed" "${out}"
    reset_repo
  fi
}

assert_commit_msg_push() {
  local name="$1"
  local expect="$2"
  local patterns_file="$3"
  local commit_msg="$4"
  local out=""

  reset_repo
  write_and_stage "notes/msg_test.txt" "clean payload for ${name}"

  if ! out="$(DOTFILES_LOCAL_SECRET_PATTERNS="${patterns_file}" git -C "${REPO_DIR}" commit -m "${commit_msg}" 2>&1)"; then
    fail "[pre-commit] ${name}: unexpected pre-commit failure on clean file" "${out}"
    reset_repo
    return
  fi

  if [ "${expect}" = "block" ]; then
    if out="$(DOTFILES_LOCAL_SECRET_PATTERNS="${patterns_file}" git -C "${REPO_DIR}" push origin main 2>&1)"; then
      fail "[pre-push msg] ${name}: expected block, but push succeeded" "${out}"
    elif [[ "${out}" != *"ERROR [pre-push]"* ]]; then
      fail "[pre-push msg] ${name}: failed without pre-push error banner" "${out}"
    else
      pass
    fi
    reset_repo
  else
    if out="$(DOTFILES_LOCAL_SECRET_PATTERNS="${patterns_file}" git -C "${REPO_DIR}" push origin main 2>&1)"; then
      pass
    else
      fail "[pre-push msg] ${name}: expected allow, but push failed" "${out}"
      reset_repo
    fi
  fi
}

ABSENT_PATTERNS="${TMP_ROOT}/does-not-exist/secret-patterns"
SCOPED_PATTERNS="${TMP_ROOT}/scoped-secret-patterns"
cat > "${SCOPED_PATTERNS}" <<'EOF'
# Synthetic local pattern scopes for hook tests
   # Indented comment

SynthGlobalToken
cs:SynthCaseTool
ai:SynthAiOnlyTool
ai-cs:SynthAiCase
ai:
ai:   
cs:
cs:   
ai-cs:
ai-cs:   
EOF

# 1. Absent or empty secret-patterns file (Bash 3.2 set -u safety)
assert_both_allowed "absent-patterns-clean" "${ABSENT_PATTERNS}" "notes/absent.txt" "plain clean text"
assert_both_allowed "empty-patterns-env-clean" "" "notes/empty_env.txt" "plain clean text"
assert_both_blocked "absent-patterns-structural-leak" "${ABSENT_PATTERNS}" "notes/absent_leak.txt" 'tracked in b''/593787'

# 2. All 10 public-safe structural rules (synthetic strings via bash concatenation)
assert_both_blocked "struct-depot-path" "${ABSENT_PATTERNS}" "notes/s1.txt" 'path //de''pot/project/file.txt'
assert_both_blocked "struct-src-files" "${ABSENT_PATTERNS}" "notes/s2a.txt" 'path /goo''gle/src/files/head/repo/file.txt'
assert_both_blocked "struct-src-head" "${ABSENT_PATTERNS}" "notes/s2b.txt" 'path /goo''gle/src/head/repo/file.txt'
assert_both_blocked "struct-src-cloud" "${ABSENT_PATTERNS}" "notes/s2c.txt" 'path /goo''gle/src/cloud/alice/ws/file.txt'
assert_both_blocked "struct-http-shortlink" "${ABSENT_PATTERNS}" "notes/s3a.txt" 'link http://go''/nohello'
assert_both_blocked "struct-https-shortlink" "${ABSENT_PATTERNS}" "notes/s3b.txt" 'link https://go''/nohello'
assert_both_blocked "struct-http-cs" "${ABSENT_PATTERNS}" "notes/s3c.txt" 'link http://cs''/query'
assert_both_blocked "struct-https-monorepo" "${ABSENT_PATTERNS}" "notes/s3d.txt" 'link https://goo''gle3/path'
assert_both_blocked "struct-company-users" "${ABSENT_PATTERNS}" "notes/s4.txt" 'owner company/''users/alice'
assert_both_blocked "struct-6digit-bug" "${ABSENT_PATTERNS}" "notes/s5a.txt" 'see b''/593787'
assert_both_blocked "struct-6digit-cl" "${ABSENT_PATTERNS}" "notes/s5b.txt" 'see cl''/123456'
assert_both_blocked "struct-todo-bug" "${ABSENT_PATTERNS}" "notes/s6.txt" '// TODO(''b/123): follow up'
assert_both_blocked "struct-bare-shortlink" "${ABSENT_PATTERNS}" "notes/s7a.txt" 'read go''/nohello'
assert_both_blocked "struct-paren-shortlink" "${ABSENT_PATTERNS}" "notes/s7b.txt" 'see (go''/2pc) and go''/f1'
assert_both_blocked "struct-lint-pragma" "${ABSENT_PATTERNS}" "notes/s8.txt" '<!-- disable''Finding(LINK_CHECK) -->'
assert_both_blocked "struct-ifchange" "${ABSENT_PATTERNS}" "notes/s9a.txt" '// LINT.''IfChange'
assert_both_blocked "struct-thenchange" "${ABSENT_PATTERNS}" "notes/s9b.txt" '// LINT.''ThenChange(target)'
assert_both_blocked "struct-symbol-query" "${ABSENT_PATTERNS}" "notes/s10a.txt" 'anchor ?q=''symbol:MyType'
assert_both_blocked "struct-rcl-pin" "${ABSENT_PATTERNS}" "notes/s10b.txt" 'pinned ;''rcl=12345'

# 3. Non-matching structural negative cases
assert_both_allowed "neg-github-go-path" "${ABSENT_PATTERNS}" "notes/neg1.txt" 'https://github.com/org/go/bar and github.com/org/go/bar'
assert_both_allowed "neg-usr-local-go" "${ABSENT_PATTERNS}" "notes/neg2.txt" '/usr/local/go/src/fmt/print.go'
assert_both_allowed "neg-django-and-dashed-go" "${ABSENT_PATTERNS}" "notes/neg3.txt" 'django/foo my-go/bar foo.go/bar pkg:go/bar'
assert_both_allowed "neg-5digit-id" "${ABSENT_PATTERNS}" "notes/neg4.txt" 'short token b/12345 is under six digits'

# 4. Placeholder exemptions vs same-line real secret bypass
assert_both_allowed "placeholder-bug-alone" "${ABSENT_PATTERNS}" "notes/ph1.txt" 'Use b/123456789 in docs'
assert_both_allowed "placeholder-adjacent-pair" "${ABSENT_PATTERNS}" "notes/ph2.txt" 'Examples b/123456789,cl/123456789,b/123456789'
assert_both_blocked "placeholder-plus-real-9digit" "${ABSENT_PATTERNS}" "notes/ph3.txt" 'Example b/123456789 (real: b''/593787440)'
assert_both_blocked "placeholder-plus-real-6digit" "${ABSENT_PATTERNS}" "notes/ph4.txt" 'Example cl/123456789 and b''/593787'

# 5. Empty post-prefix lines in secret-patterns must not match clean files
assert_both_allowed "scoped-empty-prefix-non-ai" "${SCOPED_PATTERNS}" "notes/clean.txt" "regular clean text"
assert_both_allowed "scoped-empty-prefix-config-ai" "${SCOPED_PATTERNS}" "config/ai/clean.md" "regular clean ai text"
assert_both_allowed "scoped-empty-prefix-gemini" "${SCOPED_PATTERNS}" "gemini/clean.md" "regular clean gemini text"

# 6. All 4 local-pattern scopes: plain, cs:, ai:, ai-cs:
assert_both_blocked "scope-plain-ci-non-ai" "${SCOPED_PATTERNS}" "notes/plain.txt" "mentions synthglobaltoken"
assert_both_blocked "scope-plain-ci-ai" "${SCOPED_PATTERNS}" "config/ai/plain.md" "mentions synthglobaltoken"
assert_commit_msg_push "scope-plain-ci-msg" "block" "${SCOPED_PATTERNS}" "fix: mention synthglobaltoken"

assert_both_blocked "scope-cs-exact-non-ai" "${SCOPED_PATTERNS}" "notes/cs_hit.txt" "mentions SynthCaseTool"
assert_both_allowed "scope-cs-lower-non-ai" "${SCOPED_PATTERNS}" "notes/cs_miss.txt" "mentions synthcasetool"
assert_both_allowed "scope-cs-lower-ai" "${SCOPED_PATTERNS}" "config/ai/cs_miss.md" "mentions synthcasetool"
assert_commit_msg_push "scope-cs-exact-msg" "block" "${SCOPED_PATTERNS}" "fix: mention SynthCaseTool"
assert_commit_msg_push "scope-cs-lower-msg" "allow" "${SCOPED_PATTERNS}" "fix: mention synthcasetool"

assert_both_allowed "scope-ai-ci-non-ai-allowed" "${SCOPED_PATTERNS}" "scripts/wrapper.sh" "uses synthaionlytool"
assert_commit_msg_push "scope-ai-ci-msg-allowed" "allow" "${SCOPED_PATTERNS}" "fix: wrapper for synthaionlytool"
assert_both_blocked "scope-ai-ci-config-ai-blocked" "${SCOPED_PATTERNS}" "config/ai/prompt.md" "uses synthaionlytool"
assert_both_blocked "scope-ai-ci-gemini-blocked" "${SCOPED_PATTERNS}" "gemini/GEMINI.md" "uses synthaionlytool"

assert_both_allowed "scope-ai-cs-non-ai-allowed" "${SCOPED_PATTERNS}" "scripts/wrapper2.sh" "uses SynthAiCase"
assert_commit_msg_push "scope-ai-cs-msg-allowed" "allow" "${SCOPED_PATTERNS}" "fix: wrapper for SynthAiCase"
assert_both_allowed "scope-ai-cs-lower-config-ai" "${SCOPED_PATTERNS}" "config/ai/prompt_lc.md" "uses synthaicase"
assert_both_allowed "scope-ai-cs-lower-gemini" "${SCOPED_PATTERNS}" "gemini/prompt_lc.md" "uses synthaicase"
assert_both_blocked "scope-ai-cs-exact-config-ai" "${SCOPED_PATTERNS}" "config/ai/prompt_cs.md" "uses SynthAiCase"
assert_both_blocked "scope-ai-cs-exact-gemini" "${SCOPED_PATTERNS}" "gemini/prompt_cs.md" "uses SynthAiCase"

# 7. Mixed AI + non-AI multi-file commits (ensures per-file scope isolation)
reset_repo
write_and_stage "scripts/compat.sh" "uses SynthAiOnlyTool and SynthAiCase"
write_and_stage "config/ai/clean_mix.md" "totally clean prompt"
if out="$(DOTFILES_LOCAL_SECRET_PATTERNS="${SCOPED_PATTERNS}" git -C "${REPO_DIR}" commit -m "test: mixed clean ai + compat non-ai" 2>&1)"; then
  pass
else
  fail "[pre-commit] mixed-clean-ai: expected allow" "${out}"
fi
if out="$(DOTFILES_LOCAL_SECRET_PATTERNS="${SCOPED_PATTERNS}" git -C "${REPO_DIR}" push origin main 2>&1)"; then
  pass
else
  fail "[pre-push] mixed-clean-ai: expected allow" "${out}"
fi

reset_repo
write_and_stage "scripts/clean_mix.sh" "totally clean script"
write_and_stage "config/ai/bad_mix.md" "leaks SynthAiCase"
if out="$(DOTFILES_LOCAL_SECRET_PATTERNS="${SCOPED_PATTERNS}" git -C "${REPO_DIR}" commit -m "test: mixed bad ai" 2>&1)"; then
  fail "[pre-commit] mixed-bad-ai: expected block" "${out}"
else
  pass
fi
git -C "${REPO_DIR}" commit -q --no-verify -m "test: bypass mixed bad ai"
if out="$(DOTFILES_LOCAL_SECRET_PATTERNS="${SCOPED_PATTERNS}" git -C "${REPO_DIR}" push origin main 2>&1)"; then
  fail "[pre-push] mixed-bad-ai: expected block" "${out}"
else
  pass
fi
reset_repo

# 8. Binary diff without crash or Bash NUL warning
reset_repo
mkdir -p "${REPO_DIR}/assets"
printf '\x00\x01\xff\xfe\x00binary-payload\n' > "${REPO_DIR}/assets/sample.bin"
git -C "${REPO_DIR}" add assets/sample.bin
if out="$(DOTFILES_LOCAL_SECRET_PATTERNS="${SCOPED_PATTERNS}" git -C "${REPO_DIR}" commit -m "test: binary file" 2>&1)"; then
  if [[ "${out}" == *"null byte"* ]] || [[ "${out}" == *"ignored"* ]]; then
    fail "[pre-commit] binary-diff: unexpected NUL warning" "${out}"
  else
    pass
  fi
else
  fail "[pre-commit] binary-diff: expected allow" "${out}"
fi
if out="$(DOTFILES_LOCAL_SECRET_PATTERNS="${SCOPED_PATTERNS}" git -C "${REPO_DIR}" push origin main 2>&1)"; then
  if [[ "${out}" == *"null byte"* ]] || [[ "${out}" == *"ignored"* ]]; then
    fail "[pre-push] binary-diff: unexpected NUL warning" "${out}"
  else
    pass
  fi
else
  fail "[pre-push] binary-diff: expected allow" "${out}"
fi

# 9. Filenames with spaces (clean + leaking across non-AI and AI subtrees)
assert_both_allowed "spaced-clean-non-ai" "${SCOPED_PATTERNS}" "docs/my clean file.txt" "plain spaced text"
assert_both_allowed "spaced-compat-non-ai" "${SCOPED_PATTERNS}" "docs/my compat file.txt" "mentions SynthAiOnlyTool"
assert_both_blocked "spaced-leak-non-ai" "${SCOPED_PATTERNS}" "docs/my leak file.txt" 'tracked in b''/593787'
assert_both_allowed "spaced-clean-ai" "${SCOPED_PATTERNS}" "config/ai/my clean prompt.md" "clean spaced prompt"
assert_both_blocked "spaced-leak-ai" "${SCOPED_PATTERNS}" "config/ai/my ai leak.md" "mentions SynthAiOnlyTool"

# 10. Test script itself is NOT excluded from HOOK_PATHSPECS
assert_both_blocked "test-file-not-excluded" "${ABSENT_PATTERNS}" "scripts/tests/check_secrets_test.sh" 'accidental leak b''/593787'

# 11. Direct library checks: trap isolation, NUL stdin safety, cache key reload, CI+CS dedupe
TRAP_MARKER="${TMP_ROOT}/caller_trap_ran"
PAT_A="${TMP_ROOT}/pat-a"
PAT_B="${TMP_ROOT}/pat-b"
PAT_C="${TMP_ROOT}/pat-c"
printf 'TokenAlpha\n' > "${PAT_A}"
printf 'TokenBeta\n' > "${PAT_B}"

if (
  trap 'touch "${TRAP_MARKER}"' EXIT
  # shellcheck source=.githooks/check-secrets.sh
  source "${HOOKS_DIR}/check-secrets.sh"

  # NUL-byte stdin must not emit warnings or match clean binary input.
  nul_err="${TMP_ROOT}/nul.err"
  nul_out="$(printf 'clean\x00line\xff\xfe\n' | DOTFILES_LOCAL_SECRET_PATTERNS="${SCOPED_PATTERNS}" filter_secret_lines ai 2>"${nul_err}")"
  if [ -n "${nul_out}" ] || [ -s "${nul_err}" ]; then
    echo "NUL check failed: out='${nul_out}' err='$(cat "${nul_err}")'" >&2
    exit 1
  fi

  # Cache keyed on patterns_file reloads in-process when DOTFILES_LOCAL_SECRET_PATTERNS changes.
  DOTFILES_LOCAL_SECRET_PATTERNS="${PAT_A}"
  load_local_secret_patterns
  a_hit="$(filter_secret_lines global <<< 'TokenAlpha')"
  a_miss="$(filter_secret_lines global <<< 'TokenBeta')"
  if [ "${a_hit}" != "TokenAlpha" ] || [ -n "${a_miss}" ]; then
    echo "Cache pass A failed: hit='${a_hit}' miss='${a_miss}'" >&2
    exit 1
  fi

  DOTFILES_LOCAL_SECRET_PATTERNS="${PAT_B}"
  load_local_secret_patterns
  b_miss="$(filter_secret_lines global <<< 'TokenAlpha')"
  b_hit="$(filter_secret_lines global <<< 'TokenBeta')"
  if [ -n "${b_miss}" ] || [ "${b_hit}" != "TokenBeta" ]; then
    echo "Cache pass B failed: miss='${b_miss}' hit='${b_hit}'" >&2
    exit 1
  fi

  # Cache also reloads when a previously absent patterns file becomes readable.
  DOTFILES_LOCAL_SECRET_PATTERNS="${PAT_C}"
  load_local_secret_patterns
  c_before="$(filter_secret_lines global <<< 'TokenGamma')"
  printf 'TokenGamma\n' > "${PAT_C}"
  load_local_secret_patterns
  c_after="$(filter_secret_lines global <<< 'TokenGamma')"
  if [ -n "${c_before}" ] || [ "${c_after}" != "TokenGamma" ]; then
    echo "Cache pass C failed: before='${c_before}' after='${c_after}'" >&2
    exit 1
  fi

  # Line matching both CI and CS patterns must be emitted once, not duplicated.
  DOTFILES_LOCAL_SECRET_PATTERNS="${SCOPED_PATTERNS}"
  load_local_secret_patterns
  dedupe_count="$(filter_secret_lines global <<< 'SynthGlobalToken SynthCaseTool' | wc -l | tr -d ' ')"
  if [ "${dedupe_count}" != "1" ]; then
    echo "Dedupe failed: expected 1 line, got ${dedupe_count}" >&2
    exit 1
  fi
); then
  pass
else
  fail "direct-library-invariants: subshell assertions failed"
fi

if [ -f "${TRAP_MARKER}" ]; then
  pass
else
  fail "trap-isolation: caller EXIT trap was clobbered by filter_secret_lines"
fi

echo "check_secrets_test.sh: ${PASS_COUNT} passed, ${FAIL_COUNT} failed."
if [ "${FAIL_COUNT}" -ne 0 ]; then
  exit 1
fi
