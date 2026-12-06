#!/usr/bin/env bash
# Shared secret and privacy-hygiene library for .githooks/{pre-commit,pre-push}.
set -euo pipefail

# Local state files that must never be committed to this public repo.
FORBIDDEN_PATH_REGEX='(^config/jj/(repos|workspaces)/|\.sync-conflict-|^config/systemd/user/[^/]+\.wants/|^\.stfolder/)'

# AI prompt/rule/skill subtrees subject to stricter local secret-pattern scopes (ai:/ai-cs:).
AI_PATH_REGEX='^(config/ai|gemini)/'

# Genuine corporate secrets, internal hostnames/paths, work overlays, and credentials.
# Benign corp-compat tooling (snipit, gcert, jj piper, is-cloudtop, notify_self) is allowed.
SECRET_REGEX='(/google/src/(cloud|files|head)/|/usr/local/google/home/|/google/bin/releases/|experimental/users/[a-zA-Z0-9._-]+|devtools/devassist/|prototypes/projects/|//maps/|http://google3/maps/|maps/pathfinder|maps/tactile|pathfinder-guitar|mapfacts|pathserver|routiles|drivingviz|south korea navigation|(^|[^a-zA-Z0-9_])mdb/[a-zA-Z0-9._-]+|blade:[a-zA-Z0-9._-]+|corp\.google\.com|googleplex\.com|c\.googlers\.com|@google\.com|(^|[^a-zA-Z0-9_])(b|cl)/[0-9]{6,}([^0-9]|$)|(^|[^a-zA-Z0-9_])(BUG|FIXED)=[0-9]{7,}([^0-9]|$)|(^|[^a-zA-Z0-9_])(config|init|packages)-work\.(el|org)([^a-zA-Z0-9_]|$)|BEGIN [A-Z0-9 ]*PRIVATE KEY|AIza[0-9A-Za-z_-]{35}|gh[pousr]_[0-9A-Za-z]{20,}|AKIA[0-9A-Z]{16}|xox[baprs]-[0-9A-Za-z-]{10,}|sk-[A-Za-z0-9]{20,}|//depot/|https?://(google3|cs|go)/|(^|[^a-zA-Z0-9_])company/users/[a-zA-Z0-9._-]+|(^|[^a-zA-Z0-9_])TODO\(b/|(^|[^a-zA-Z0-9_/:.-])go/[a-zA-Z0-9][a-zA-Z0-9_-]+|disableFinding\(|LINT\.(If|Then)Change|\?q=symbol:|;rcl=)'

# Synthetic documentation placeholders exempted from the numeric ID check.
PLACEHOLDER_REGEX='(^|[^a-zA-Z0-9_])(b|cl)/123456789([^0-9]|$)'

# Exclude only the hook definition file itself (which contains the regex literals).
HOOK_PATHSPECS=(
  ':/'
  ':(top,exclude).githooks/check-secrets.sh'
)

# Cached local pattern arrays keyed on "${patterns_file}|${readable}".
_LOCAL_PATTERNS_LOADED=0
_LOCAL_PATTERNS_CACHE_KEY=""
LOCAL_GLOBAL_CI=()
LOCAL_GLOBAL_CS=()
LOCAL_AI_CI=()
LOCAL_AI_CS=()

load_local_secret_patterns() {
  local patterns_file="${DOTFILES_LOCAL_SECRET_PATTERNS-${HOME}/.config/dotfiles-local/secret-patterns}"
  local readable=0
  if [ -n "${patterns_file}" ] && [ -r "${patterns_file}" ]; then
    readable=1
  fi
  local cache_key="${patterns_file}|${readable}"

  if [ "${_LOCAL_PATTERNS_LOADED}" -eq 1 ] && [ "${_LOCAL_PATTERNS_CACHE_KEY}" = "${cache_key}" ]; then
    return 0
  fi

  LOCAL_GLOBAL_CI=()
  LOCAL_GLOBAL_CS=()
  LOCAL_AI_CI=()
  LOCAL_AI_CS=()

  local line trimmed pattern pattern_trimmed
  if [ "${readable}" -eq 1 ]; then
    while IFS= read -r line || [ -n "${line}" ]; do
      line="${line%$'\r'}"
      trimmed="${line#"${line%%[![:space:]]*}"}"
      if [ -z "${trimmed}" ] || [[ "${trimmed}" == \#* ]]; then
        continue
      fi

      case "${trimmed}" in
        ai-cs:*)
          pattern="${trimmed#ai-cs:}"
          pattern_trimmed="${pattern#"${pattern%%[![:space:]]*}"}"
          if [ -n "${pattern_trimmed}" ]; then
            LOCAL_AI_CS+=("${pattern}")
          fi
          ;;
        ai:*)
          pattern="${trimmed#ai:}"
          pattern_trimmed="${pattern#"${pattern%%[![:space:]]*}"}"
          if [ -n "${pattern_trimmed}" ]; then
            LOCAL_AI_CI+=("${pattern}")
          fi
          ;;
        cs:*)
          pattern="${trimmed#cs:}"
          pattern_trimmed="${pattern#"${pattern%%[![:space:]]*}"}"
          if [ -n "${pattern_trimmed}" ]; then
            LOCAL_GLOBAL_CS+=("${pattern}")
          fi
          ;;
        *)
          LOCAL_GLOBAL_CI+=("${line}")
          ;;
      esac
    done < "${patterns_file}"
  fi

  _LOCAL_PATTERNS_CACHE_KEY="${cache_key}"
  _LOCAL_PATTERNS_LOADED=1
}

filter_secret_lines() {
  local scope="${1:-global}"
  case "${scope}" in
    global|ai) ;;
    *)
      echo "ERROR [check-secrets]: Invalid scope '${scope}' (expected 'global' or 'ai')." >&2
      return 2
      ;;
  esac

  load_local_secret_patterns

  local -a ci_args=(-e "${SECRET_REGEX}")
  local -a cs_args=()
  local pat

  if (( ${#LOCAL_GLOBAL_CI[@]} > 0 )); then
    for pat in "${LOCAL_GLOBAL_CI[@]}"; do
      ci_args+=(-e "${pat}")
    done
  fi
  if (( ${#LOCAL_GLOBAL_CS[@]} > 0 )); then
    for pat in "${LOCAL_GLOBAL_CS[@]}"; do
      cs_args+=(-e "${pat}")
    done
  fi
  if [ "${scope}" = "ai" ]; then
    if (( ${#LOCAL_AI_CI[@]} > 0 )); then
      for pat in "${LOCAL_AI_CI[@]}"; do
        ci_args+=(-e "${pat}")
      done
    fi
    if (( ${#LOCAL_AI_CS[@]} > 0 )); then
      for pat in "${LOCAL_AI_CS[@]}"; do
        cs_args+=(-e "${pat}")
      done
    fi
  fi

  (
    tmp="$(mktemp)"
    trap 'rm -f -- "${tmp}"' EXIT
    LC_ALL=C sed -E \
      -e 's#'"${PLACEHOLDER_REGEX}"'#\1 \3#g' \
      -e 's#'"${PLACEHOLDER_REGEX}"'#\1 \3#g' > "${tmp}"

    LC_ALL=C grep -aiE "${ci_args[@]}" -- "${tmp}" || true
    if (( ${#cs_args[@]} > 0 )); then
      LC_ALL=C grep -aviE "${ci_args[@]}" -- "${tmp}" \
        | LC_ALL=C grep -aE "${cs_args[@]}" || true
    fi
  )
}

check_staged_identity() {
  local author committer failed=0
  author="$(git var GIT_AUTHOR_IDENT 2>/dev/null || true)"
  committer="$(git var GIT_COMMITTER_IDENT 2>/dev/null || true)"
  if printf '%s\n' "${author}" | grep -qiE '@google\.com'; then
    echo "ERROR [pre-commit]: Refusing commit with @google.com author: ${author}" >&2
    failed=1
  fi
  if printf '%s\n' "${committer}" | grep -qiE '@google\.com'; then
    echo "ERROR [pre-commit]: Refusing commit with @google.com committer: ${committer}" >&2
    failed=1
  fi
  return "${failed}"
}

check_staged_changes() {
  local bad_paths matches file scope file_matches failed=0
  load_local_secret_patterns

  bad_paths="$(git -c core.quotepath=false diff --cached --name-only --diff-filter=ACMRT \
    | grep -E "${FORBIDDEN_PATH_REGEX}" \
    | head -n 20 || true)"
  if [ -n "${bad_paths}" ]; then
    echo "ERROR [pre-commit]: Refusing commit — forbidden local state path(s) staged:" >&2
    echo "${bad_paths}" >&2
    failed=1
  fi

  matches=""
  while IFS= read -r file; do
    if [ -z "${file}" ]; then
      continue
    fi
    if [[ "${file}" =~ ${AI_PATH_REGEX} ]]; then
      scope="ai"
    else
      scope="global"
    fi
    file_matches="$(git -c core.quotepath=false diff --cached --unified=0 -- ":(top,literal)${file}" \
      | LC_ALL=C grep -aE '^\+' \
      | LC_ALL=C grep -avE '^\+\+\+ (b/|/dev/null)' \
      | filter_secret_lines "${scope}" \
      | awk -v f="${file}" '{ print f ": " $0 }' \
      | head -n 20 || true)"
    if [ -n "${file_matches}" ]; then
      matches="${matches}${file_matches}"$'\n'
    fi
  done < <(git -c core.quotepath=false diff --cached --name-only --diff-filter=ACMRT -- "${HOOK_PATHSPECS[@]}")

  if [ -n "${matches}" ]; then
    echo "ERROR [pre-commit]: Refusing commit — secret or corp-internal pattern in staged lines:" >&2
    printf '%s' "${matches}" | head -n 20 >&2
    failed=1
  fi

  return "${failed}"
}

check_commit_sha() {
  local sha="$1"
  local label="$2"
  local bad_authors bad_paths msg_matches matches file scope file_matches failed=0
  load_local_secret_patterns

  bad_authors="$(git log -1 --format='%h author=<%ae> committer=<%ce> %s' "${sha}" \
    | grep -iE '@google\.com' || true)"
  if [ -n "${bad_authors}" ]; then
    echo "ERROR [pre-push]: Refusing push of ${label} — @google.com email in commit:" >&2
    echo "  ${bad_authors}" >&2
    failed=1
  fi

  bad_paths="$(git -c core.quotepath=false diff-tree --root -m --first-parent --no-commit-id --name-only -r --diff-filter=ACMRT "${sha}" \
    | grep -E "${FORBIDDEN_PATH_REGEX}" \
    | head -n 20 || true)"
  if [ -n "${bad_paths}" ]; then
    echo "ERROR [pre-push]: Refusing push of ${label} — forbidden path(s) in commit ${sha:0:10}:" >&2
    echo "${bad_paths}" >&2
    failed=1
  fi

  msg_matches="$(git log -1 --format='%B' "${sha}" | filter_secret_lines global | head -n 10 || true)"
  if [ -n "${msg_matches}" ]; then
    echo "ERROR [pre-push]: Refusing push of ${label} — secret or corp-internal pattern in commit message ${sha:0:10}:" >&2
    echo "${msg_matches}" >&2
    failed=1
  fi

  matches=""
  while IFS= read -r file; do
    if [ -z "${file}" ]; then
      continue
    fi
    if [[ "${file}" =~ ${AI_PATH_REGEX} ]]; then
      scope="ai"
    else
      scope="global"
    fi
    file_matches="$(git -c core.quotepath=false show -m --first-parent --format='' --unified=0 "${sha}" -- ":(top,literal)${file}" \
      | LC_ALL=C grep -aE '^\+' \
      | LC_ALL=C grep -avE '^\+\+\+ (b/|/dev/null)' \
      | filter_secret_lines "${scope}" \
      | awk -v f="${file}" '{ print f ": " $0 }' \
      | head -n 20 || true)"
    if [ -n "${file_matches}" ]; then
      matches="${matches}${file_matches}"$'\n'
    fi
  done < <(git -c core.quotepath=false diff-tree --root -m --first-parent --no-commit-id --name-only -r --diff-filter=ACMRT "${sha}" -- "${HOOK_PATHSPECS[@]}")

  if [ -n "${matches}" ]; then
    echo "ERROR [pre-push]: Refusing push of ${label} — secret or corp-internal pattern in commit ${sha:0:10}:" >&2
    printf '%s' "${matches}" | head -n 20 >&2
    failed=1
  fi

  return "${failed}"
}
