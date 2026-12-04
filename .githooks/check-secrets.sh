#!/usr/bin/env bash
# Shared secret and privacy-hygiene library for .githooks/{pre-commit,pre-push}.
set -euo pipefail

# Local state files that must never be committed to this public repo.
FORBIDDEN_PATH_REGEX='(^config/jj/(repos|workspaces)/|\.sync-conflict-|^config/systemd/user/[^/]+\.wants/|^\.stfolder/)'

# Genuine corporate secrets, internal hostnames/paths, work overlays, and credentials.
# Benign corp-compat tooling (snipit, gcert, jj piper, is-cloudtop, notify_self) is allowed.
SECRET_REGEX='(/google/src/cloud/[a-zA-Z0-9._-]+/|/usr/local/google/home/|/google/bin/releases/|experimental/users/[a-zA-Z0-9._-]+|devtools/devassist/|prototypes/projects/|//maps/|http://google3/maps/|maps/pathfinder|maps/tactile|pathfinder-guitar|mapfacts|pathserver|routiles|drivingviz|south korea navigation|(^|[^a-zA-Z0-9_])mdb/[a-zA-Z0-9._-]+|blade:[a-zA-Z0-9._-]+|corp\.google\.com|googleplex\.com|c\.googlers\.com|@google\.com|(^|[^a-zA-Z0-9_])(b|cl)/[0-9]{8,}([^0-9]|$)|(^|[^a-zA-Z0-9_])(BUG|FIXED)=[0-9]{7,}([^0-9]|$)|(^|[^a-zA-Z0-9_])(config|init|packages)-work\.(el|org)([^a-zA-Z0-9_]|$)|BEGIN [A-Z0-9 ]*PRIVATE KEY|AIza[0-9A-Za-z_-]{35}|gh[pousr]_[0-9A-Za-z]{20,}|AKIA[0-9A-Z]{16}|xox[baprs]-[0-9A-Za-z-]{10,}|sk-[A-Za-z0-9]{20,})'

# Synthetic documentation placeholders exempted from the numeric ID check.
PLACEHOLDER_REGEX='(^|[^a-zA-Z0-9_])(b|cl)/123456789([^0-9]|$)'

# Exclude only the hook definition file itself (which contains the regex literals).
HOOK_PATHSPECS=(
  ':/'
  ':(top,exclude).githooks/check-secrets.sh'
)

filter_secret_lines() {
  local patterns_file="${DOTFILES_LOCAL_SECRET_PATTERNS:-${HOME}/.config/dotfiles-local/secret-patterns}"
  local -a grep_args=(-aiE -e "${SECRET_REGEX}")
  local line trimmed

  if [ -n "${patterns_file}" ] && [ -r "${patterns_file}" ]; then
    while IFS= read -r line || [ -n "${line}" ]; do
      line="${line%$'\r'}"
      trimmed="${line#"${line%%[![:space:]]*}"}"
      if [ -z "${trimmed}" ] || [[ "${trimmed}" == \#* ]]; then
        continue
      fi
      grep_args+=(-e "${line}")
    done < "${patterns_file}"
  fi

  LC_ALL=C grep "${grep_args[@]}" \
    | LC_ALL=C grep -avE "${PLACEHOLDER_REGEX}" || true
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
  local bad_paths matches file file_matches failed=0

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
    [ -z "${file}" ] && continue
    file_matches="$(git diff --cached --unified=0 -- ":(top,literal)${file}" \
      | LC_ALL=C grep -aE '^\+' \
      | LC_ALL=C grep -avE '^\+\+\+ (b/|/dev/null)' \
      | filter_secret_lines \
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
  local bad_authors bad_paths msg_matches has_match matches file file_matches failed=0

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

  msg_matches="$(git log -1 --format='%B' "${sha}" | filter_secret_lines | head -n 10 || true)"
  if [ -n "${msg_matches}" ]; then
    echo "ERROR [pre-push]: Refusing push of ${label} — secret or corp-internal pattern in commit message ${sha:0:10}:" >&2
    echo "${msg_matches}" >&2
    failed=1
  fi

  has_match="$(git show -m --first-parent --format='' --unified=0 "${sha}" -- "${HOOK_PATHSPECS[@]}" \
    | LC_ALL=C grep -aE '^\+' \
    | LC_ALL=C grep -avE '^\+\+\+ (b/|/dev/null)' \
    | filter_secret_lines \
    | head -n 1 || true)"
  if [ -n "${has_match}" ]; then
    matches=""
    while IFS= read -r file; do
      [ -z "${file}" ] && continue
      file_matches="$(git show -m --first-parent --format='' --unified=0 "${sha}" -- ":(top,literal)${file}" \
        | LC_ALL=C grep -aE '^\+' \
        | LC_ALL=C grep -avE '^\+\+\+ (b/|/dev/null)' \
        | filter_secret_lines \
        | awk -v f="${file}" '{ print f ": " $0 }' \
        | head -n 20 || true)"
      if [ -n "${file_matches}" ]; then
        matches="${matches}${file_matches}"$'\n'
      fi
    done < <(git -c core.quotepath=false diff-tree --root -m --first-parent --no-commit-id --name-only -r --diff-filter=ACMRT "${sha}" -- "${HOOK_PATHSPECS[@]}")

    echo "ERROR [pre-push]: Refusing push of ${label} — secret or corp-internal pattern in commit ${sha:0:10}:" >&2
    if [ -n "${matches}" ]; then
      printf '%s' "${matches}" | head -n 20 >&2
    else
      echo "${has_match}" >&2
    fi
    failed=1
  fi

  return "${failed}"
}
