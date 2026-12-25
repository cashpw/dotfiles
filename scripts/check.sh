#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
DOTFILES_DIR="$(cd "${SCRIPT_DIR}/.." && pwd -P)"

echo "=== 1. Git submodules ==="
git -C "$DOTFILES_DIR" submodule status

echo "=== 2. Shell syntax and shellcheck ==="
BASH_SCRIPTS=(
  "$DOTFILES_DIR/install"
  "$DOTFILES_DIR/check_fonts.sh"
  "$DOTFILES_DIR/check_programs.sh"
  "$DOTFILES_DIR/.githooks/check-secrets.sh"
  "$DOTFILES_DIR/.githooks/pre-commit"
  "$DOTFILES_DIR/.githooks/pre-push"
  "$DOTFILES_DIR/scripts/check.sh"
  "$DOTFILES_DIR/scripts/tests/check_secrets_test.sh"
  "$DOTFILES_DIR/scripts/blog-export"
  "$DOTFILES_DIR/scripts/config/setup_env.sh"
  "$DOTFILES_DIR/scripts/setup/post_install.sh"
  "$DOTFILES_DIR/scripts/config/install_harper.sh"
  "$DOTFILES_DIR/scripts/config/install_vale.sh"
  "$DOTFILES_DIR/scripts/config/install_voxtype.sh"
  "$DOTFILES_DIR/scripts/disk/disk-usage-alert.sh"
  "$DOTFILES_DIR/scripts/mail/sync_cashbweaver_gmail_email.sh"
  "$DOTFILES_DIR/scripts/mail/sync_cash_cashpw_email.sh"
  "$DOTFILES_DIR/scripts/ocr/copy.sh"
  "$DOTFILES_DIR/scripts/screenshot/clipboard.sh"
  "$DOTFILES_DIR/scripts/screenshot/save.sh"
  "$DOTFILES_DIR/scripts/sound/volume.sh"
  "$DOTFILES_DIR/scripts/utility/lock.sh"
  "$DOTFILES_DIR/scripts/utility/suspend.sh"
  "$DOTFILES_DIR/scripts/utility/systemd_user_tui.sh"
  "$DOTFILES_DIR/config/jj/scripts/squash_cls.sh"
)
for s in "${BASH_SCRIPTS[@]}"; do
  bash -n "$s"
done
sh -n "$DOTFILES_DIR/profile" "$DOTFILES_DIR/profile-personal" "$DOTFILES_DIR/scripts/battery/low-battery-alert.sh"

if command -v shellcheck >/dev/null 2>&1; then
  shellcheck -x -P "$DOTFILES_DIR" "${BASH_SCRIPTS[@]}" "$DOTFILES_DIR/scripts/battery/low-battery-alert.sh"
  shellcheck -s sh -e SC1091 "$DOTFILES_DIR/profile" "$DOTFILES_DIR/profile-personal"
fi

if command -v zsh >/dev/null 2>&1; then
  zsh -n "$DOTFILES_DIR/zshrc" "$DOTFILES_DIR"/config/zsh/*.zsh
fi

echo "=== 3. Doom transclusion :ID: anchors ==="
anchor_count="$(rg -n --glob '*.org' ':ID:[ \t]+(17012046-9e32-465e-aecc-6221d41a4c9b|8ddef015-b20c-4555-a310-52f833677bc2|a888bc99-bf31-4827-80cd-577e1c669853|1488894d-b724-4539-a6d1-d6153b7eb343)' "$DOTFILES_DIR/config/doom" | wc -l | tr -d ' ')"
if [ "$anchor_count" != "4" ]; then
  echo "Expected 4 cross-repo :ID: anchors in config/doom, found $anchor_count" >&2
  exit 1
fi

if command -v emacs >/dev/null 2>&1 && [ -d "$HOME/.config/emacs/.local/straight" ]; then
  echo "=== 4. Doom lisp/*-test.el ERT suite ==="
  shopt -s nullglob
  builds=("$HOME"/.config/emacs/.local/straight/build-*/)
  ert_test_files=("$DOTFILES_DIR"/config/doom/lisp/*-test.el)
  shopt -u nullglob
  B="${builds[${#builds[@]}-1]:-}"
  if [ -n "$B" ] && [ "${#ert_test_files[@]}" -gt 0 ]; then
    ert_load_args=()
    for test_file in "${ert_test_files[@]}"; do
      test_base="${test_file##*/}"
      ert_load_args+=(-l "${test_base%.el}")
    done
    emacs --batch -Q \
      -L "$DOTFILES_DIR/config/doom/lisp" \
      -L "${B}org" -L "${B}org-fc" -L "${B}persist" -L "${B}hydra" \
      -L "${B}ox-hugo" -L "${B}tomelr" -L "${B}dash" -L "${B}s" \
      -L "${B}f" -L "${B}compat" -L "${B}citeproc" -L "${B}parsebib" \
      -L "${B}queue" -L "${B}string-inflection" -L "${B}request" \
      -L "${B}jsonrpc" -L "${B}eglot" -L "${B}refactor" -L "${B}flymake" \
      -L "${B}visual-fill-column" \
      "${ert_load_args[@]}" \
      -f ert-run-tests-batch-and-exit
  fi
fi

if [ "$(uname -s)" = "Darwin" ] && command -v plutil >/dev/null 2>&1; then
  echo "=== 5a. macOS LaunchAgent plist template validation ==="
  shopt -s nullglob
  plist_templates=("$DOTFILES_DIR"/macos/LaunchAgents/*.plist.template)
  shopt -u nullglob
  if [ "${#plist_templates[@]}" -gt 0 ]; then
    for tpl in "${plist_templates[@]}"; do
      tmp_plist="$(mktemp "${TMPDIR:-/tmp}/dotfiles-plist-check.XXXXXX")"
      while IFS= read -r line || [ -n "$line" ]; do
        printf '%s\n' "${line//@HOME@//Users/example}"
      done < "$tpl" > "$tmp_plist"
      if ! /usr/bin/plutil -lint "$tmp_plist"; then
        rm -f "$tmp_plist"
        exit 1
      fi
      rm -f "$tmp_plist"
    done
  fi
fi

if [ "$(uname -s)" = "Linux" ] && command -v systemd-analyze >/dev/null 2>&1; then
  echo "=== 5b. Systemd user unit validation ==="
  tmp_sd_home="$(mktemp -d)"
  mkdir -p "$tmp_sd_home/.config/systemd/user" "$tmp_sd_home/.scripts/utility"
  cp "$DOTFILES_DIR/config/systemd/user/emacs-hang-watchdog.timer" \
     "$DOTFILES_DIR/config/systemd/user/emacs-hang-watchdog.service" \
     "$tmp_sd_home/.config/systemd/user/"
  cp "$DOTFILES_DIR/scripts/utility/emacs-hang-dump.py" \
     "$tmp_sd_home/.scripts/utility/emacs-hang-dump.py"
  chmod 0755 "$tmp_sd_home/.scripts/utility/emacs-hang-dump.py"
  verify_out="$(HOME="$tmp_sd_home" systemd-analyze --user --man=no --generators=no verify \
    "$tmp_sd_home/.config/systemd/user/emacs-hang-watchdog.timer" \
    "$tmp_sd_home/.config/systemd/user/emacs-hang-watchdog.service" 2>&1)"
  rm -rf "$tmp_sd_home"
  if [ -n "$verify_out" ]; then
    printf '%s\n' "$verify_out" >&2
    exit 1
  fi
fi

if [ "$(uname -s)" = "Linux" ] && command -v desktop-file-validate >/dev/null 2>&1; then
  echo "=== 5c. Desktop entry validation ==="
  desktop-file-validate "$DOTFILES_DIR"/local/share/applications/*.desktop
fi

echo "=== 6. Secret-hook test suite ==="
bash "$DOTFILES_DIR/scripts/tests/check_secrets_test.sh"

echo "=== 7. Python test suite ==="
shopt -s nullglob
lint_prose_test_files=("$DOTFILES_DIR"/config/ai/lint_prose/*_test.py)
shopt -u nullglob
if [ "${#lint_prose_test_files[@]}" -eq 0 ]; then
  echo "Expected at least one *_test.py module in config/ai/lint_prose" >&2
  exit 1
fi
lint_prose_test_modules=()
for test_file in "${lint_prose_test_files[@]}"; do
  test_base="${test_file##*/}"
  lint_prose_test_modules+=("lint_prose.${test_base%.py}")
done
PYTHONPATH="$DOTFILES_DIR/config/ai" python3 -S -B -m unittest "${lint_prose_test_modules[@]}"
python3 -B -m unittest discover -s "$DOTFILES_DIR/scripts/tests" -p '*_test.py'

echo "All checks passed."
