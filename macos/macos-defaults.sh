#!/usr/bin/env bash
set -euo pipefail

# Repeatable macOS ergonomics defaults for a Sway-like keyboard workflow.

# Fast key repeat & disable press-and-hold accent popup (so vim keys repeat)
defaults write NSGlobalDomain InitialKeyRepeat -int 15
defaults write NSGlobalDomain KeyRepeat -int 2
defaults write NSGlobalDomain ApplePressAndHoldEnabled -bool false

# Effectively disable Dock hover-popup (use floating kitty+fzf launcher instead;
# Dock process stays running because macOS requires it for Spaces/Cmd+Tab)
defaults write com.apple.dock autohide -bool true
defaults write com.apple.dock autohide-delay -float 1000
defaults write com.apple.dock autohide-time-modifier -float 0
defaults write com.apple.dock no-bouncing -bool true

# Point SwiftBar at dotfiles-managed plugins directory
defaults write com.ameba.SwiftBar PluginDirectory -string "$HOME/.config/swiftbar"

# Keep Mission Control spaces deterministic and AeroSpace-friendly
defaults write com.apple.dock mru-spaces -bool false
defaults write com.apple.dock expose-group-apps -bool true

# Reduce window animation latency & allow Ctrl+Cmd+drag anywhere on borderless windows
defaults write NSGlobalDomain NSAutomaticWindowAnimationsEnabled -bool false
defaults write NSGlobalDomain NSWindowShouldDragOnGesture -bool true

# Disable macOS "Minimize" (Cmd+M), "Minimize All" (Cmd+Option+M), and
# "Enter Full Screen" (Ctrl+Cmd+F / Fn+F) menu shortcuts globally (keeps
# Cmd+Option+M free in Chrome for Google Docs "Add comment" and avoids creating
# separate macOS Full Screen Spaces that conflict with AeroSpace)
defaults write NSGlobalDomain NSUserKeyEquivalents -dict-add "Minimize" '\0'
defaults write NSGlobalDomain NSUserKeyEquivalents -dict-add "Minimize All" '\0'
defaults write NSGlobalDomain NSUserKeyEquivalents -dict-add "Enter Full Screen" '\0'

# Solid Tomorrow Night (#1d1f21) desktop wallpaper across all displays (matches kitty & Sway)
WALLPAPER_PATH="$(cd "$(dirname "$0")" && pwd)/wallpaper-tomorrow-night.png"
if [ -f "$WALLPAPER_PATH" ]; then
  /usr/bin/osascript -l JavaScript -e "
    ObjC.import('AppKit');
    const url = \$.NSURL.fileURLWithPath('${WALLPAPER_PATH}');
    const ws = \$.NSWorkspace.sharedWorkspace;
    const screens = \$.NSScreen.screens;
    for (let i = 0; i < screens.count; i++) {
      ws.setDesktopImageURLForScreenOptionsError(url, screens.objectAtIndex(i), \$({}), Ref());
    }
  " >/dev/null 2>&1 || true
fi

# Keyboard remapping is managed per-app via Karabiner-Elements (config/karabiner/karabiner.json)

killall Dock 2>/dev/null || true
echo "Applied macOS defaults."
