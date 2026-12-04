#!/usr/bin/env bash
set -euo pipefail

region="$(slurp)" || exit 0
tmp_dir="$(mktemp -d)"
trap 'rm -rf "$tmp_dir"' EXIT

grim -g "$region" "$tmp_dir/ocr-in.png"
tesseract "$tmp_dir/ocr-in.png" "$tmp_dir/ocr-out"
wl-copy < "$tmp_dir/ocr-out.txt"
