#!/usr/bin/env bash
# Post-process Voxtype voice transcriptions via `agy` (Gemini Hydrogen Low).
# Reads raw transcription from stdin and prints cleaned text to stdout.
# Falls back to the raw transcription on any error, timeout, or empty output.
set -euo pipefail

RAW_TEXT="$(cat)"

# Pass empty or whitespace-only input straight through.
if [ -z "${RAW_TEXT//[[:space:]]/}" ]; then
    printf '%s' "$RAW_TEXT"
    exit 0
fi

MODEL="${VOXTYPE_AGY_MODEL:-gemini-4-hydrogen-low}"
TIMEOUT="${VOXTYPE_AGY_TIMEOUT:-10s}"

if ! command -v agy >/dev/null 2>&1; then
    printf '%s' "$RAW_TEXT"
    exit 0
fi

PROMPT="Clean up this voice dictation. Fix punctuation, capitalization, and obvious transcription errors (especially technical terms), and remove filler words (um, uh). Preserve the speaker's meaning and phrasing. Return ONLY the cleaned text with no preamble, markdown, or surrounding quotes:

${RAW_TEXT}"

if CLEANED="$(agy --model "$MODEL" --disable-slash-commands --print-timeout "$TIMEOUT" -p "$PROMPT" 2>/dev/null)" \
    && [ -n "${CLEANED//[[:space:]]/}" ]; then
    printf '%s' "$CLEANED"
else
    printf '%s' "$RAW_TEXT"
fi
