"""Configuration parsing, validation, regex precompilation, and caching."""

from collections.abc import Iterable, Mapping, Sequence
import copy
import dataclasses
import difflib
import functools
import json
import os
import re
import types
from typing import TypeAlias

from . import models

_OVERLAY_ENV_VAR = 'LINT_PROSE_OVERLAY_DIR'
_USER_GLOSSARY_ENV_VAR = 'LINT_PROSE_GLOSSARY_PATH'
_GLOSSARY_FILE_SUFFIXES: tuple[str, ...] = ('.txt', '.lst', '.glossary')
_DEFAULT_BACKTICK_MSG = 'Avoid backticking plain prose token.'
_DEFAULT_BACKTICK_FIX = 'Remove backticks around the plain prose term.'
_MAX_CACHE_ENTRIES = 32
_HARPER_RULE_PREFIX = 'harper.'
_FOOTNOTE_KEY = 'footnote_integrity'
_MISSING = object()
_SEVERITIES: Mapping[str, models.Severity] = types.MappingProxyType({
    'error': 'error',
    'warning': 'warning',
    'info': 'info',
    'suggestion': 'info',
})

_FileStamp: TypeAlias = tuple[int, int] | None
_AncestorsByProfile: TypeAlias = Mapping[
    models.ProfileName, tuple[models.ProfileName, ...]
]


def validate_profile(
    profile: str,
    valid_profiles: Iterable[str] | None = None,
) -> models.ProfileName:
  """Validates a profile name against the active profile set.

  Args:
    profile: Profile name to validate.
    valid_profiles: Allowed profile names from a compiled config, or None to
      validate against `models.SUPPORTED_PROFILES`.

  Returns:
    The validated profile name.

  Raises:
    ValueError: If `profile` is not in the active profile set.
  """
  allowed = (
      frozenset(valid_profiles)
      if valid_profiles is not None
      else models.SUPPORTED_PROFILES
  )
  if profile not in allowed:
    expected = sorted(allowed)
    message = f'Unknown profile {profile!r}; expected one of {expected}'
    close = difflib.get_close_matches(profile, expected, n=1)
    if close:
      message += f'; did you mean {close[0]!r}?'
    raise ValueError(message)
  return profile


def _is_executable_file(path: str) -> bool:
  return os.path.isfile(path) and os.access(path, os.X_OK)


def describe_rejected_binary_override(
    bin_override: str | None = None,
    *,
    arg_name: str,
    env_var: str,
) -> str:
  """Returns a diagnostic when an explicit or env binary override is unusable.

  Args:
    bin_override: Explicit binary path override, or None to check `env_var`.
    arg_name: Argument name shown when `bin_override` is rejected.
    env_var: Environment variable name checked when `bin_override` is None.

  Returns:
    Human-readable rejection detail, or empty string when no override was
    rejected.
  """
  if bin_override is not None:
    if _is_executable_file(os.path.expanduser(bin_override)):
      return ''
    rendered = bin_override if bin_override.strip() else repr(bin_override)
    return f'{arg_name}={rendered} is not an executable file'
  env_bin = os.environ.get(env_var, '').strip()
  if env_bin and not _is_executable_file(os.path.expanduser(env_bin)):
    return f'{env_var}={env_bin} is not an executable file'
  return ''


def resolve_backend_binary(
    bin_override: str | None = None,
    *,
    env_var: str,
    default_name: str,
    fallback_names: Sequence[str] = (),
) -> str | None:
  """Resolves an executable backend binary from override, env, or search.

  Resolution order:
    1. Explicit `bin_override` (expands `~`; returns None if non-executable; no
       fallback).
    2. `env_var` when non-empty after stripping whitespace (expands `~`;
       returns None if non-executable; no fallback).
    3. Each name in `(default_name, *fallback_names)` in order, checking
       `shutil.which(name)` and then `~/.local/bin/<name>`.

  Args:
    bin_override: Explicit binary path override, or None to check environment
      and search paths.
    env_var: Environment variable checked when `bin_override` is None.
    default_name: Primary executable name searched first.
    fallback_names: Optional ordered executable names searched after
      `default_name`.

  Returns:
    Path to an executable binary, or None when none is found.
  """
  if bin_override is not None:
    expanded = os.path.expanduser(bin_override)
    return expanded if _is_executable_file(expanded) else None
  env_bin = os.environ.get(env_var, '').strip()
  if env_bin:
    expanded = os.path.expanduser(env_bin)
    return expanded if _is_executable_file(expanded) else None
  # Deferred so `--safety-only` and hook callers skip `shutil` import cost.
  import shutil  # pylint: disable=g-import-not-at-top

  seen: set[str] = set()
  for name in (default_name, *fallback_names):
    if not name or name in seen:
      continue
    seen.add(name)
    if found := shutil.which(name):
      return found
    fallback = os.path.expanduser(os.path.join('~', '.local', 'bin', name))
    if _is_executable_file(fallback):
      return fallback
  return None


def resolve_base_dir() -> str:
  """Returns the directory containing `profiles.json`, supporting symlinks."""
  local_dir = os.path.dirname(os.path.abspath(__file__))
  if os.path.isfile(os.path.join(local_dir, 'profiles.json')):
    return local_dir
  return os.path.dirname(os.path.realpath(__file__))


def resolve_overlay_dir(
    overlay_dir: str | None = None,
    base_dir: str | None = None,
) -> str | None:
  """Resolves an explicit or auto-discovered overlay directory, or None.

  Args:
    overlay_dir: Explicit overlay directory path. Passing None or `""` falls
      through to auto-discovery (`LINT_PROSE_OVERLAY_DIR`, sibling
      `work_overlay/`, then `~/.config/lint_prose/overlay`) instead of disabling
      overlays.
    base_dir: Base package directory used to locate a sibling `work_overlay/`,
      or None to resolve via `resolve_base_dir`.

  Returns:
    Real path of the resolved overlay directory, or None when no candidate
    directory exists.

  Raises:
    FileNotFoundError: If a non-empty `overlay_dir` argument or a non-empty
      `LINT_PROSE_OVERLAY_DIR` environment variable points to a missing
      directory.
  """
  if overlay_dir:
    expanded = os.path.expanduser(overlay_dir)
    if not os.path.isdir(expanded):
      raise FileNotFoundError(f'Overlay directory not found: {expanded}')
    return os.path.realpath(expanded)
  env_overlay = os.environ.get(_OVERLAY_ENV_VAR, '')
  if env_overlay:
    expanded = os.path.expanduser(env_overlay)
    if not os.path.isdir(expanded):
      raise FileNotFoundError(
          f'{_OVERLAY_ENV_VAR} directory not found: {expanded}'
      )
    return os.path.realpath(expanded)
  resolved_base = base_dir if base_dir is not None else resolve_base_dir()
  candidates = (
      os.path.join(resolved_base, 'work_overlay'),
      os.path.join('~', '.config', 'lint_prose', 'overlay'),
  )
  for candidate in candidates:
    if os.path.isdir(expanded := os.path.expanduser(candidate)):
      return os.path.realpath(expanded)
  return None


def resolve_user_glossary_path(
    glossary_path: str | None = None,
) -> str | None:
  """Resolves an explicit or auto-discovered user glossary file, or None.

  Args:
    glossary_path: Explicit user glossary path, or None to check
      `LINT_PROSE_GLOSSARY_PATH` and then `~/.config/lint_prose/glossary.txt`.

  Returns:
    Real path to an existing user glossary file, or None when no default file
    exists.

  Raises:
    FileNotFoundError: If an explicit `glossary_path` or a non-empty
      `LINT_PROSE_GLOSSARY_PATH` points to a missing file.
    ValueError: If an explicit `glossary_path` or a non-empty
      `LINT_PROSE_GLOSSARY_PATH` is a directory rather than a regular file.
  """
  explicit = glossary_path or os.environ.get(_USER_GLOSSARY_ENV_VAR, '')
  if explicit:
    expanded = os.path.expanduser(explicit)
    if os.path.isdir(expanded):
      raise ValueError(f'Glossary path is a directory: {expanded}')
    if not os.path.isfile(expanded):
      raise FileNotFoundError(f'Glossary file not found: {expanded}')
    return os.path.realpath(expanded)
  default_path = os.path.expanduser(
      os.path.join('~', '.config', 'lint_prose', 'glossary.txt')
  )
  if os.path.isfile(default_path):
    return os.path.realpath(default_path)
  return None


def parse_glossary_lines(text: str) -> tuple[str, ...]:
  """Parses newline-separated glossary terms, skipping blanks and comments."""
  seen: dict[str, None] = {}
  for raw_line in text.splitlines():
    stripped = raw_line.strip()
    if not stripped or stripped.startswith('#'):
      continue
    seen[stripped] = None
  return tuple(seen)


def _looks_like_glossary_path(spec: str) -> bool:
  return (
      '/' in spec
      or os.sep in spec
      or spec.startswith('~')
      or spec.lower().endswith(_GLOSSARY_FILE_SUFFIXES)
  )


def load_glossary_terms(
    specs: Sequence[str] = (),
    *,
    use_user_glossary: bool = True,
    user_glossary_path: str | None = None,
) -> tuple[str, ...]:
  """Loads deduplicated glossary terms from user defaults and CLI specs.

  Each item in `specs` may be either an existing newline-delimited file path
  (ignoring empty lines and `#` comments) or a comma-separated list of inline
  terms. Specs that resemble file paths (contain a path separator, start with
  `~`, or end in `.txt`, `.lst`, or `.glossary`) raise `FileNotFoundError` when
  missing so typos fail loudly.

  Args:
    specs: Ordered CLI `--glossary` values (files or inline comma lists).
    use_user_glossary: When True, auto-loads `~/.config/lint_prose/glossary.txt`
      (or `LINT_PROSE_GLOSSARY_PATH`) if present.
    user_glossary_path: Optional explicit user glossary file path overriding
      auto-discovery when `use_user_glossary` is True.

  Returns:
    Deduplicated tuple of glossary terms in discovery order.

  Raises:
    FileNotFoundError: If a glossary file path does not exist.
    ValueError: If a spec is empty or points to a directory.
  """
  seen: dict[str, None] = {}
  if use_user_glossary:
    resolved_user = resolve_user_glossary_path(user_glossary_path)
    if resolved_user is not None:
      with open(resolved_user, encoding='utf-8') as file_obj:
        for term in parse_glossary_lines(file_obj.read()):
          seen[term] = None

  for raw_spec in specs:
    spec = raw_spec.strip()
    if not spec:
      raise ValueError('--glossary value must not be empty.')
    expanded = os.path.expanduser(spec)
    if os.path.isfile(expanded):
      with open(expanded, encoding='utf-8') as file_obj:
        for term in parse_glossary_lines(file_obj.read()):
          seen[term] = None
      continue
    if _looks_like_glossary_path(spec):
      if os.path.isdir(expanded):
        raise ValueError(f'Glossary path is a directory: {expanded}')
      raise FileNotFoundError(f'Glossary file not found: {expanded}')
    inline_terms = [part.strip() for part in spec.split(',') if part.strip()]
    if not inline_terms:
      raise ValueError('--glossary value must contain at least one term.')
    for term in inline_terms:
      seen[term] = None
  return tuple(seen)


def parse_disabled_rules(specs: Sequence[str] = ()) -> tuple[str, ...]:
  """Parses repeatable or comma-separated `--disable` rule specifications.

  Args:
    specs: Sequence of rule IDs or comma-separated rule ID strings.

  Returns:
    Deduplicated tuple of trimmed rule IDs preserving first-seen casing.

  Raises:
    ValueError: If any specification is empty or yields no rule names.
  """
  parsed: list[list[str]] = []
  for raw_spec in specs:
    spec = raw_spec.strip()
    if not spec:
      raise ValueError('--disable value must not be empty.')
    items = [part.strip() for part in spec.split(',') if part.strip()]
    if not items:
      raise ValueError('--disable value must contain at least one rule ID.')
    parsed.append(items)
  return merge_rule_names(*parsed)


def merge_rule_names(*rule_iterables: Iterable[str]) -> tuple[str, ...]:
  """Merges rule IDs with case-insensitive deduplication.

  Args:
    *rule_iterables: Rule ID iterables, merged in order.

  Returns:
    Tuple of rule IDs preserving the first-seen casing and order.
  """
  seen_lower: dict[str, str] = {}
  for rules in rule_iterables:
    for rule in rules:
      seen_lower.setdefault(rule.lower(), rule)
  return tuple(seen_lower.values())


def split_backend_rule_names(
    rules: Iterable[str],
) -> tuple[tuple[str, ...], tuple[str, ...]]:
  """Splits rule IDs into Vale and Harper backend rule names.

  Args:
    rules: Rule IDs such as `em-dash`, `cashpw.Slop`, or `harper.LongSentences`.

  Returns:
    `(vale_rules, harper_rules)`: dotted rule IDs without a `harper.` prefix,
    and Harper rule names with the case-insensitive `harper.` prefix removed.
    Undotted structural rule IDs appear in neither tuple.
  """
  vale_rules: list[str] = []
  harper_rules: list[str] = []
  for rule in rules:
    if rule.lower().startswith(_HARPER_RULE_PREFIX):
      if harper_rule := rule[len(_HARPER_RULE_PREFIX) :]:
        harper_rules.append(harper_rule)
    elif '.' in rule:
      vale_rules.append(rule)
  return merge_rule_names(vale_rules), merge_rule_names(harper_rules)


def deep_merge(
    base_data: models.JsonObject,
    overlay_data: models.JsonObject,
) -> models.JsonObject:
  """Deeply merges `overlay_data` into a fresh copy of `base_data`."""
  merged: dict[str, object] = {
      str(key): copy.deepcopy(item) for key, item in base_data.items()
  }
  for key, value in overlay_data.items():
    existing = merged.get(key)
    if isinstance(existing, dict) and isinstance(value, Mapping):
      merged[key] = deep_merge(existing, value)
    elif isinstance(existing, list) and isinstance(value, list):
      merged[key] = existing + copy.deepcopy(value)
    else:
      merged[key] = copy.deepcopy(value)
  return merged


def _merge_footnote_integrity(
    parent: models.JsonObject,
    child: models.JsonObject,
) -> models.JsonObject:
  """Merges `footnote_integrity` across `mode` and legacy key styles.

  A child `mode` replaces the parent policy. Child `enabled`/`ban_all` keys
  apply on top of the parent's resolved mode, so `enabled: false` over a
  `ban_all` parent disables footnote checks instead of raising, and a legacy
  child over a parent `mode` takes effect instead of being ignored.

  Args:
    parent: Parent or base `footnote_integrity` mapping.
    child: Child or overlay `footnote_integrity` mapping.

  Returns:
    A `{'mode': ...}` mapping, or the child's raw `mode` for later validation.
  """
  if child.get('mode') is not None:
    return {'mode': copy.deepcopy(child['mode'])}
  parent_mode = _parse_footnote_mode(parent)
  has_enabled = child.get('enabled') is not None
  has_ban_all = child.get('ban_all') is not None
  enabled = _get_bool(
      child, 'enabled', parent_mode is not models.FootnoteMode.DISABLED
  )
  ban_all = _get_bool(
      child, 'ban_all', enabled and parent_mode is models.FootnoteMode.BAN_ALL
  )
  if has_ban_all and ban_all and not has_enabled:
    enabled = True
  merged_mode = _parse_footnote_mode({'enabled': enabled, 'ban_all': ban_all})
  return {'mode': merged_mode.value}


def _merge_profile_dicts(
    parent: models.JsonObject,
    child: models.JsonObject,
) -> models.JsonObject:
  """Deep-merges a child profile over a parent profile.

  Used for both overlay-over-base profile merges and `"extends"` resolution.
  `footnote_integrity` merges atomically via `_merge_footnote_integrity`.

  Args:
    parent: Parent or base profile mapping.
    child: Child or overlay profile mapping.

  Returns:
    A fresh merged mapping; neither input is mutated.
  """
  merged = dict(
      deep_merge(
          parent,
          {key: value for key, value in child.items() if key != _FOOTNOTE_KEY},
      )
  )
  if _FOOTNOTE_KEY in child:
    child_footnote = child[_FOOTNOTE_KEY]
    parent_footnote = parent.get(_FOOTNOTE_KEY)
    if isinstance(child_footnote, Mapping) and isinstance(
        parent_footnote, Mapping
    ):
      merged[_FOOTNOTE_KEY] = _merge_footnote_integrity(
          parent_footnote, child_footnote
      )
    else:
      merged[_FOOTNOTE_KEY] = copy.deepcopy(child_footnote)
  return merged


def _merge_config_dicts(
    base_data: models.JsonObject,
    overlay_data: models.JsonObject,
) -> models.JsonObject:
  """Deep-merges overlay config over base config, profile by profile."""
  merged = dict(
      deep_merge(
          base_data,
          {
              key: value
              for key, value in overlay_data.items()
              if key != 'profiles'
          },
      )
  )
  if 'profiles' not in overlay_data:
    return merged
  base_profiles = base_data.get('profiles')
  overlay_profiles = overlay_data['profiles']
  if not isinstance(base_profiles, Mapping) or not isinstance(
      overlay_profiles, Mapping
  ):
    merged['profiles'] = copy.deepcopy(overlay_profiles)
    return merged
  profiles: dict[str, object] = {
      str(name): copy.deepcopy(data) for name, data in base_profiles.items()
  }
  for raw_name, child in overlay_profiles.items():
    name = str(raw_name)
    parent = profiles.get(name)
    if isinstance(parent, Mapping) and isinstance(child, Mapping):
      profiles[name] = _merge_profile_dicts(parent, child)
    else:
      profiles[name] = copy.deepcopy(child)
  merged['profiles'] = profiles
  return merged


def _normalize_severity(raw: object, default: str) -> models.Severity:
  """Normalizes and validates a severity string against `_SEVERITIES`."""
  candidate = default if raw is None else raw
  if not isinstance(candidate, str):
    raise ValueError(
        f'Invalid severity {candidate!r}; expected a severity string.'
    )
  normalized = _SEVERITIES.get(candidate.lower())
  if normalized is None:
    valid = ', '.join(sorted(_SEVERITIES))
    raise ValueError(
        f'Unknown severity {candidate!r}; expected one of: {valid}'
    )
  return normalized


def _as_mapping(raw: object) -> models.JsonObject:
  return raw if isinstance(raw, Mapping) else {}


def _as_sequence(raw: object) -> Sequence[object]:
  if isinstance(raw, Sequence) and not isinstance(raw, (str, bytes)):
    return raw
  return ()


def _dedupe_strings(values: Iterable[object]) -> tuple[str, ...]:
  seen: dict[str, None] = {}
  for item in values:
    if text := str(item):
      seen[text] = None
  return tuple(seen)


def _get_int(data: models.JsonObject, key: str, default: int) -> int:
  raw = data.get(key)
  if isinstance(raw, bool) or not isinstance(raw, (int, float, str)):
    return default
  return int(raw)


def _get_float(data: models.JsonObject, key: str, default: float) -> float:
  raw = data.get(key)
  if isinstance(raw, bool) or not isinstance(raw, (int, float, str)):
    return default
  return float(raw)


def _get_bool(data: models.JsonObject, key: str, default: bool) -> bool:
  raw = data.get(key)
  if raw is None:
    return default
  if not isinstance(raw, bool):
    raise ValueError(
        f'Invalid boolean value for {key!r}: {raw!r}; expected true or false.'
    )
  return raw


def _get_optional_nonneg_int(data: models.JsonObject, key: str) -> int | None:
  raw = data.get(key)
  if raw is None:
    return None
  if isinstance(raw, bool) or not isinstance(raw, int) or raw < 0:
    raise ValueError(
        f'Invalid integer value for {key!r}: {raw!r}; '
        'expected a non-negative integer or null.'
    )
  return raw


def _parse_scope(
    data: models.JsonObject, default: models.PatternScope
) -> models.PatternScope:
  raw = data.get('scope')
  if raw is None:
    return default
  try:
    return models.PatternScope(str(raw))
  except ValueError as err:
    valid = ', '.join(scope.value for scope in models.PatternScope)
    raise ValueError(
        f'Unknown pattern scope {raw!r}; expected one of: {valid}'
    ) from err


def _compile_regex(pattern: str, flags: int = 0) -> re.Pattern[str]:
  try:
    return re.compile(pattern, flags)
  except re.error as err:
    raise ValueError(f'Invalid regex pattern {pattern!r}: {err}') from err


def _as_pattern_entry(raw_entry: object) -> tuple[models.JsonObject, str]:
  """Normalizes a string or mapping JSON entry into `(entry, pattern)`."""
  if isinstance(raw_entry, str):
    if not raw_entry:
      raise ValueError('Pattern entry must be a non-empty string.')
    return ({'pattern': raw_entry}, raw_entry)
  if not isinstance(raw_entry, Mapping):
    raise ValueError(
        f'Invalid pattern entry {raw_entry!r}; expected a string or object.'
    )
  pattern = raw_entry.get('pattern')
  if not isinstance(pattern, str) or not pattern:
    raise ValueError(
        f'Pattern entry {raw_entry!r} requires a non-empty string "pattern".'
    )
  return (raw_entry, pattern)


def _parse_profile_list(
    raw: object,
    field_name: str,
    valid_profiles: frozenset[models.ProfileName],
) -> frozenset[models.ProfileName]:
  if not isinstance(raw, Sequence) or isinstance(raw, (str, bytes)):
    raise ValueError(
        f'Invalid {field_name} {raw!r}; expected a list of profile names.'
    )
  return frozenset(validate_profile(str(item), valid_profiles) for item in raw)


def _with_descendants(
    profiles: frozenset[models.ProfileName],
    ancestors_by_profile: _AncestorsByProfile,
) -> frozenset[models.ProfileName]:
  """Returns `profiles` plus every profile that transitively extends one."""
  return frozenset(
      name
      for name, ancestors in ancestors_by_profile.items()
      if name in profiles or not profiles.isdisjoint(ancestors)
  )


def _parse_explicit_exclusions(
    entry: models.JsonObject,
    valid_profiles: frozenset[models.ProfileName],
) -> frozenset[models.ProfileName]:
  raw_exclude = entry.get('exclude_profiles')
  if raw_exclude is None:
    return frozenset()
  return _parse_profile_list(raw_exclude, 'exclude_profiles', valid_profiles)


def _parse_entry_profiles(
    entry: models.JsonObject,
    default_profiles: frozenset[models.ProfileName] | None,
    ancestors_by_profile: _AncestorsByProfile,
) -> frozenset[models.ProfileName] | None:
  """Resolves active profiles from `profiles` or `exclude_profiles`.

  Profiles that extend a listed (or default) profile inherit its inclusion or
  exclusion.

  Args:
    entry: JSON pattern entry.
    default_profiles: Profiles used when the entry lists neither key, or None
      for every profile.
    ancestors_by_profile: Each valid profile's ancestors, nearest first.

  Returns:
    The active profile set, or None for every profile.

  Raises:
    ValueError: If both keys are set or a listed profile is unknown.
  """
  valid_profiles = frozenset(ancestors_by_profile)
  raw_include = entry.get('profiles')
  if raw_include is not None and entry.get('exclude_profiles') is not None:
    raise ValueError(
        'Pattern rule cannot specify both "profiles" and "exclude_profiles".'
    )
  if raw_include is not None:
    return _with_descendants(
        _parse_profile_list(raw_include, 'profiles', valid_profiles),
        ancestors_by_profile,
    )
  if entry.get('exclude_profiles') is not None:
    excluded = _parse_explicit_exclusions(entry, valid_profiles)
    return valid_profiles - _with_descendants(excluded, ancestors_by_profile)
  if default_profiles is None:
    return None
  return _with_descendants(default_profiles, ancestors_by_profile)


def _nearest_profile_override(
    lineage: Sequence[models.ProfileName],
    overrides: Mapping[models.ProfileName, models.JsonObject],
    explicitly_excluded: frozenset[models.ProfileName],
) -> models.JsonObject | None:
  """Returns the closest override along `lineage` (self first), if any.

  An explicit `exclude_profiles` entry closer than any override stops the walk,
  so an excluded child never inherits its parent's override.
  """
  for name in lineage:
    if name in overrides:
      return overrides[name]
    if name in explicitly_excluded:
      return None
  return None


def _parse_footnote_mode(footnote: models.JsonObject) -> models.FootnoteMode:
  """Parses explicit `mode` or legacy `(enabled, ban_all)` footnote config."""
  raw_mode = footnote.get('mode')
  if raw_mode is not None:
    if not isinstance(raw_mode, str):
      raise ValueError(
          f'Invalid footnote_integrity mode {raw_mode!r}; expected a string.'
      )
    try:
      return models.FootnoteMode(raw_mode)
    except ValueError as err:
      valid = ', '.join(mode.value for mode in models.FootnoteMode)
      raise ValueError(
          f'Unknown footnote_integrity mode {raw_mode!r}; '
          f'expected one of: {valid}'
      ) from err
  enabled = _get_bool(footnote, 'enabled', False)
  ban_all = _get_bool(footnote, 'ban_all', False)
  if not enabled and ban_all:
    raise ValueError(
        'Invalid footnote_integrity config: enabled=False conflicts with '
        'ban_all=True.'
    )
  if not enabled:
    return models.FootnoteMode.DISABLED
  if ban_all:
    return models.FootnoteMode.BAN_ALL
  return models.FootnoteMode.VALIDATE


def _parse_require_markdown_tag(cl_data: models.JsonObject) -> str:
  raw_tag = cl_data.get('require_markdown_tag', _MISSING)
  if raw_tag is _MISSING:
    return 'MARKDOWN=true'
  if raw_tag is None:
    return ''
  if not isinstance(raw_tag, str):
    raise ValueError(
        f'Invalid require_markdown_tag {raw_tag!r}; expected a string or null.'
    )
  return raw_tag


def _collect_cl_strings(
    merged: models.JsonObject,
    profile_data: models.JsonObject,
    cl_data: models.JsonObject,
    key: str,
) -> tuple[str, ...]:
  items: list[object] = []
  for source in (merged, profile_data, cl_data):
    items.extend(_as_sequence(source.get(key)))
  return _dedupe_strings(items)


def _parse_pattern_count_limits(
    raw_entries: object,
) -> tuple[models.PatternCountLimit, ...]:
  """Compiles `short_prose_limits.pattern_counts` JSON entries."""
  if raw_entries is None:
    return ()
  if not isinstance(raw_entries, Sequence) or isinstance(
      raw_entries, (str, bytes)
  ):
    raise ValueError(
        f'Invalid pattern_counts {raw_entries!r}; expected a list of objects.'
    )
  limits: list[models.PatternCountLimit] = []
  for raw_entry in raw_entries:
    if not isinstance(raw_entry, Mapping):
      raise ValueError(
          f'Invalid pattern_counts entry {raw_entry!r}; expected an object.'
      )
    pattern = raw_entry.get('pattern')
    if not isinstance(pattern, str) or not pattern:
      raise ValueError(
          f'pattern_counts entry {raw_entry!r} requires a non-empty string '
          '"pattern".'
      )
    re_flags = re.IGNORECASE if _get_bool(raw_entry, 'ignorecase', False) else 0
    warn = _get_optional_nonneg_int(raw_entry, 'warn')
    error = _get_optional_nonneg_int(raw_entry, 'error')
    if warn is not None and error is not None and warn > error:
      raise ValueError(
          f'pattern_counts entry {pattern!r} has warn ({warn}) > error '
          f'({error}).'
      )
    message = str(
        raw_entry.get('message', 'Too many matches ({count}; {limit}).')
    )
    try:
      message.format(count=0, limit='max 0')
    except (KeyError, ValueError, IndexError, AttributeError, TypeError) as err:
      raise ValueError(
          f'pattern_counts entry {pattern!r} has invalid message template '
          f'{message!r}: {err}'
      ) from err
    limits.append(
        models.PatternCountLimit(
            rule=str(raw_entry.get('rule', 'short-prose-limits')),
            regex=_compile_regex(pattern, re_flags),
            warn=warn,
            error=error,
            message=message,
            fix=str(raw_entry.get('fix', '')),
        )
    )
  return tuple(limits)


def _parse_short_prose_limits(
    raw_data: object,
) -> models.ShortProseLimitsConfig:
  """Parses a profile's `short_prose_limits` mapping."""
  data = _as_mapping(raw_data)
  if not data:
    return models.ShortProseLimitsConfig()

  def _pair(warn_key: str, error_key: str) -> tuple[int | None, int | None]:
    warn = _get_optional_nonneg_int(data, warn_key)
    error = _get_optional_nonneg_int(data, error_key)
    if warn is not None and error is not None and warn > error:
      raise ValueError(
          f'short_prose_limits has {warn_key} ({warn}) > {error_key} ({error}).'
      )
    return (warn, error)

  warn_words, error_words = _pair('warn_words', 'error_words')
  warn_wps, error_wps = _pair(
      'warn_words_per_sentence', 'error_words_per_sentence'
  )
  warn_sentences, error_sentences = _pair('warn_sentences', 'error_sentences')
  warn_line_refs, error_line_refs = _pair('warn_line_refs', 'error_line_refs')
  warn_semicolons, error_semicolons = _pair(
      'warn_semicolons', 'error_semicolons'
  )
  warn_parens, error_parens = _pair(
      'warn_parentheticals', 'error_parentheticals'
  )
  warn_backticks, error_backticks = _pair(
      'warn_unique_backticks', 'error_unique_backticks'
  )
  return models.ShortProseLimitsConfig(
      enabled=_get_bool(data, 'enabled', False),
      warn_words=warn_words,
      error_words=error_words,
      warn_words_per_sentence=warn_wps,
      error_words_per_sentence=error_wps,
      warn_sentences=warn_sentences,
      error_sentences=error_sentences,
      warn_line_refs=warn_line_refs,
      error_line_refs=error_line_refs,
      warn_semicolons=warn_semicolons,
      error_semicolons=error_semicolons,
      warn_parentheticals=warn_parens,
      error_parentheticals=error_parens,
      warn_unique_backticks=warn_backticks,
      error_unique_backticks=error_backticks,
      warn_backtick_lead=_get_bool(data, 'warn_backtick_lead', False),
      warn_bare_urls=_get_bool(data, 'warn_bare_urls', False),
      pattern_counts=_parse_pattern_count_limits(data.get('pattern_counts')),
  )


def _parse_profile_config(
    merged: models.JsonObject,
    profile_data: models.JsonObject,
) -> models.ProfileConfig:
  """Parses one profile section into an immutable `ProfileConfig`."""
  density = _as_mapping(profile_data.get('backtick_density'))
  wall = _as_mapping(profile_data.get('bold_colon_wall'))
  label_echo = _as_mapping(profile_data.get('bold_label_echo'))
  list_lead_count = _as_mapping(profile_data.get('list_lead_count'))
  nested_list = _as_mapping(profile_data.get('nested_list'))
  footnote = _as_mapping(profile_data.get('footnote_integrity'))
  details = _as_mapping(profile_data.get('details_layer'))
  cl_data = _as_mapping(profile_data.get('cl_hygiene'))
  acronyms = _as_mapping(profile_data.get('acronyms'))
  banned_headers = frozenset(
      stripped
      for item in _as_sequence(cl_data.get('banned_headers'))
      if (stripped := str(item).strip().lower())
  )
  disabled_rules = _parse_rule_name_list(
      profile_data.get('disabled_rules'), 'disabled_rules'
  )
  vale_from_disabled, harper_from_disabled = split_backend_rule_names(
      disabled_rules
  )
  return models.ProfileConfig(
      backtick_density=models.BacktickDensityConfig(
          enabled=_get_bool(density, 'enabled', False),
          min_words=_get_int(density, 'min_words', 20),
          warn_per_100w=_get_float(density, 'warn_per_100w', 1.0),
          error_per_100w=_get_float(density, 'error_per_100w', 2.0),
          max_per_sentence=_get_int(density, 'max_per_sentence', 3),
      ),
      short_prose_limits=_parse_short_prose_limits(
          profile_data.get('short_prose_limits')
      ),
      bold_colon_wall=models.BoldColonWallConfig(
          enabled=_get_bool(wall, 'enabled', False),
          error_consecutive=_get_int(wall, 'error_consecutive', 4),
          warn_min_list_items=_get_int(wall, 'warn_min_list_items', 4),
          warn_ratio=_get_float(wall, 'warn_ratio', 0.5),
          warn_whole_paragraph=_get_bool(wall, 'warn_whole_paragraph', True),
      ),
      bold_label_echo=models.BoldLabelEchoConfig(
          enabled=_get_bool(label_echo, 'enabled', False),
      ),
      list_lead_count=models.ListLeadCountConfig(
          enabled=_get_bool(list_lead_count, 'enabled', False),
      ),
      nested_list=models.NestedListConfig(
          enabled=_get_bool(nested_list, 'enabled', False),
          max_depth=max(1, _get_int(nested_list, 'max_depth', 2)),
      ),
      footnote_integrity=models.FootnoteIntegrityConfig(
          mode=_parse_footnote_mode(footnote),
      ),
      details_layer=models.DetailsLayerConfig(
          enabled=_get_bool(details, 'enabled', False),
          max_backticks_per_paragraph_above_details=_get_int(
              details, 'max_backticks_per_paragraph_above_details', 1
          ),
      ),
      cl_hygiene=models.ClHygieneConfig(
          enabled=_get_bool(cl_data, 'enabled', False),
          max_subject_len=_get_int(cl_data, 'max_subject_len', 72),
          banned_headers=banned_headers,
          require_markdown_tag=_parse_require_markdown_tag(cl_data),
          footer_ignore_prefixes=_collect_cl_strings(
              merged, profile_data, cl_data, 'footer_ignore_prefixes'
          ),
          required_final_footer_tags=_collect_cl_strings(
              merged, profile_data, cl_data, 'required_final_footer_tags'
          ),
      ),
      acronyms=models.AcronymsConfig(
          enabled=_get_bool(acronyms, 'enabled', False),
          min_count=max(1, _get_int(acronyms, 'min_count', 1)),
          skip_details=_get_bool(acronyms, 'skip_details', False),
      ),
      vale_disabled_rules=merge_rule_names(
          _dedupe_strings(
              _as_sequence(profile_data.get('vale_disabled_rules'))
          ),
          vale_from_disabled,
      ),
      harper_disabled_rules=merge_rule_names(
          _parse_rule_name_list(
              profile_data.get('harper_disabled_rules'),
              'harper_disabled_rules',
          ),
          harper_from_disabled,
      ),
      disabled_rules=disabled_rules,
  )


def _expand_pattern_entry(
    raw_entry: object,
    *,
    default_rule: str,
    default_scope: models.PatternScope,
    default_profiles: frozenset[models.ProfileName] | None,
    ancestors_by_profile: _AncestorsByProfile,
) -> tuple[models.CompiledPatternRule, ...]:
  """Compiles one JSON pattern entry (expanding `profile_overrides` if set).

  A profile without its own override inherits the nearest ancestor's override.
  """
  entry, pattern = _as_pattern_entry(raw_entry)
  valid_profiles = frozenset(ancestors_by_profile)

  rule_name = str(entry.get('rule', default_rule))
  re_flags = (re.IGNORECASE if _get_bool(entry, 'ignorecase', True) else 0) | (
      re.MULTILINE if _get_bool(entry, 'multiline', False) else 0
  )
  parent_scope = _parse_scope(entry, default_scope)
  base_rule = models.CompiledPatternRule(
      rule=rule_name,
      regex=_compile_regex(pattern, re_flags),
      message=str(entry.get('message', f'Disallowed pattern ({rule_name}).')),
      fix=str(entry.get('fix', '')),
      severity=_normalize_severity(entry.get('severity'), 'error'),
      non_overridable=_get_bool(entry, 'non_overridable', True),
      scope=parent_scope,
      profiles=_parse_entry_profiles(
          entry, default_profiles, ancestors_by_profile
      ),
      syntax_error=_get_bool(entry, 'syntax_error', False),
  )

  raw_overrides = entry.get('profile_overrides')
  if raw_overrides is None:
    return (base_rule,)
  if not isinstance(raw_overrides, Mapping) or not raw_overrides:
    raise ValueError(
        f'Pattern rule {rule_name!r} has invalid profile_overrides; '
        'expected a non-empty mapping.'
    )

  explicit_overrides: dict[models.ProfileName, models.JsonObject] = {}
  for profile_key, override_raw in raw_overrides.items():
    profile_name = validate_profile(str(profile_key), valid_profiles)
    if not isinstance(override_raw, Mapping):
      raise ValueError(
          f'Pattern rule {rule_name!r} override for {profile_name!r} '
          'must be a mapping.'
      )
    explicit_overrides[profile_name] = override_raw
  explicitly_excluded = _parse_explicit_exclusions(entry, valid_profiles)

  expanded: list[models.CompiledPatternRule] = []
  overridden: set[models.ProfileName] = set()
  for profile_name, ancestors in ancestors_by_profile.items():
    override_raw = _nearest_profile_override(
        (profile_name, *ancestors), explicit_overrides, explicitly_excluded
    )
    if override_raw is None:
      continue
    overridden.add(profile_name)
    expanded.append(
        dataclasses.replace(
            base_rule,
            message=str(override_raw.get('message', base_rule.message)),
            fix=str(override_raw.get('fix', base_rule.fix)),
            severity=_normalize_severity(
                override_raw.get('severity'), base_rule.severity
            ),
            non_overridable=_get_bool(
                override_raw, 'non_overridable', base_rule.non_overridable
            ),
            scope=_parse_scope(override_raw, parent_scope),
            profiles=frozenset({profile_name}),
            syntax_error=_get_bool(
                override_raw, 'syntax_error', base_rule.syntax_error
            ),
        )
    )

  parent_profiles = _parse_entry_profiles(entry, None, ancestors_by_profile)
  if parent_profiles and (remaining := parent_profiles - overridden):
    expanded.append(dataclasses.replace(base_rule, profiles=remaining))
  return tuple(expanded)


def _parse_pattern_rules(
    raw_entries: object,
    *,
    default_rule: str,
    default_scope: models.PatternScope,
    default_profiles: frozenset[models.ProfileName] | None,
    ancestors_by_profile: _AncestorsByProfile,
) -> tuple[models.CompiledPatternRule, ...]:
  """Compiles a sequence of JSON pattern entries into pattern rules."""
  rules: list[models.CompiledPatternRule] = []
  for raw_entry in _as_sequence(raw_entries):
    rules.extend(
        _expand_pattern_entry(
            raw_entry,
            default_rule=default_rule,
            default_scope=default_scope,
            default_profiles=default_profiles,
            ancestors_by_profile=ancestors_by_profile,
        )
    )
  return tuple(rules)


def _parse_backtick_rules(
    raw_entries: object,
    *,
    ancestors_by_profile: _AncestorsByProfile,
) -> tuple[models.CompiledBacktickRule, ...]:
  """Compiles a sequence of JSON backticked-prose entries."""
  rules: list[models.CompiledBacktickRule] = []
  for raw_entry in _as_sequence(raw_entries):
    entry, pattern = _as_pattern_entry(raw_entry)
    re_flags = re.IGNORECASE if _get_bool(entry, 'ignorecase', False) else 0
    rules.append(
        models.CompiledBacktickRule(
            regex=_compile_regex(pattern, re_flags),
            message=str(entry.get('message', _DEFAULT_BACKTICK_MSG)),
            fix=str(entry.get('fix', _DEFAULT_BACKTICK_FIX)),
            severity=_normalize_severity(entry.get('severity'), 'warning'),
            non_overridable=_get_bool(entry, 'non_overridable', False),
            profiles=_parse_entry_profiles(entry, None, ancestors_by_profile),
        )
    )
  return tuple(rules)


def _parse_shortlink_config(
    merged: models.JsonObject,
    *,
    ancestors_by_profile: _AncestorsByProfile,
) -> models.ShortlinkCollisionConfig | None:
  """Compiles shortlink collision prefixes and profile settings, or None.

  Profiles that extend a listed profile inherit shortlink collision checks.
  """
  valid_profiles = frozenset(ancestors_by_profile)
  cleaned = _dedupe_strings(
      stripped
      for raw in _as_sequence(merged.get('shortlink_collision_prefixes'))
      if (stripped := str(raw).strip().rstrip('/'))
  )
  if not cleaned:
    return None
  escaped = '|'.join(re.escape(prefix) for prefix in cleaned)
  compiled_regex = _compile_regex(
      rf'(?<![/\w.])(?:{escaped})/'
      r'(?:[A-Za-z0-9._-]+/(?:[A-Za-z0-9._/-]*[A-Za-z0-9_/-])?|'
      r'[A-Za-z0-9._-]+\.[A-Za-z0-9]+)'
  )
  default_profiles = ('bug',) if 'bug' in valid_profiles else ()
  raw_profiles = merged.get('shortlink_collision_profiles', default_profiles)
  if raw_profiles is None:
    profiles: frozenset[models.ProfileName] = frozenset()
  elif isinstance(raw_profiles, Sequence) and not isinstance(
      raw_profiles, (str, bytes)
  ):
    profiles = _with_descendants(
        frozenset(
            validate_profile(str(item), valid_profiles) for item in raw_profiles
        ),
        ancestors_by_profile,
    )
  else:
    raise ValueError(
        f'Invalid shortlink_collision_profiles {raw_profiles!r}; '
        'expected a list of profile names or null.'
    )
  return models.ShortlinkCollisionConfig(
      regex=compiled_regex,
      profiles=profiles,
      severity=_normalize_severity(
          merged.get('shortlink_collision_severity'), 'error'
      ),
      non_overridable=_get_bool(
          merged, 'shortlink_collision_non_overridable', False
      ),
  )


def _parse_bin_names(raw: object, field_name: str) -> tuple[str, ...]:
  """Parses and validates fallback executable names from config JSON."""
  if raw is None:
    return ()
  if not isinstance(raw, Sequence) or isinstance(raw, (str, bytes)):
    raise ValueError(
        f'Invalid {field_name} {raw!r}; expected a list of binary names.'
    )
  seen: dict[str, None] = {}
  for item in raw:
    if (
        not isinstance(item, str)
        or not item
        or '/' in item
        or '\\' in item
        or os.sep in item
        or item == '.'
        or '..' in item
        or any(ch.isspace() for ch in item)
    ):
      raise ValueError(
          f'Invalid {field_name} entry {item!r}; expected a bare binary '
          'name without path separators, "..", or whitespace.'
      )
    seen[item] = None
  return tuple(seen)


def _parse_harper_dialect(raw: object) -> str:
  """Parses and validates the Harper English dialect string."""
  if raw is None:
    return 'American'
  if not isinstance(raw, str):
    raise ValueError(
        f'Invalid harper_dialect {raw!r}; expected a dialect string.'
    )
  dialect = raw.strip()
  if (
      not dialect
      or dialect.startswith('-')
      or any(ch.isspace() for ch in dialect)
  ):
    raise ValueError(
        f'Invalid harper_dialect {raw!r}; expected a non-empty dialect name '
        'without whitespace or leading "-".'
    )
  return dialect


def _parse_rule_name_list(raw: object, field_name: str) -> tuple[str, ...]:
  """Parses, validates, and case-insensitively deduplicates config rule IDs."""
  if raw is None:
    return ()
  if not isinstance(raw, Sequence) or isinstance(raw, (str, bytes)):
    raise ValueError(
        f'Invalid {field_name} {raw!r}; expected a list of rule names.'
    )
  names: list[str] = []
  for item in raw:
    if not isinstance(item, str):
      raise ValueError(
          f'Invalid {field_name} entry {item!r}; expected a rule name string.'
      )
    if (
        not item
        or item.lower() == _HARPER_RULE_PREFIX
        or item.startswith('-')
        or ',' in item
        or any(ch.isspace() for ch in item)
    ):
      raise ValueError(
          f'Invalid {field_name} entry {item!r}; expected a non-empty rule '
          'name without whitespace, commas, or leading "-".'
      )
    names.append(item)
  return merge_rule_names(names)


def _parse_harper_mask_patterns(raw: object) -> tuple[re.Pattern[str], ...]:
  """Compiles regex patterns masked before passing prose to Harper."""
  if raw is None:
    return ()
  if not isinstance(raw, Sequence) or isinstance(raw, (str, bytes)):
    raise ValueError(
        f'Invalid harper_mask_patterns {raw!r}; expected a list of regex '
        'patterns.'
    )
  compiled: list[re.Pattern[str]] = []
  for raw_entry in raw:
    entry, pattern = _as_pattern_entry(raw_entry)
    re_flags = re.IGNORECASE if _get_bool(entry, 'ignorecase', False) else 0
    compiled.append(_compile_regex(pattern, re_flags))
  return tuple(compiled)


def extract_known_acronyms(
    raw_entries: Iterable[object],
) -> frozenset[str]:
  """Extracts uppercase ASCII acronym stems from config or vocabulary lines."""
  acronyms: set[str] = set()
  for item in raw_entries:
    token = str(item).strip()
    if not token:
      continue
    stem = token[:-1] if len(token) > 3 and token.endswith('s') else token
    if len(stem) >= 3 and stem.isupper() and stem.isascii() and stem.isalpha():
      acronyms.add(stem)
  return frozenset(acronyms)


def discover_overlay_vocab_dirs(
    overlay_dir: str | None,
) -> tuple[tuple[str, str], ...]:
  """Discovers active overlay Vale vocabulary `(name, real_dir)` pairs.

  Checks `<overlay_dir>/vale_styles/{vocab,Vocab}` in order. Direct
  `accept.txt` or `reject.txt` files register under `'work'`, followed by
  sorted subdirectories by entry name. Duplicate names keep the first match so
  Python acronym loading and Vale vocabulary staging agree.

  Args:
    overlay_dir: Resolved overlay directory path, or None.

  Returns:
    Tuple of `(vocab_name, real_directory_path)` pairs in priority order.
  """
  if overlay_dir is None:
    return ()
  seen: set[str] = set()
  discovered: list[tuple[str, str]] = []
  for dirname in ('vocab', 'Vocab'):
    root = os.path.join(overlay_dir, 'vale_styles', dirname)
    if not os.path.isdir(root):
      continue
    has_direct = os.path.isfile(os.path.join(root, 'accept.txt')) or (
        os.path.isfile(os.path.join(root, 'reject.txt'))
    )
    if has_direct and 'work' not in seen:
      seen.add('work')
      discovered.append(('work', os.path.realpath(root)))
    for entry in sorted(os.listdir(root)):
      sub_dir = os.path.join(root, entry)
      if entry not in seen and os.path.isdir(sub_dir):
        seen.add(entry)
        discovered.append((entry, os.path.realpath(sub_dir)))
  return tuple(discovered)


def _find_overlay_vocab_accept_files(
    overlay_dir: str | None,
) -> tuple[str, ...]:
  """Returns active overlay `accept.txt` paths matching Vale vocab priority."""
  found: list[str] = []
  for _, vocab_dir in discover_overlay_vocab_dirs(overlay_dir):
    accept_path = os.path.join(vocab_dir, 'accept.txt')
    if os.path.isfile(accept_path):
      found.append(accept_path)
  return tuple(found)


def load_overlay_vocab_terms(overlay_dir: str | None) -> tuple[str, ...]:
  """Loads deduplicated raw terms from active overlay `accept.txt` files.

  Args:
    overlay_dir: Resolved overlay directory path, or None when no overlay is
      active.

  Returns:
    Deduplicated tuple of non-empty, non-comment lines from active overlay
    `accept.txt` files in vocabulary priority order.
  """
  seen: dict[str, None] = {}
  for accept_path in _find_overlay_vocab_accept_files(overlay_dir):
    with open(accept_path, encoding='utf-8') as vocab_file:
      for term in parse_glossary_lines(vocab_file.read()):
        seen[term] = None
  return tuple(seen)


def _parse_profile_parents(
    raw_profiles: Mapping[models.ProfileName, models.JsonObject],
) -> dict[models.ProfileName, models.ProfileName]:
  """Validates every `"extends"` value and maps each child to its parent."""
  parent_by_profile: dict[models.ProfileName, models.ProfileName] = {}
  for name, profile_data in raw_profiles.items():
    if 'extends' not in profile_data:
      continue
    raw_parent = profile_data['extends']
    if (
        not isinstance(raw_parent, str)
        or not raw_parent
        or raw_parent != raw_parent.strip()
    ):
      raise ValueError(
          f'Profile {name!r} has invalid "extends" value '
          f'{raw_parent!r}; expected a non-empty profile name string.'
      )
    if raw_parent not in raw_profiles:
      expected = sorted(raw_profiles)
      raise ValueError(
          f'Profile {name!r} extends unknown profile '
          f'{raw_parent!r}; expected one of {expected}.'
      )
    parent_by_profile[name] = raw_parent
  return parent_by_profile


def _resolve_profile_inheritance(
    raw_profiles: Mapping[models.ProfileName, models.JsonObject],
) -> tuple[Mapping[models.ProfileName, models.JsonObject], _AncestorsByProfile]:
  """Resolves single-parent `"extends"` chains with cycle detection.

  Args:
    raw_profiles: Validated raw profile mappings keyed by profile name.

  Returns:
    `(resolved_profiles, ancestors_by_profile)`: each profile merged over its
    ancestors via `_merge_profile_dicts` (without `"extends"` keys), and each
    profile's ancestor names ordered nearest first.

  Raises:
    ValueError: On invalid or unknown `"extends"` values or cycles.
  """
  parent_by_profile = _parse_profile_parents(raw_profiles)
  ancestors_by_profile: dict[str, tuple[str, ...]] = {}
  for name in raw_profiles:
    chain = [name]
    chain_index = {name: 0}
    parent = parent_by_profile.get(name)
    while parent is not None:
      if parent in chain_index:
        cycle = ' -> '.join((*chain[chain_index[parent] :], parent))
        raise ValueError(f'Profile inheritance cycle detected: {cycle}.')
      chain_index[parent] = len(chain)
      chain.append(parent)
      parent = parent_by_profile.get(parent)
    ancestors_by_profile[name] = tuple(chain[1:])

  resolved: dict[models.ProfileName, models.JsonObject] = {}
  for name, ancestors in ancestors_by_profile.items():
    root_name, *descendant_names = (*reversed(ancestors), name)
    merged = _without_extends(raw_profiles[root_name])
    for lineage_name in descendant_names:
      merged = _merge_profile_dicts(
          merged, _without_extends(raw_profiles[lineage_name])
      )
    resolved[name] = merged
  return resolved, ancestors_by_profile


def _without_extends(profile_data: models.JsonObject) -> models.JsonObject:
  return {key: value for key, value in profile_data.items() if key != 'extends'}


def parse_config(
    base_data: models.JsonObject,
    overlay_data: models.JsonObject | None = None,
    *,
    base_dir: str = '',
    overlay_dir: str | None = None,
    extra_known_acronyms: Iterable[str] = (),
) -> models.CompiledConfig:
  """Parses, validates, and compiles base and optional overlay JSON mappings.

  Args:
    base_data: Parsed `profiles.json` mapping.
    overlay_data: Optional parsed `overlay.json` mapping, or None when no
      overlay is applied.
    base_dir: Optional base directory path metadata to attach.
    overlay_dir: Optional overlay directory path metadata, or None.
    extra_known_acronyms: Optional extra known acronym tokens (such as those
      read from overlay Vale `accept.txt` vocabularies).

  Returns:
    An immutable `CompiledConfig` with validated scopes and precompiled regexes.

  Raises:
    ValueError: On unknown profile names, invalid `"extends"` references or
      inheritance cycles, invalid `PatternScope` strings, malformed
      `profile_overrides`, or invalid regex patterns.
  """
  merged: models.JsonObject = (
      _merge_config_dicts(base_data, overlay_data)
      if overlay_data is not None
      else base_data
  )
  raw_profiles = _as_mapping(merged.get('profiles'))
  if not raw_profiles:
    raise ValueError('Configuration must define at least one profile.')
  validated_raw_profiles: dict[models.ProfileName, models.JsonObject] = {}
  for raw_key, raw_profile_data in raw_profiles.items():
    profile_name = str(raw_key)
    if not profile_name or profile_name != profile_name.strip():
      raise ValueError(f'Invalid profile name {raw_key!r}.')
    if not isinstance(raw_profile_data, Mapping):
      raise ValueError(f'Profile {profile_name!r} config must be a mapping.')
    validated_raw_profiles[profile_name] = raw_profile_data
  resolved_profiles, ancestors_by_profile = _resolve_profile_inheritance(
      validated_raw_profiles
  )
  profiles: dict[models.ProfileName, models.ProfileConfig] = {
      profile_name: _parse_profile_config(merged, profile_data)
      for profile_name, profile_data in resolved_profiles.items()
  }
  valid_profiles = frozenset(profiles)
  dismissive_defaults = (
      frozenset({'bug'}) if 'bug' in valid_profiles else frozenset()
  )
  known_acronyms = extract_known_acronyms(
      (*_as_sequence(merged.get('known_acronyms')), *extra_known_acronyms)
  )
  return models.CompiledConfig(
      version=str(merged.get('version', models.SCHEMA_VERSION)),
      profiles=types.MappingProxyType(profiles),
      safety_patterns=_parse_pattern_rules(
          merged.get('safety_patterns'),
          default_rule='safety-pattern',
          default_scope=models.PatternScope.RAW,
          default_profiles=None,
          ancestors_by_profile=ancestors_by_profile,
      ),
      dismissive_triage_patterns=_parse_pattern_rules(
          merged.get('dismissive_triage_patterns'),
          default_rule='dismissive-triage',
          default_scope=models.PatternScope.ABOVE_DETAILS_PROSE,
          default_profiles=dismissive_defaults,
          ancestors_by_profile=ancestors_by_profile,
      ),
      backticked_prose_patterns=_parse_backtick_rules(
          merged.get('backticked_prose_patterns'),
          ancestors_by_profile=ancestors_by_profile,
      ),
      shortlink_collisions=_parse_shortlink_config(
          merged, ancestors_by_profile=ancestors_by_profile
      ),
      base_dir=base_dir,
      overlay_dir=overlay_dir,
      known_acronyms=known_acronyms,
      vale_bin_names=_parse_bin_names(
          merged.get('vale_bin_names'), 'vale_bin_names'
      ),
      harper_dialect=_parse_harper_dialect(merged.get('harper_dialect')),
      harper_disabled_rules=_parse_rule_name_list(
          merged.get('harper_disabled_rules'), 'harper_disabled_rules'
      ),
      harper_bin_names=_parse_bin_names(
          merged.get('harper_bin_names'), 'harper_bin_names'
      ),
      harper_mask_patterns=_parse_harper_mask_patterns(
          merged.get('harper_mask_patterns')
      ),
  )


def _load_json_dict(path: str) -> dict[str, object]:
  with open(path, encoding='utf-8') as file_obj:
    try:
      data = json.load(file_obj)
    except json.JSONDecodeError as err:
      raise ValueError(f'Invalid JSON in {path}: {err}') from err
  if not isinstance(data, dict):
    raise ValueError(f'Expected JSON object in {path}')
  return data


def _stat_stamp(path: str) -> _FileStamp:
  try:
    stat_res = os.stat(path)
  except FileNotFoundError:
    return None
  return (stat_res.st_mtime_ns, stat_res.st_size)


@functools.lru_cache(maxsize=_MAX_CACHE_ENTRIES)
def _load_compiled_config_cached(
    resolved_base: str,
    resolved_overlay: str | None,
    profiles_stamp: _FileStamp,
    overlay_stamp: _FileStamp,
    vocab_stamps: tuple[tuple[str, _FileStamp], ...],
) -> models.CompiledConfig:
  """Loads and compiles base + overlay JSON keyed by file stat stamps."""
  del profiles_stamp  # Used as cache-invalidation key.
  profiles_path = os.path.join(resolved_base, 'profiles.json')
  overlay_data = (
      _load_json_dict(os.path.join(resolved_overlay, 'overlay.json'))
      if resolved_overlay is not None and overlay_stamp is not None
      else None
  )
  extra_acronyms: list[str] = []
  for vocab_path, stamp in vocab_stamps:
    if stamp is None:
      continue
    with open(vocab_path, encoding='utf-8') as vocab_file:
      extra_acronyms.extend(parse_glossary_lines(vocab_file.read()))
  return parse_config(
      _load_json_dict(profiles_path),
      overlay_data,
      base_dir=resolved_base,
      overlay_dir=resolved_overlay,
      extra_known_acronyms=extra_acronyms,
  )


def load_config(
    overlay_dir: str | None = None,
    base_dir: str | None = None,
    *,
    load_vocab: bool = True,
) -> models.CompiledConfig:
  """Loads `profiles.json` and merges optional `<overlay_dir>/overlay.json`.

  Args:
    overlay_dir: Explicit overlay directory path, or None to auto-discover via
      `LINT_PROSE_OVERLAY_DIR`, sibling `work_overlay/`, or
      `~/.config/lint_prose/overlay`.
    base_dir: Directory containing `profiles.json`, or None to resolve relative
      to this package.
    load_vocab: When True, scans and reads active overlay Vale `accept.txt`
      files into `known_acronyms`. Set False on `safety_only` paths so safety
      guards do not fail open on corrupt or missing vocabulary files.

  Returns:
    Compiled, immutable `CompiledConfig` cached by file modification timestamps.

  Raises:
    FileNotFoundError: If `profiles.json`, an explicit `overlay_dir`, or a
      non-empty `LINT_PROSE_OVERLAY_DIR` is missing.
    ValueError: If JSON syntax, profile names, scopes, or regexes are invalid.
  """
  resolved_base = base_dir if base_dir is not None else resolve_base_dir()
  resolved_overlay = resolve_overlay_dir(overlay_dir, resolved_base)
  profiles_path = os.path.join(resolved_base, 'profiles.json')
  overlay_path = (
      os.path.join(resolved_overlay, 'overlay.json')
      if resolved_overlay is not None
      else None
  )
  overlay_stamp = _stat_stamp(overlay_path) if overlay_path else None
  vocab_paths = (
      _find_overlay_vocab_accept_files(resolved_overlay) if load_vocab else ()
  )
  vocab_stamps = tuple((path, _stat_stamp(path)) for path in vocab_paths)
  return _load_compiled_config_cached(
      resolved_base,
      resolved_overlay,
      _stat_stamp(profiles_path),
      overlay_stamp,
      vocab_stamps,
  )
