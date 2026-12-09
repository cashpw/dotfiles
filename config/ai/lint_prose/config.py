"""Configuration parsing, validation, regex precompilation, and caching."""

from collections.abc import Iterable, Mapping, Sequence
import copy
import dataclasses
import json
import os
import re
import types

from . import models

_OVERLAY_ENV_VAR = 'LINT_PROSE_OVERLAY_DIR'
_DEFAULT_BACKTICK_MSG = 'Avoid backticking plain prose token.'
_DEFAULT_BACKTICK_FIX = 'Remove backticks around the plain prose term.'
_MAX_CACHE_ENTRIES = 32
_PROFILE_NAMES: Mapping[str, models.ProfileName] = types.MappingProxyType({
    'human-doc': 'human-doc',
    'cl-desc': 'cl-desc',
    'bug': 'bug',
})
_SEVERITIES: Mapping[str, models.Severity] = types.MappingProxyType(
    {'error': 'error', 'info': 'info', 'suggestion': 'info'}
)

_FileStamp = tuple[int, int] | None
_CacheKey = tuple[str, str | None, _FileStamp, _FileStamp]
_CONFIG_CACHE: dict[_CacheKey, models.CompiledConfig] = {}


def validate_profile(profile: str) -> models.ProfileName:
  """Validates and narrows a profile name string."""
  validated = _PROFILE_NAMES.get(profile)
  if validated is None:
    expected = sorted(models.SUPPORTED_PROFILES)
    raise ValueError(f'Unknown profile {profile!r}; expected one of {expected}')
  return validated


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
  """Resolves an explicit or auto-discovered overlay directory, or None."""
  if overlay_dir:
    expanded = os.path.expanduser(overlay_dir)
    if not os.path.isdir(expanded):
      raise FileNotFoundError(f'Overlay directory not found: {expanded}')
    return os.path.realpath(expanded)
  resolved_base = base_dir if base_dir is not None else resolve_base_dir()
  candidates = (
      os.environ.get(_OVERLAY_ENV_VAR, ''),
      os.path.join(resolved_base, 'work_overlay'),
      os.path.join('~', '.config', 'lint_prose', 'overlay'),
  )
  for candidate in candidates:
    if candidate and os.path.isdir(expanded := os.path.expanduser(candidate)):
      return os.path.realpath(expanded)
  return None


def deep_merge(
    base_data: models.JsonObject,
    overlay_data: models.JsonObject,
) -> dict[str, object]:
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


def _normalize_severity(raw: object, default: str) -> models.Severity:
  text = str(default if raw is None else raw).lower()
  return _SEVERITIES.get(text, 'warning')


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
  return default if raw is None else bool(raw)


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


def _as_pattern_entry(
    raw_entry: object,
) -> tuple[models.JsonObject, str] | None:
  """Normalizes a string or mapping JSON entry into `(entry, pattern)`."""
  if isinstance(raw_entry, str):
    entry: models.JsonObject = {'pattern': raw_entry}
  elif isinstance(raw_entry, Mapping):
    entry = raw_entry
  else:
    return None
  pattern = entry.get('pattern')
  if not isinstance(pattern, str) or not pattern:
    return None
  return (entry, pattern)


def _parse_optional_profiles(
    raw: object,
    default_profiles: frozenset[models.ProfileName] | None,
) -> frozenset[models.ProfileName] | None:
  items = _as_sequence(raw)
  if not items:
    return default_profiles
  return frozenset(validate_profile(str(item)) for item in items)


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


def _parse_profile_config(
    merged: models.JsonObject,
    profile_data: models.JsonObject,
) -> models.ProfileConfig:
  """Parses one profile section into an immutable `ProfileConfig`."""
  density = _as_mapping(profile_data.get('backtick_density'))
  wall = _as_mapping(profile_data.get('bold_colon_wall'))
  footnote = _as_mapping(profile_data.get('footnote_integrity'))
  details = _as_mapping(profile_data.get('details_layer'))
  cl_data = _as_mapping(profile_data.get('cl_hygiene'))
  banned_headers = frozenset(
      stripped
      for item in _as_sequence(cl_data.get('banned_headers'))
      if (stripped := str(item).strip().lower())
  )
  return models.ProfileConfig(
      backtick_density=models.BacktickDensityConfig(
          enabled=_get_bool(density, 'enabled', False),
          min_words=_get_int(density, 'min_words', 20),
          warn_per_100w=_get_float(density, 'warn_per_100w', 1.0),
          error_per_100w=_get_float(density, 'error_per_100w', 2.0),
          max_per_sentence=_get_int(density, 'max_per_sentence', 3),
      ),
      bold_colon_wall=models.BoldColonWallConfig(
          enabled=_get_bool(wall, 'enabled', False),
          error_consecutive=_get_int(wall, 'error_consecutive', 4),
          warn_min_list_items=_get_int(wall, 'warn_min_list_items', 4),
          warn_ratio=_get_float(wall, 'warn_ratio', 0.5),
          warn_whole_paragraph=_get_bool(wall, 'warn_whole_paragraph', True),
      ),
      footnote_integrity=models.FootnoteIntegrityConfig(
          enabled=_get_bool(footnote, 'enabled', False),
          ban_all=_get_bool(footnote, 'ban_all', False),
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
          require_markdown_tag=str(
              cl_data.get('require_markdown_tag', 'MARKDOWN=true')
          ),
          footer_ignore_prefixes=_collect_cl_strings(
              merged, profile_data, cl_data, 'footer_ignore_prefixes'
          ),
          required_final_footer_tags=_collect_cl_strings(
              merged, profile_data, cl_data, 'required_final_footer_tags'
          ),
      ),
      vale_disabled_rules=_dedupe_strings(
          _as_sequence(profile_data.get('vale_disabled_rules'))
      ),
  )


def _expand_pattern_entry(
    raw_entry: object,
    *,
    default_rule: str,
    default_scope: models.PatternScope,
    default_profiles: frozenset[models.ProfileName] | None,
) -> tuple[models.CompiledPatternRule, ...]:
  """Compiles one JSON pattern entry (expanding `profile_overrides` if set)."""
  parsed = _as_pattern_entry(raw_entry)
  if parsed is None:
    return ()
  entry, pattern = parsed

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
      profiles=_parse_optional_profiles(
          entry.get('profiles'), default_profiles
      ),
  )

  raw_overrides = entry.get('profile_overrides')
  if raw_overrides is None:
    return (base_rule,)
  if not isinstance(raw_overrides, Mapping) or not raw_overrides:
    raise ValueError(
        f'Pattern rule {rule_name!r} has invalid profile_overrides; '
        'expected a non-empty mapping.'
    )

  expanded: list[models.CompiledPatternRule] = []
  overridden: set[models.ProfileName] = set()
  for profile_key, override_raw in raw_overrides.items():
    profile_name = validate_profile(str(profile_key))
    if not isinstance(override_raw, Mapping):
      raise ValueError(
          f'Pattern rule {rule_name!r} override for {profile_name!r} '
          'must be a mapping.'
      )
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
        )
    )

  parent_profiles = _parse_optional_profiles(entry.get('profiles'), None)
  if parent_profiles and (remaining := parent_profiles - overridden):
    expanded.append(dataclasses.replace(base_rule, profiles=remaining))
  return tuple(expanded)


def _parse_pattern_rules(
    raw_entries: object,
    *,
    default_rule: str,
    default_scope: models.PatternScope,
    default_profiles: frozenset[models.ProfileName] | None,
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
        )
    )
  return tuple(rules)


def _parse_backtick_rules(
    raw_entries: object,
) -> tuple[models.CompiledBacktickRule, ...]:
  """Compiles a sequence of JSON backticked-prose entries."""
  rules: list[models.CompiledBacktickRule] = []
  for raw_entry in _as_sequence(raw_entries):
    parsed = _as_pattern_entry(raw_entry)
    if parsed is None:
      continue
    entry, pattern = parsed
    re_flags = re.IGNORECASE if _get_bool(entry, 'ignorecase', False) else 0
    rules.append(
        models.CompiledBacktickRule(
            regex=_compile_regex(pattern, re_flags),
            message=str(entry.get('message', _DEFAULT_BACKTICK_MSG)),
            fix=str(entry.get('fix', _DEFAULT_BACKTICK_FIX)),
            severity=_normalize_severity(entry.get('severity'), 'warning'),
            non_overridable=_get_bool(entry, 'non_overridable', False),
            profiles=_parse_optional_profiles(entry.get('profiles'), None),
        )
    )
  return tuple(rules)


def _parse_shortlink_config(
    merged: models.JsonObject,
) -> models.ShortlinkCollisionConfig | None:
  """Compiles shortlink collision prefixes and profile settings, or None."""
  cleaned = _dedupe_strings(
      stripped
      for raw in _as_sequence(merged.get('shortlink_collision_prefixes'))
      if (stripped := str(raw).strip().rstrip('/'))
  )
  if not cleaned:
    return None
  escaped = '|'.join(re.escape(prefix) for prefix in cleaned)
  compiled_regex = _compile_regex(
      r'(?<![/\w.])(?:'
      + escaped
      + r')/(?:[A-Za-z0-9._-]+/(?:[A-Za-z0-9._/-]*[A-Za-z0-9_/-])?|'
      r'[A-Za-z0-9._-]+\.[A-Za-z0-9]+)'
  )
  raw_profiles = _as_sequence(
      merged.get('shortlink_collision_profiles', ('bug',))
  )
  return models.ShortlinkCollisionConfig(
      regex=compiled_regex,
      profiles=frozenset(validate_profile(str(item)) for item in raw_profiles),
      severity=_normalize_severity(
          merged.get('shortlink_collision_severity'), 'error'
      ),
      non_overridable=_get_bool(
          merged, 'shortlink_collision_non_overridable', False
      ),
  )


def parse_config(
    base_data: models.JsonObject,
    overlay_data: models.JsonObject | None = None,
    *,
    base_dir: str = '',
    overlay_dir: str | None = None,
) -> models.CompiledConfig:
  """Parses, validates, and compiles base and optional overlay JSON mappings.

  Args:
    base_data: Parsed `profiles.json` mapping.
    overlay_data: Optional parsed `overlay.json` mapping, or None when no
      overlay is applied.
    base_dir: Optional base directory path metadata to attach.
    overlay_dir: Optional overlay directory path metadata, or None.

  Returns:
    An immutable `CompiledConfig` with validated scopes and precompiled regexes.

  Raises:
    ValueError: On unknown profile names, invalid `PatternScope` strings,
      malformed `profile_overrides`, or invalid regex patterns.
  """
  merged: models.JsonObject = (
      deep_merge(base_data, overlay_data)
      if overlay_data is not None
      else base_data
  )
  raw_profiles = _as_mapping(merged.get('profiles'))
  for profile_key in raw_profiles:
    validate_profile(str(profile_key))

  profiles = {
      profile_name: _parse_profile_config(
          merged, _as_mapping(raw_profiles.get(profile_name))
      )
      for profile_name in _PROFILE_NAMES.values()
  }
  return models.CompiledConfig(
      version=str(merged.get('version', models.SCHEMA_VERSION)),
      profiles=types.MappingProxyType(profiles),
      safety_patterns=_parse_pattern_rules(
          merged.get('safety_patterns'),
          default_rule='safety-pattern',
          default_scope=models.PatternScope.RAW,
          default_profiles=None,
      ),
      dismissive_triage_patterns=_parse_pattern_rules(
          merged.get('dismissive_triage_patterns'),
          default_rule='dismissive-triage',
          default_scope=models.PatternScope.ABOVE_DETAILS_PROSE,
          default_profiles=frozenset({'bug'}),
      ),
      backticked_prose_patterns=_parse_backtick_rules(
          merged.get('backticked_prose_patterns')
      ),
      shortlink_collisions=_parse_shortlink_config(merged),
      footer_ignore_prefixes=_dedupe_strings(
          _as_sequence(merged.get('footer_ignore_prefixes'))
      ),
      required_final_footer_tags=_dedupe_strings(
          _as_sequence(merged.get('required_final_footer_tags'))
      ),
      base_dir=base_dir,
      overlay_dir=overlay_dir,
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


def load_config(
    overlay_dir: str | None = None,
    base_dir: str | None = None,
) -> models.CompiledConfig:
  """Loads `profiles.json` and merges optional `<overlay_dir>/overlay.json`.

  Args:
    overlay_dir: Explicit overlay directory path, or None to auto-discover via
      `LINT_PROSE_OVERLAY_DIR`, sibling `work_overlay/`, or
      `~/.config/lint_prose/overlay`.
    base_dir: Directory containing `profiles.json`, or None to resolve relative
      to this package.

  Returns:
    Compiled, immutable `CompiledConfig` cached by file modification timestamps.

  Raises:
    FileNotFoundError: If `profiles.json` or an explicit `overlay_dir` is
      missing.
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
  cache_key: _CacheKey = (
      resolved_base,
      resolved_overlay,
      _stat_stamp(profiles_path),
      overlay_stamp,
  )
  if (cached := _CONFIG_CACHE.get(cache_key)) is not None:
    return cached

  overlay_data = (
      _load_json_dict(overlay_path)
      if overlay_path and overlay_stamp is not None
      else None
  )
  compiled = parse_config(
      _load_json_dict(profiles_path),
      overlay_data,
      base_dir=resolved_base,
      overlay_dir=resolved_overlay,
  )
  if len(_CONFIG_CACHE) >= _MAX_CACHE_ENTRIES:
    _CONFIG_CACHE.clear()
  _CONFIG_CACHE[cache_key] = compiled
  return compiled
