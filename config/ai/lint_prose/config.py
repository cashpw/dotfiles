"""Configuration parsing, validation, regex precompilation, and caching."""

from collections.abc import Iterable, Mapping, Sequence
import json
import os
import re
import types

from . import models

_OVERLAY_ENV_VAR = 'LINT_PROSE_OVERLAY_DIR'
_DEFAULT_BACKTICK_MSG = 'Avoid backticking plain prose token.'
_DEFAULT_BACKTICK_FIX = 'Remove backticks around the plain prose term.'
_MAX_CACHE_ENTRIES = 32

_FileStamp = tuple[int, int] | None
_CacheKey = tuple[str, str | None, _FileStamp, _FileStamp]
_CONFIG_CACHE: dict[_CacheKey, models.CompiledConfig] = {}


def validate_profile(profile: str) -> models.ProfileName:
  """Validates and narrows a profile name string.

  Args:
    profile: Candidate profile name.

  Returns:
    The validated `ProfileName` literal.

  Raises:
    ValueError: If `profile` is not one of `SUPPORTED_PROFILES`.
  """
  match profile:
    case 'human-doc':
      return 'human-doc'
    case 'cl-desc':
      return 'cl-desc'
    case 'bug':
      return 'bug'
    case _:
      expected = sorted(models.SUPPORTED_PROFILES)
      raise ValueError(
          f'Unknown profile {profile!r}; expected one of {expected}'
      )


def normalize_severity(raw: str) -> models.Severity:
  """Normalizes a severity string to `'error'`, `'warning'`, or `'info'`."""
  lowered = raw.lower()
  if lowered == 'error':
    return 'error'
  if lowered in ('info', 'suggestion'):
    return 'info'
  return 'warning'


def parse_pattern_scope(raw_scope: str) -> models.PatternScope:
  """Parses and validates a pattern scope string.

  Args:
    raw_scope: Scope identifier from `profiles.json` or `overlay.json`.

  Returns:
    The matching `PatternScope` enum value.

  Raises:
    ValueError: If `raw_scope` is not a valid `PatternScope`.
  """
  try:
    return models.PatternScope(raw_scope)
  except ValueError as err:
    valid = ', '.join(scope.value for scope in models.PatternScope)
    raise ValueError(
        f'Unknown pattern scope {raw_scope!r}; expected one of: {valid}'
    ) from err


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
  """Resolves the active overlay directory path.

  Search order when `overlay_dir` is None or empty:
    1. `LINT_PROSE_OVERLAY_DIR` environment variable.
    2. Sibling `<base_dir>/work_overlay` directory.
    3. User `~/.config/lint_prose/overlay` directory.

  Args:
    overlay_dir: Explicit overlay directory path, or None to auto-discover.
    base_dir: Base directory containing `profiles.json`, or None to infer it
      from this module's location.

  Returns:
    Resolved real path to an existing overlay directory, or None if no overlay
    directory is configured or present.

  Raises:
    FileNotFoundError: If an explicit `overlay_dir` does not exist.
  """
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
    if candidate:
      expanded = os.path.expanduser(candidate)
      if os.path.isdir(expanded):
        return os.path.realpath(expanded)
  return None


def _deep_copy_json(value: object) -> object:
  if isinstance(value, Mapping):
    return {str(key): _deep_copy_json(item) for key, item in value.items()}
  if isinstance(value, list):
    return [_deep_copy_json(item) for item in value]
  return value


def deep_merge(
    base_data: models.JsonObject,
    overlay_data: models.JsonObject,
) -> dict[str, object]:
  """Deeply merges `overlay_data` into a fresh copy of `base_data`.

  Nested mappings merge recursively; lists concatenate with deep-copied items
  so neither input mapping is mutated.

  Args:
    base_data: Base JSON object mapping.
    overlay_data: Overlay JSON object mapping.

  Returns:
    A new merged dictionary.
  """
  merged: dict[str, object] = {
      str(key): _deep_copy_json(item) for key, item in base_data.items()
  }
  for key, value in overlay_data.items():
    existing = merged.get(key)
    if isinstance(existing, dict) and isinstance(value, Mapping):
      merged[key] = deep_merge(existing, value)
    elif isinstance(existing, list) and isinstance(value, list):
      merged[key] = existing + [_deep_copy_json(item) for item in value]
    else:
      merged[key] = _deep_copy_json(value)
  return merged


def _as_mapping(raw: object) -> models.JsonObject:
  return raw if isinstance(raw, Mapping) else {}


def _as_sequence(raw: object) -> Sequence[object]:
  if isinstance(raw, Sequence) and not isinstance(raw, (str, bytes)):
    return raw
  return ()


def _dedupe_strings(values: Iterable[object]) -> tuple[str, ...]:
  seen: dict[str, None] = {}
  for item in values:
    text = str(item)
    if text:
      seen[text] = None
  return tuple(seen)


def _as_int(raw: object, default: int) -> int:
  if isinstance(raw, bool):
    return default
  if isinstance(raw, (int, float, str)):
    return int(raw)
  return default


def _as_float(raw: object, default: float) -> float:
  if isinstance(raw, bool):
    return default
  if isinstance(raw, (int, float, str)):
    return float(raw)
  return default


def _as_bool(raw: object, default: bool) -> bool:
  return default if raw is None else bool(raw)


def _compile_regex(pattern: str, flags: int = 0) -> re.Pattern[str]:
  try:
    return re.compile(pattern, flags)
  except re.error as err:
    raise ValueError(f'Invalid regex pattern {pattern!r}: {err}') from err


def _parse_optional_profiles(
    raw: object,
    default_profiles: frozenset[models.ProfileName] | None,
) -> frozenset[models.ProfileName] | None:
  if raw is None:
    return default_profiles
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
  density_data = _as_mapping(profile_data.get('backtick_density'))
  backtick_density = models.BacktickDensityConfig(
      enabled=_as_bool(density_data.get('enabled'), False),
      min_words=_as_int(density_data.get('min_words'), 20),
      warn_per_100w=_as_float(density_data.get('warn_per_100w'), 1.0),
      error_per_100w=_as_float(density_data.get('error_per_100w'), 2.0),
      max_per_sentence=_as_int(density_data.get('max_per_sentence'), 3),
  )

  wall_data = _as_mapping(profile_data.get('bold_colon_wall'))
  bold_colon_wall = models.BoldColonWallConfig(
      enabled=_as_bool(wall_data.get('enabled'), False),
      error_consecutive=_as_int(wall_data.get('error_consecutive'), 4),
      warn_min_list_items=_as_int(wall_data.get('warn_min_list_items'), 4),
      warn_ratio=_as_float(wall_data.get('warn_ratio'), 0.5),
      warn_whole_paragraph=_as_bool(
          wall_data.get('warn_whole_paragraph'), True
      ),
  )

  footnote_data = _as_mapping(profile_data.get('footnote_integrity'))
  footnote_integrity = models.FootnoteIntegrityConfig(
      enabled=_as_bool(footnote_data.get('enabled'), False),
      ban_all=_as_bool(footnote_data.get('ban_all'), False),
  )

  details_data = _as_mapping(profile_data.get('details_layer'))
  details_layer = models.DetailsLayerConfig(
      enabled=_as_bool(details_data.get('enabled'), False),
      max_backticks_per_paragraph_above_details=_as_int(
          details_data.get('max_backticks_per_paragraph_above_details'), 1
      ),
  )

  cl_data = _as_mapping(profile_data.get('cl_hygiene'))
  banned_headers = frozenset(
      stripped
      for item in _as_sequence(cl_data.get('banned_headers'))
      if (stripped := str(item).strip().lower())
  )
  cl_hygiene = models.ClHygieneConfig(
      enabled=_as_bool(cl_data.get('enabled'), False),
      max_subject_len=_as_int(cl_data.get('max_subject_len'), 72),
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
  )

  vale_disabled = _dedupe_strings(
      _as_sequence(profile_data.get('vale_disabled_rules'))
  )
  return models.ProfileConfig(
      backtick_density=backtick_density,
      bold_colon_wall=bold_colon_wall,
      footnote_integrity=footnote_integrity,
      details_layer=details_layer,
      cl_hygiene=cl_hygiene,
      vale_disabled_rules=vale_disabled,
  )


def _expand_pattern_entry(
    raw_entry: object,
    *,
    default_rule: str,
    default_scope: models.PatternScope,
    default_profiles: frozenset[models.ProfileName] | None,
) -> tuple[models.CompiledPatternRule, ...]:
  """Compiles one JSON pattern entry (expanding `profile_overrides` if set)."""
  if isinstance(raw_entry, str):
    entry: models.JsonObject = {'pattern': raw_entry}
  elif isinstance(raw_entry, Mapping):
    entry = raw_entry
  else:
    return ()

  pattern = entry.get('pattern')
  if not isinstance(pattern, str) or not pattern:
    return ()

  rule_name = str(entry.get('rule', default_rule))
  base_message = str(entry.get('message', f'Disallowed pattern ({rule_name}).'))
  base_fix = str(entry.get('fix', ''))
  base_severity = normalize_severity(str(entry.get('severity', 'error')))
  base_non_overridable = _as_bool(entry.get('non_overridable'), True)
  ignorecase = _as_bool(entry.get('ignorecase'), True)
  multiline = _as_bool(entry.get('multiline'), False)
  re_flags = (re.IGNORECASE if ignorecase else 0) | (
      re.MULTILINE if multiline else 0
  )
  compiled_regex = _compile_regex(pattern, re_flags)

  raw_overrides = entry.get('profile_overrides')
  if raw_overrides is None:
    scope_raw = entry.get('scope')
    scope = (
        parse_pattern_scope(str(scope_raw))
        if scope_raw is not None
        else default_scope
    )
    profiles = _parse_optional_profiles(entry.get('profiles'), default_profiles)
    return (
        models.CompiledPatternRule(
            rule=rule_name,
            regex=compiled_regex,
            message=base_message,
            fix=base_fix,
            severity=base_severity,
            non_overridable=base_non_overridable,
            scope=scope,
            profiles=profiles,
        ),
    )

  if not isinstance(raw_overrides, Mapping) or not raw_overrides:
    raise ValueError(
        f'Pattern rule {rule_name!r} has invalid profile_overrides; '
        'expected a non-empty mapping.'
    )

  parent_scope = (
      parse_pattern_scope(str(entry['scope']))
      if 'scope' in entry
      else default_scope
  )
  expanded: list[models.CompiledPatternRule] = []
  overridden_profiles: set[models.ProfileName] = set()
  for profile_key, override_raw in raw_overrides.items():
    profile_name = validate_profile(str(profile_key))
    if not isinstance(override_raw, Mapping):
      raise ValueError(
          f'Pattern rule {rule_name!r} override for {profile_name!r} '
          'must be a mapping.'
      )
    override_scope = (
        parse_pattern_scope(str(override_raw['scope']))
        if 'scope' in override_raw
        else parent_scope
    )
    overridden_profiles.add(profile_name)
    expanded.append(
        models.CompiledPatternRule(
            rule=rule_name,
            regex=compiled_regex,
            message=str(override_raw.get('message', base_message)),
            fix=str(override_raw.get('fix', base_fix)),
            severity=normalize_severity(
                str(override_raw.get('severity', base_severity))
            ),
            non_overridable=_as_bool(
                override_raw.get('non_overridable'), base_non_overridable
            ),
            scope=override_scope,
            profiles=frozenset({profile_name}),
        )
    )

  parent_profiles = _parse_optional_profiles(entry.get('profiles'), None)
  if parent_profiles:
    remaining = parent_profiles - overridden_profiles
    if remaining:
      expanded.append(
          models.CompiledPatternRule(
              rule=rule_name,
              regex=compiled_regex,
              message=base_message,
              fix=base_fix,
              severity=base_severity,
              non_overridable=base_non_overridable,
              scope=parent_scope,
              profiles=remaining,
          )
      )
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
    if isinstance(raw_entry, str):
      if not raw_entry:
        continue
      rules.append(
          models.CompiledBacktickRule(
              regex=_compile_regex(raw_entry),
              message=_DEFAULT_BACKTICK_MSG,
              fix=_DEFAULT_BACKTICK_FIX,
              severity='warning',
              non_overridable=False,
              profiles=None,
          )
      )
    elif isinstance(raw_entry, Mapping):
      pattern = raw_entry.get('pattern')
      if not isinstance(pattern, str) or not pattern:
        continue
      re_flags = (
          re.IGNORECASE if _as_bool(raw_entry.get('ignorecase'), False) else 0
      )
      rules.append(
          models.CompiledBacktickRule(
              regex=_compile_regex(pattern, re_flags),
              message=str(raw_entry.get('message', _DEFAULT_BACKTICK_MSG)),
              fix=str(raw_entry.get('fix', _DEFAULT_BACKTICK_FIX)),
              severity=normalize_severity(
                  str(raw_entry.get('severity', 'warning'))
              ),
              non_overridable=_as_bool(raw_entry.get('non_overridable'), False),
              profiles=_parse_optional_profiles(
                  raw_entry.get('profiles'), None
              ),
          )
      )
  return tuple(rules)


def _parse_shortlink_config(
    merged: models.JsonObject,
) -> models.ShortlinkCollisionConfig | None:
  """Compiles shortlink collision prefixes and profile settings, or None."""
  raw_prefixes = _as_sequence(merged.get('shortlink_collision_prefixes'))
  cleaned = _dedupe_strings(
      stripped
      for raw_prefix in raw_prefixes
      if (stripped := str(raw_prefix).strip().rstrip('/'))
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
  profiles = frozenset(validate_profile(str(item)) for item in raw_profiles)
  severity = normalize_severity(
      str(merged.get('shortlink_collision_severity', 'error'))
  )
  non_overridable = _as_bool(
      merged.get('shortlink_collision_non_overridable'), False
  )
  return models.ShortlinkCollisionConfig(
      regex=compiled_regex,
      profiles=profiles,
      severity=severity,
      non_overridable=non_overridable,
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

  profiles: dict[models.ProfileName, models.ProfileConfig] = {}
  for profile_name in ('human-doc', 'cl-desc', 'bug'):
    validated = validate_profile(profile_name)
    profiles[validated] = _parse_profile_config(
        merged, _as_mapping(raw_profiles.get(validated))
    )

  safety_patterns = _parse_pattern_rules(
      merged.get('safety_patterns'),
      default_rule='safety-pattern',
      default_scope=models.PatternScope.RAW,
      default_profiles=None,
  )
  dismissive_triage_patterns = _parse_pattern_rules(
      merged.get('dismissive_triage_patterns'),
      default_rule='dismissive-triage',
      default_scope=models.PatternScope.ABOVE_DETAILS_PROSE,
      default_profiles=frozenset({'bug'}),
  )
  backticked_prose_patterns = _parse_backtick_rules(
      merged.get('backticked_prose_patterns')
  )
  shortlink_collisions = _parse_shortlink_config(merged)
  footer_ignore_prefixes = _dedupe_strings(
      _as_sequence(merged.get('footer_ignore_prefixes'))
  )
  required_final_footer_tags = _dedupe_strings(
      _as_sequence(merged.get('required_final_footer_tags'))
  )

  return models.CompiledConfig(
      version=str(merged.get('version', models.SCHEMA_VERSION)),
      profiles=types.MappingProxyType(profiles),
      safety_patterns=safety_patterns,
      dismissive_triage_patterns=dismissive_triage_patterns,
      backticked_prose_patterns=backticked_prose_patterns,
      shortlink_collisions=shortlink_collisions,
      footer_ignore_prefixes=footer_ignore_prefixes,
      required_final_footer_tags=required_final_footer_tags,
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


def load_config_resolved(
    base_dir: str,
    resolved_overlay: str | None,
) -> models.CompiledConfig:
  """Loads and caches a `CompiledConfig` for resolved base and overlay paths.

  Args:
    base_dir: Directory containing `profiles.json`.
    resolved_overlay: Real path to an overlay directory, or None when running
      without an overlay.

  Returns:
    Cached or freshly compiled `CompiledConfig`.
  """
  profiles_path = os.path.join(base_dir, 'profiles.json')
  profiles_stamp = _stat_stamp(profiles_path)
  overlay_path = (
      os.path.join(resolved_overlay, 'overlay.json')
      if resolved_overlay is not None
      else None
  )
  overlay_stamp = (
      _stat_stamp(overlay_path) if overlay_path is not None else None
  )
  cache_key: _CacheKey = (
      base_dir,
      resolved_overlay,
      profiles_stamp,
      overlay_stamp,
  )
  cached = _CONFIG_CACHE.get(cache_key)
  if cached is not None:
    return cached

  base_data = _load_json_dict(profiles_path)
  overlay_data = (
      _load_json_dict(overlay_path)
      if overlay_path is not None and overlay_stamp is not None
      else None
  )
  compiled = parse_config(
      base_data,
      overlay_data,
      base_dir=base_dir,
      overlay_dir=resolved_overlay,
  )
  if len(_CONFIG_CACHE) >= _MAX_CACHE_ENTRIES:
    _CONFIG_CACHE.clear()
  _CONFIG_CACHE[cache_key] = compiled
  return compiled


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
  return load_config_resolved(resolved_base, resolved_overlay)
