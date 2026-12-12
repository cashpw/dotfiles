"""Executable architectural guardrails for the `lint_prose` package."""

import ast
from collections.abc import Iterator, Mapping, Sequence
import json
import os
import shutil
import subprocess
import textwrap
import types
import unittest

MODULE_LAYERS: Mapping[str, int] = types.MappingProxyType({
    'models': 0,
    'config': 1,
    'mask_blocks': 2,
    'mask_inline': 2,
    'mask_org': 2,
    'prose_ir': 3,
    'rules_patterns': 4,
    'rules_prose': 4,
    'rules_structure': 4,
    'rules_acronyms': 4,
    'rules_cl': 4,
    'vale': 5,
    'harper': 5,
    'engine': 6,
    'lint_prose': 6,
})

_ALLOWED_SAME_LAYER_EDGES: frozenset[tuple[str, str]] = frozenset({
    ('mask_inline', 'mask_blocks'),
    ('mask_org', 'mask_blocks'),
    ('mask_org', 'mask_inline'),
    ('lint_prose', 'engine'),
})

_NON_PROD_FILES: frozenset[str] = frozenset({
    '__init__.py',
    'blaze_main.py',
    'core_test_main.py',
    'test_support.py',
})

_PURE_CORE_MODULES: frozenset[str] = frozenset({
    'models',
    'mask_blocks',
    'mask_inline',
    'mask_org',
    'prose_ir',
    'rules_patterns',
    'rules_prose',
    'rules_structure',
    'rules_acronyms',
    'rules_cl',
})

_NO_MASK_ORG_MODULES: frozenset[str] = frozenset({
    'prose_ir',
    'rules_patterns',
    'rules_prose',
    'rules_structure',
    'rules_acronyms',
    'rules_cl',
})

_FORBIDDEN_IO_MODULES: frozenset[str] = frozenset({
    'os',
    'subprocess',
    'tempfile',
    'shutil',
    'pathlib',
})

_SAFETY_ONLY_FORBIDDEN_MODULES: frozenset[str] = frozenset({
    'mask_org',
    'prose_ir',
    'vale',
    'harper',
    'subprocess',
    'tempfile',
    'shutil',
    'argparse',
    'rules_prose',
    'rules_structure',
    'rules_acronyms',
    'rules_cl',
})

_SKIPPED_HYGIENE_TESTS: frozenset[str] = frozenset({
    'architecture_test.py',
    'work_overlay_live_smoke_test.py',
    'work_overlay_test.py',
})

_CHDIR_ALLOWLIST: Mapping[str, frozenset[str]] = types.MappingProxyType({
    'config_test.py': frozenset({
        'test_load_glossary_terms_treats_bare_cwd_dirname_as_inline_term',
    }),
})

_UNGUARDED_LINT_CALL_ALLOWLIST: Mapping[str, frozenset[str]] = (
    types.MappingProxyType({})
)


def _package_dir() -> str:
  return os.path.dirname(os.path.abspath(__file__))


def _parse_file(path: str) -> ast.Module:
  with open(path, encoding='utf-8') as file_obj:
    return ast.parse(file_obj.read(), filename=path)


def _is_sys_executable(node: ast.AST) -> bool:
  return (
      isinstance(node, ast.Attribute)
      and node.attr == 'executable'
      and isinstance(node.value, ast.Name)
      and node.value.id == 'sys'
  )


def _has_shebang_literal(node: ast.AST) -> bool:
  return any(
      isinstance(sub, ast.Constant)
      and isinstance(sub.value, str)
      and '#!' in sub.value
      for sub in ast.walk(node)
  )


def _is_chdir_call(node: ast.Call) -> bool:
  if isinstance(node.func, ast.Name) and node.func.id == 'chdir':
    return True
  return (
      isinstance(node.func, ast.Attribute)
      and node.func.attr == 'chdir'
      and isinstance(node.func.value, ast.Name)
      and node.func.value.id == 'os'
  )


def _is_direct_lint_entrypoint(node: ast.Call) -> bool:
  if isinstance(node.func, ast.Name) and node.func.id in (
      'lint_text',
      'lint_files',
  ):
    return True
  return (
      isinstance(node.func, ast.Attribute)
      and node.func.attr in ('lint_text', 'lint_files')
      and isinstance(node.func.value, ast.Name)
      and node.func.value.id in ('lint_prose', 'engine')
  )


def _is_shebang_builder(node: ast.AST) -> bool:
  if isinstance(node, (ast.JoinedStr, ast.BinOp)):
    return True
  return (
      isinstance(node, ast.Call)
      and isinstance(node.func, ast.Attribute)
      and node.func.attr == 'format'
  )


def _has_effective_guard_kwarg(keywords: Sequence[ast.keyword]) -> bool:
  """Returns whether `config=` or `overlay_dir=` pins a non-host config.

  `config=None`, `overlay_dir=None`, and `overlay_dir=''` all fall through to
  host overlay auto-discovery, so they do not count as guards.

  Args:
    keywords: Keyword arguments of a `lint_text` or `lint_files` call.

  Returns:
    True when at least one guard keyword has a value other than None or `''`.
  """
  for keyword in keywords:
    if keyword.arg not in ('config', 'overlay_dir'):
      continue
    value = keyword.value
    if isinstance(value, ast.Constant) and (
        value.value is None or value.value == ''
    ):
      continue
    return True
  return False


def _clears_guard_kwarg(keywords: Sequence[ast.keyword]) -> bool:
  """Returns whether `config=` or `overlay_dir=` is reset to None or `''`."""
  return any(
      keyword.arg in ('config', 'overlay_dir')
      and isinstance(keyword.value, ast.Constant)
      and (keyword.value.value is None or keyword.value.value == '')
      for keyword in keywords
  )


def _is_lint_options_ctor(func: ast.expr) -> bool:
  return (isinstance(func, ast.Name) and func.id == 'LintOptions') or (
      isinstance(func, ast.Attribute) and func.attr == 'LintOptions'
  )


def _is_replace_call(func: ast.expr) -> bool:
  return (isinstance(func, ast.Name) and func.id == 'replace') or (
      isinstance(func, ast.Attribute) and func.attr == 'replace'
  )


def _is_guarded_lint_options_expr(
    node: ast.expr, guarded_vars: frozenset[str]
) -> bool:
  """Returns whether `node` is a `LintOptions` that pins a non-host config.

  Args:
    node: Expression passed as `options=` or bound to a local variable.
    guarded_vars: Local names already proven to hold guarded `LintOptions`.

  Returns:
    True for a `LintOptions(...)` call with an effective guard keyword, a
    guarded variable, or a `replace(guarded, ...)` call that either sets an
    effective guard or leaves both guard fields untouched.
  """
  if isinstance(node, ast.Name):
    return node.id in guarded_vars
  if not isinstance(node, ast.Call):
    return False
  if _is_lint_options_ctor(node.func):
    return _has_effective_guard_kwarg(node.keywords)
  if not _is_replace_call(node.func) or not node.args:
    return False
  if _has_effective_guard_kwarg(node.keywords):
    return True
  if _clears_guard_kwarg(node.keywords):
    return False
  return _is_guarded_lint_options_expr(node.args[0], guarded_vars)


def _iter_local_scope(node: ast.AST) -> Iterator[ast.AST]:
  """Yields descendants of `node` without entering nested scopes."""
  for child in ast.iter_child_nodes(node):
    if isinstance(
        child,
        (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef, ast.Lambda),
    ):
      continue
    yield child
    yield from _iter_local_scope(child)


def _iter_target_names(target: ast.expr) -> Iterator[str]:
  if isinstance(target, ast.Name):
    yield target.id
  elif isinstance(target, (ast.Tuple, ast.List)):
    for element in target.elts:
      yield from _iter_target_names(element)
  elif isinstance(target, ast.Starred):
    yield from _iter_target_names(target.value)


def _collect_local_bindings(
    func_node: ast.FunctionDef | ast.AsyncFunctionDef,
) -> Mapping[str, Sequence[ast.expr | None]]:
  """Maps each local name to its bound values (None when not analyzable)."""
  bindings: dict[str, list[ast.expr | None]] = {}

  def bind(target: ast.expr, value: ast.expr | None) -> None:
    if isinstance(target, ast.Name):
      bindings.setdefault(target.id, []).append(value)
      return
    for name in _iter_target_names(target):
      bindings.setdefault(name, []).append(None)

  for sub in _iter_local_scope(func_node):
    if isinstance(sub, ast.Assign):
      for target in sub.targets:
        bind(target, sub.value)
    elif isinstance(sub, ast.AnnAssign) and sub.value is not None:
      bind(sub.target, sub.value)
    elif isinstance(sub, ast.NamedExpr):
      bind(sub.target, sub.value)
    elif isinstance(sub, ast.AugAssign):
      bind(sub.target, None)
    elif isinstance(sub, (ast.For, ast.AsyncFor, ast.comprehension)):
      bind(sub.target, None)
    elif isinstance(sub, ast.withitem) and sub.optional_vars is not None:
      bind(sub.optional_vars, None)
  return bindings


def _collect_guarded_option_vars(
    func_node: ast.FunctionDef | ast.AsyncFunctionDef,
) -> frozenset[str]:
  """Collects local names whose every binding is a guarded `LintOptions`.

  Nested functions and classes are skipped because they get their own scope
  pass. A name loses its guard when any binding in the scope is unguarded, so
  reusing a guarded name for `LintOptions()` cannot borrow the earlier guard.

  Args:
    func_node: Function whose own scope is analyzed.

  Returns:
    Names that are bound only to guarded `LintOptions` values and trace back
    to at least one guarded constructor or `replace` call.
  """
  bindings = _collect_local_bindings(func_node)

  # Greatest fixed point: drop names with any unguarded binding.
  all_guarded = set(bindings)
  changed = True
  while changed:
    changed = False
    frozen = frozenset(all_guarded)
    for name in sorted(all_guarded):
      if not all(
          value is not None and _is_guarded_lint_options_expr(value, frozen)
          for value in bindings[name]
      ):
        all_guarded.discard(name)
        changed = True

  # Least fixed point: require a real guarded source so that alias cycles
  # such as `a = b; b = a` never count as guarded.
  grounded: set[str] = set()
  changed = True
  while changed:
    changed = False
    frozen = frozenset(grounded)
    for name in sorted(all_guarded - grounded):
      if any(
          value is not None and _is_guarded_lint_options_expr(value, frozen)
          for value in bindings[name]
      ):
        grounded.add(name)
        changed = True
  return frozenset(grounded)


def _collect_hygiene_violations(
    filename: str,
    node: ast.AST,
    enclosing_func: str,
    violations: list[str],
    guarded_vars: frozenset[str] = frozenset(),
) -> None:
  if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef)):
    enclosing_func = node.name
    guarded_vars = _collect_guarded_option_vars(node)
  elif isinstance(node, ast.expr) and _is_shebang_builder(node):
    if _has_shebang_literal(node) and any(
        _is_sys_executable(sub) for sub in ast.walk(node)
    ):
      violations.append(
          f'{filename}:{node.lineno} builds a sys.executable shebang'
      )
  if isinstance(node, ast.Call):
    if _is_chdir_call(node):
      allowed = _CHDIR_ALLOWLIST.get(filename, frozenset())
      if enclosing_func not in allowed:
        violations.append(
            f'{filename}:{node.lineno} ({enclosing_func}) calls '
            'os.chdir outside allowlist'
        )
    if _is_direct_lint_entrypoint(node):
      kw_map = {kw.arg: kw.value for kw in node.keywords if kw.arg is not None}
      has_guard = _has_effective_guard_kwarg(node.keywords) or (
          'options' in kw_map
          and _is_guarded_lint_options_expr(kw_map['options'], guarded_vars)
      )
      if not has_guard:
        allowed = _UNGUARDED_LINT_CALL_ALLOWLIST.get(filename, frozenset())
        if enclosing_func not in allowed:
          violations.append(
              f'{filename}:{node.lineno} ({enclosing_func}) calls '
              'lint_text/lint_files without config= or overlay_dir='
          )
  for child in ast.iter_child_nodes(node):
    _collect_hygiene_violations(
        filename, child, enclosing_func, violations, guarded_vars
    )


class ArchitectureGuardrailsTest(unittest.TestCase):

  def test_production_modules_obey_layer_dag_and_are_registered(self):
    pkg_dir = _package_dir()
    prod_modules = {
        name[:-3]
        for name in os.listdir(pkg_dir)
        if name.endswith('.py')
        and not name.endswith('_test.py')
        and name not in _NON_PROD_FILES
    }
    self.assertEqual(
        prod_modules,
        set(MODULE_LAYERS),
        msg='Every production module must be registered in MODULE_LAYERS',
    )

    violations: list[str] = []
    for mod_name in sorted(MODULE_LAYERS):
      tree = _parse_file(os.path.join(pkg_dir, f'{mod_name}.py'))
      for node in ast.walk(tree):
        if not isinstance(node, ast.ImportFrom) or node.level <= 0:
          continue
        targets = (
            [node.module.split('.')[0]]
            if node.module
            else [alias.name for alias in node.names if alias.name != '*']
        )
        for target in targets:
          if target not in MODULE_LAYERS:
            violations.append(
                f'{mod_name}.py:{node.lineno} imports unregistered {target!r}'
            )
            continue
          src_layer = MODULE_LAYERS[mod_name]
          dst_layer = MODULE_LAYERS[target]
          if dst_layer < src_layer:
            continue
          if (
              dst_layer == src_layer
              and (mod_name, target) in _ALLOWED_SAME_LAYER_EDGES
          ):
            continue
          violations.append(
              f'{mod_name}.py:{node.lineno} (L{src_layer}) -> '
              f'{target} (L{dst_layer}) violates layer DAG'
          )
    self.assertEqual(violations, [], msg='\n'.join(violations))

  def test_pure_core_modules_have_no_io_imports_or_open_calls(self):
    pkg_dir = _package_dir()
    violations: list[str] = []
    for mod_name in sorted(_PURE_CORE_MODULES):
      tree = _parse_file(os.path.join(pkg_dir, f'{mod_name}.py'))
      for node in ast.walk(tree):
        if isinstance(node, ast.Import):
          for alias in node.names:
            root = alias.name.split('.')[0]
            if root in _FORBIDDEN_IO_MODULES:
              violations.append(
                  f'{mod_name}.py:{node.lineno} imports forbidden {root!r}'
              )
        elif (
            isinstance(node, ast.ImportFrom) and node.level == 0 and node.module
        ):
          root = node.module.split('.')[0]
          if root in _FORBIDDEN_IO_MODULES:
            violations.append(
                f'{mod_name}.py:{node.lineno} imports forbidden {root!r}'
            )
        elif isinstance(node, ast.Call):
          if isinstance(node.func, ast.Name) and node.func.id == 'open':
            violations.append(f'{mod_name}.py:{node.lineno} calls open()')
          elif (
              isinstance(node.func, ast.Attribute)
              and node.func.attr == 'open'
              and isinstance(node.func.value, ast.Name)
              and node.func.value.id == 'builtins'
          ):
            violations.append(
                f'{mod_name}.py:{node.lineno} calls builtins.open()'
            )
    self.assertEqual(violations, [], msg='\n'.join(violations))

  def _run_import_probe(self, lint_call_source: str) -> list[str]:
    """Runs a `python3 -S -B` probe and returns loaded module names."""
    python3 = shutil.which('python3')
    if not python3:
      self.skipTest('python3 not found on PATH')
    version_proc = subprocess.run(
        [python3, '-S', '-'],
        input=(
            'import sys\n'
            'print(sys.version_info.major, sys.version_info.minor)\n'
        ),
        capture_output=True,
        text=True,
        check=False,
    )
    parts = version_proc.stdout.strip().split()
    if version_proc.returncode != 0 or len(parts) != 2:
      self.skipTest(
          f'Unable to inspect host python3 version: {version_proc.stderr}'
      )
    version = (int(parts[0]), int(parts[1]))
    if version < (3, 10):
      self.skipTest(
          f'Host python3 {version[0]}.{version[1]} is older than 3.10'
      )

    pkg_dir = _package_dir()
    parent_dir = os.path.dirname(pkg_dir)
    pkg_name = os.path.basename(pkg_dir)
    probe = (
        f'from {pkg_name} import config, lint_prose\n'
        'import json, os, sys\n'
        'base_dir = config.resolve_base_dir()\n'
        "with open(os.path.join(base_dir, 'profiles.json'), encoding='utf-8')"
        ' as f:\n'
        '  raw = json.load(f)\n'
        'compiled = config.parse_config(\n'
        '    raw, overlay_data=None, base_dir=base_dir, overlay_dir=None\n'
        ')\n'
        f'{lint_call_source}\n'
        'print(json.dumps(sorted(sys.modules)))\n'
    )
    env = {'PYTHONPATH': parent_dir}
    if 'PATH' in os.environ:
      env['PATH'] = os.environ['PATH']
    proc = subprocess.run(
        [python3, '-S', '-B', '-'],
        input=probe,
        capture_output=True,
        text=True,
        env=env,
        check=False,
    )
    self.assertEqual(proc.returncode, 0, msg=proc.stderr)
    return json.loads(proc.stdout)

  def test_safety_only_markdown_defers_optional_modules(self):
    loaded_modules = self._run_import_probe(
        "res = lint_prose.lint_text('Clean prose.\\n', safety_only=True,"
        ' config=compiled, use_user_glossary=False)\n'
        'if not res.ok:\n'
        "  raise SystemExit('Unexpected safety_only failure')"
    )
    leaked_set: set[str] = set()
    for mod in loaded_modules:
      for forbidden in _SAFETY_ONLY_FORBIDDEN_MODULES:
        if mod == forbidden or mod.endswith(f'.{forbidden}'):
          leaked_set.add(mod)
    leaked = sorted(leaked_set)
    self.assertEqual(
        leaked,
        [],
        msg=f'Deferred modules loaded on --safety-only: {leaked}',
    )

  def test_effective_guard_kwarg_rejects_host_fallthrough_values(self):
    cases = {
        "lint_text('x', config=cfg)": True,
        "lint_text('x', overlay_dir=tmp_dir)": True,
        "lint_text('x', overlay_dir='/empty')": True,
        "lint_text('x', config=None)": False,
        "lint_text('x', overlay_dir=None)": False,
        "lint_text('x', overlay_dir='')": False,
        "lint_text('x', config=None, overlay_dir='')": False,
        "lint_text('x', profile='bug')": False,
    }
    for source, want in cases.items():
      with self.subTest(source=source):
        call = ast.parse(source, mode='eval').body
        if not isinstance(call, ast.Call):
          self.fail(f'Expected a call expression: {source}')
        self.assertEqual(_has_effective_guard_kwarg(call.keywords), want)

  def test_guarded_options_expr_rejects_replace_clearing_guards(self):
    guarded_vars = frozenset({'opts'})
    cases = {
        'LintOptions(config=cfg)': True,
        'LintOptions(config=None)': False,
        "LintOptions(overlay_dir='')": False,
        "dataclasses.replace(opts, profile='bug')": True,
        'dataclasses.replace(opts, config=None)': False,
        'dataclasses.replace(opts, overlay_dir=None)': False,
        "dataclasses.replace(opts, overlay_dir='')": False,
        'dataclasses.replace(opts, config=None, overlay_dir=tmp_dir)': True,
        "replace(opts, config=None, overlay_dir='')": False,
        'dataclasses.replace(unknown, config=cfg)': True,
        "dataclasses.replace(unknown, profile='bug')": False,
    }
    for source, want in cases.items():
      with self.subTest(source=source):
        expr = ast.parse(source, mode='eval').body
        self.assertEqual(
            _is_guarded_lint_options_expr(expr, guarded_vars), want
        )

  def test_guarded_option_vars_reject_reuse_and_nested_scopes(self):
    source = textwrap.dedent("""\
        def probe():
          kept = LintOptions(config=cfg)
          kept = dataclasses.replace(kept, profile='bug')
          reused = LintOptions(config=cfg)
          reused = LintOptions()
          cycle_a = cycle_b
          cycle_b = cycle_a
          unpacked, other = LintOptions(config=cfg), None

          def nested():
            inner = LintOptions(config=cfg)
            return inner

          class Holder:
            attr = LintOptions(config=cfg)

          return nested, Holder
        """)
    func = ast.parse(source).body[0]
    if not isinstance(func, ast.FunctionDef):
      self.fail('Expected a function definition')
    self.assertEqual(_collect_guarded_option_vars(func), frozenset({'kept'}))

  def test_markdown_rules_and_prose_ir_never_import_mask_org(self):
    pkg_dir = _package_dir()
    violations: list[str] = []
    for mod_name in sorted(_NO_MASK_ORG_MODULES):
      tree = _parse_file(os.path.join(pkg_dir, f'{mod_name}.py'))
      for node in ast.walk(tree):
        if not isinstance(node, ast.ImportFrom) or node.level <= 0:
          continue
        targets = (
            [node.module.split('.')[0]]
            if node.module
            else [alias.name for alias in node.names if alias.name != '*']
        )
        if 'mask_org' in targets:
          violations.append(
              f'{mod_name}.py:{node.lineno} imports mask_org (breaks Markdown '
              'SrcFS cold-start isolation)'
          )
    self.assertEqual(violations, [], msg='\n'.join(violations))

    loaded_modules = self._run_import_probe(
        "res = lint_prose.lint_text('# Title\\n\\nClean prose.\\n', "
        'use_vale=False, use_harper=False, include_stats=True, '
        'config=compiled, use_user_glossary=False)\n'
        'if not res.ok:\n'
        "  raise SystemExit('Unexpected Markdown structural failure')"
    )
    leaked_org = [
        mod
        for mod in loaded_modules
        if mod == 'mask_org' or mod.endswith('.mask_org')
    ]
    self.assertEqual(
        leaked_org,
        [],
        msg=f'mask_org loaded during Markdown structural run: {leaked_org}',
    )

  def test_synced_tests_obey_forge_and_hermeticity_hygiene(self):
    pkg_dir = _package_dir()
    test_files = sorted(
        name
        for name in os.listdir(pkg_dir)
        if name.endswith('_test.py') and name not in _SKIPPED_HYGIENE_TESTS
    )
    self.assertTrue(test_files, msg='Expected synced *_test.py suites')

    violations: list[str] = []
    for filename in test_files:
      tree = _parse_file(os.path.join(pkg_dir, filename))
      _collect_hygiene_violations(filename, tree, '<module>', violations)

    self.assertEqual(violations, [], msg='\n'.join(violations))


if __name__ == '__main__':
  unittest.main()
