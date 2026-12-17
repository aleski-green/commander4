#!/usr/bin/env python3
"""Run deterministic tests without calling a model."""
from pathlib import Path
import os
import shutil
import subprocess

root = Path(__file__).resolve().parent.parent
build = root / '.build/tests'
build.mkdir(parents=True, exist_ok=True)
env = dict(os.environ)
env.pop('GHC_ENVIRONMENT', None)
for tool in ['ghc', 'runghc', 'python3']:
    if not shutil.which(tool):
        raise SystemExit(f'Required executable not found: {tool}')
for name in ['Core', 'Payloads', 'Sessions', 'Schema']:
    subprocess.run(['runghc', '-i.', f'tests/{name}.hs'], cwd=root, env=env, check=True)
for name in ['Example', 'TypedOutputs']:
    target = build / name
    target.mkdir(exist_ok=True)
    subprocess.run(['ghc', '-i.', '-outputdir', str(target), f'examples/{name}.hs',
                    '-o', str(target / name)], cwd=root, env=env, check=True)
# Public constrained payloads must be impossible to forge or record-update.
invalid = {
    'RemovedCommand': 'wrong cfg = info cfg (\"critic\" :: String)',
    'Constructor': 'forged = Shortened "x" 1 999',
    'ScoreUpdate': 'forge :: Assessment -> Assessment\nforge x = x { totalScore = 0 }',
    'OutputUpdate': 'forge :: Output Assessment -> Output Assessment\nforge x = x { value = undefined }',
    'FormatUpdate': 'forge :: Formatted -> Formatted\nforge x = x { formatName = "" }',
    'WordLimitUpdate': 'forge :: Shortened -> Shortened\nforge x = x { wordLimit = 0 }',
    'CriterionUpdate': 'forge :: Criterion -> Criterion\nforge x = x { question = "" }',
    'SelectionUpdate': 'forge :: Selection -> Selection\nforge x = x { excerpts = [] }',
    'ResultType': 'wrong :: Config -> IO (Output Rubric)\nwrong cfg = run cfg answer "yes?"',
    'JeffResultType': 'wrong :: Config -> IO (Output Bool)\nwrong cfg = run cfg (jeffAs :: Command Integer) "extract"',
}
for name, code in invalid.items():
    source = build / ('Invalid' + name + '.hs')
    source.write_text('module Invalid' + name + ' where\nimport Commander4\n' + code + '\n')
    result = subprocess.run(['ghc', '-fno-code', '-i.', str(source)], cwd=root, env=env, capture_output=True, text=True)
    if result.returncode == 0:
        raise AssertionError('Invalid API use compiled: ' + name)
    if not any(marker.lower() in result.stderr.lower() for marker in ['not in scope', 'not a record selector', "Couldn't match", 'Illegal term-level use', 'non-bidirectional pattern synonym']):
        raise AssertionError(result.stderr)
    print('PASS: compiler rejects ' + name)
assert 'unsafePerformIO' not in (root / 'Commander4.hs').read_text()
print('All tests, type-safety checks and example builds passed. No model calls made.')
