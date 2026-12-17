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
for name in ['Core', 'Payloads', 'Sessions']:
    subprocess.run(['runghc', '-i.', f'tests/{name}.hs'], cwd=root, env=env, check=True)
for name in ['Example', 'TypedOutputs']:
    target = build / name
    target.mkdir(exist_ok=True)
    subprocess.run(['ghc', '-i.', '-outputdir', str(target), f'examples/{name}.hs',
                    '-o', str(target / name)], cwd=root, env=env, check=True)
print('All tests and example builds passed. No model calls made.')
