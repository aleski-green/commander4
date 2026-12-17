#!/usr/bin/env python3
"""Register Commander4 using an existing, working IHaskell installation."""
import argparse
import json
import os
import re
import subprocess
from pathlib import Path
from jupyter_client.kernelspec import KernelSpecManager


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--base-kernel', default='haskell')
    parser.add_argument('--name', default='commander4-haskell')
    parser.add_argument('--prefix', help='Optional Jupyter installation prefix')
    args = parser.parse_args()
    root = Path(__file__).resolve().parent.parent
    manager = KernelSpecManager()
    base = manager.get_kernel_spec(args.base_kernel)
    if base.language.lower() != 'haskell':
        parser.error('The base kernel must be Haskell.')
    build = root / '.build'
    (build / 'notebook').mkdir(parents=True, exist_ok=True)
    (root / 'results').mkdir(exist_ok=True)
    startup = build / 'commander4-startup.hs'
    # Jupyter starts these root-level notebooks with the repository as cwd.
    # IHaskell cannot apply :set -package at runtime. Expose dependencies before
    # GHC starts, retaining the base kernel's own package IDs and package DBs.
    environments = list(root.glob('.ghc.environment.*'))
    if not environments:
        parser.error('Install dependencies first: see README.md (cabal install --lib ... --package-env .).')
    base_environment = base.env.get('GHC_ENVIRONMENT', os.environ.get('GHC_ENVIRONMENT'))
    sources = ([Path(base_environment)] if base_environment and Path(base_environment).is_file() else []) + environments[:1]
    databases, packages = [], []
    for source in sources:
        for line in source.read_text().splitlines():
            if line.startswith('package-db '):
                line = 'package-db ' + str((source.parent / line.split(' ', 1)[1]).resolve())
            target = packages if line.startswith('package-id ') else databases
            if line and not line.startswith('--') and line not in target:
                target.append(line)
    # A working kernel and this project can use different builds of the same
    # package. Expose only one per name; the project's direct versions win.
    database_args = [[]] + [['--package-db', line.split(' ', 1)[1]]
                            for line in databases if line.startswith('package-db ')]
    dump = '\n---\n'.join(subprocess.check_output(['ghc-pkg', 'dump', *args], text=True)
                            for args in database_args)
    package_names = {}
    for block in dump.split('---'):
        name = re.search(r'^name:\s*(\S+)', block, re.M)
        unit = re.search(r'^id:\s*(\S+)', block, re.M)
        if name and unit:
            package_names[unit.group(1)] = name.group(1)
    selected = {}
    for line in packages:
        unit = line.split(' ', 1)[1]
        if unit not in package_names:
            parser.error('Package is not available to this GHC: ' + unit)
        selected[package_names[unit]] = line
    environment = build / 'commander4.ghc.environment'
    environment.write_text('\n'.join(databases + list(selected.values())) + '\n')
    startup.write_text(':set -odir .build/notebook -hidir .build/notebook\n'
                       ':load Commander4.hs support/Commander4Notebook.hs\n'
                       'import Commander4Notebook\n'
                       'cfg <- enableNotebookOutput\n'
                       'let runcmd command input = run cfg command input\n'
                       ':set -XMultilineStrings\n')
    argv = []
    original = iter(base.argv)
    for arg in original:
        if arg == '--conf':
            next(original, None)
        elif not arg.startswith('--conf='):
            argv.append(arg)
    env = dict(base.env)
    env.update(GHC_ENVIRONMENT=str(environment),
               COMMANDER4_PROMPTS=str(root / 'prompts.toml'),
               COMMANDER4_SOURCE=str(root / 'Commander4.hs'))
    spec = {'argv': argv + ['--conf', str(startup)],
            'display_name': 'Haskell · Commander4', 'language': 'haskell',
            'env': env}
    source = build / 'kernel-spec'
    source.mkdir(exist_ok=True)
    (source / 'kernel.json').write_text(json.dumps(spec, indent=2) + '\n')
    destination = manager.install_kernel_spec(str(source), kernel_name=args.name,
                                             user=args.prefix is None, prefix=args.prefix)
    print(f'Installed {args.name}: {destination}')


if __name__ == '__main__':
    main()
