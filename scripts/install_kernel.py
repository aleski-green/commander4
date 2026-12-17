#!/usr/bin/env python3
"""Register Commander4 using an existing, working IHaskell installation."""
import argparse
import json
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
    # Aeson's package DB comes from the local Cabal environment; retain the
    # base kernel's IHaskell environment and expose only the needed library.
    environments = list(root.glob('.ghc.environment.*'))
    if not environments:
        parser.error('Install dependencies first: see README.md (cabal install --lib ... --package-env .).')
    dbs = [line.split(' ', 1)[1] for line in environments[0].read_text().splitlines()
           if line.startswith('package-db ')]
    package_flags = ''.join(':set -package-db ' + json.dumps(str((root / db).resolve())) + '\n' for db in dbs)
    package_flags += ':set -package aeson\n'
    startup.write_text(package_flags + ':set -odir .build/notebook -hidir .build/notebook\n'
                       ':load Commander4.hs support/Commander4Notebook.hs\n'
                       'import Commander4Notebook\n'
                       'cfg <- enableNotebookOutput\n'
                       ':set -XMultilineStrings\n')
    argv = []
    original = iter(base.argv)
    for arg in original:
        if arg == '--conf':
            next(original, None)
        elif not arg.startswith('--conf='):
            argv.append(arg)
    env = dict(base.env)
    env.update(COMMANDER4_PROMPTS=str(root / 'prompts.toml'),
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
