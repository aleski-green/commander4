#!/bin/sh
set -eu
cd "$(dirname "$0")/../.."

# Reuse installed GHC/Cabal shared libraries instead of embedding them per binary.
# Publish only after stripping and (on macOS) renewing the ad-hoc signature.
finish_binary() {
  case "$(uname -s)" in
    Darwin)
      strip -S -x "$1.next"
      codesign --force --sign - "$1.next"
      ;;
    *) strip --strip-unneeded "$1.next" ;;
  esac
  mv "$1.next" "$1"
}

for name in counter daily-counter unique-counter; do
  folder="agent/brain/automatas/$name"
  binary="$folder/compiled/auto-$name"
  mkdir -p "$folder/compiled"
  ghc -O1 -dynamic -threaded -iagent/brain -iagent/brain/shared -iagent/brain/services -iagent/demo -outputdir "$folder/compiled/build" \
    "$folder/$name.auto.hs" "$folder/$name.state.hs" \
    "$folder/effectors/$name.bot.hs" "$folder/effectors/$name.call.hs" \
    "$folder"/extractors/*.ext.hs "$folder"/utils/*.hs -o "$binary.next"
  finish_binary "$binary"
done
mkdir -p agent/brain/compiled
ghc -O1 -dynamic -threaded -iagent/brain -iagent/brain/shared -iagent/brain/services -iagent/demo -outputdir agent/brain/compiled/build \
  agent/brain/brain.hs agent/brain/stem.hs -o agent/brain/compiled/brain.next
finish_binary agent/brain/compiled/brain
