#!/bin/sh
set -eu
cd "$(dirname "$0")/../.."
for name in counter daily-counter unique-counter; do
  folder="agent/brain/automatas/$name"
  mkdir -p "$folder/compiled"
  ghc -O1 -threaded -iagent/brain -outputdir "$folder/compiled/build" \
    "$folder/$name.auto.hs" \
    "$folder/effectors/$name.bot.hs" "$folder/effectors/$name.call.hs" \
    "$folder"/extractors/*.ext.hs "$folder"/utils/*.hs -o "$folder/compiled/auto-$name"
done
mkdir -p agent/brain/compiled
ghc -O1 -threaded -iagent/brain -outputdir agent/brain/compiled/build agent/brain/brain.hs agent/brain/stem.hs -o agent/brain/compiled/brain
