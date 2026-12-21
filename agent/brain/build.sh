#!/bin/sh
set -eu
cd "$(dirname "$0")/../.."
ghc -O1 -threaded -iagent/brain -outputdir agent/brain/build/counter agent/brain/automatas/counter/auto-counter.code.hs -o agent/brain/bin/auto-counter
ghc -O1 -threaded -iagent/brain -outputdir agent/brain/build/stem agent/brain/brain.hs agent/brain/stem.hs -o agent/brain/bin/brain
ghc -O1 -threaded -iagent/brain -outputdir agent/brain/build/daily-counter agent/brain/automatas/daily-counter/auto-daily-counter.code.hs -o agent/brain/bin/auto-daily-counter
ghc -O1 -threaded -iagent/brain -outputdir agent/brain/build/unique-counter agent/brain/automatas/unique-counter/auto-unique-counter.code.hs -o agent/brain/bin/auto-unique-counter
