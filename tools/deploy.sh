#!/bin/sh
# Deploys billding-software to Fly.
#
# sbt builds everything here, from its own cache (sbt 2 keeps every task's output by content in
# ~/Library/Caches/sbt), and sbt-native-packager makes the image (`sbt release`: optimized bundles,
# host/Docker/publishLocal). Fly then gets only the image layers it doesn't have: the app jars
# that changed, a few MB. Fly's own builders hang on this build, so nothing is built there.
#
#   tools/deploy.sh
set -eu
cd "$(git rev-parse --show-toplevel)"
if [ -n "$(git status --porcelain)" ]; then
  echo "Commit first: the image is tagged with the commit it was built from." >&2
  exit 1
fi
sha=$(git rev-parse HEAD)
sbt -batch release
fly deploy --image "billding-software:$sha" --local-only --ha=false
