#!/bin/sh
# Deploys billding-software to Fly, building the app here instead of on Fly.
#
# Fly's remote builders hang in the heavy Scala.js and Tailwind steps (December 2026), so this
# builds the image's builder stage with local Docker (the app is JVM bytecode and JavaScript, the
# same on any CPU), and sends Fly only the small runtime image to build around it.
#
#   tools/deploy.sh
set -eu
cd "$(git rev-parse --show-toplevel)"
sha=$(git rev-parse HEAD)
ctx=$(mktemp -d)
trap 'rm -rf "$ctx"' EXIT

echo "==> Building the app locally ($sha)"
docker build --target builder --build-arg GIT_SHA="$sha" -t billding-stage .
cid=$(docker create billding-stage)
docker cp -q "$cid:/stage" "$ctx/stage"
docker rm "$cid" >/dev/null

echo "==> Deploying the runtime image"
sed -n '/^# ---- Runtime ----/,$p' Dockerfile | sed 's#COPY --from=builder /stage /app#COPY stage /app#' > "$ctx/Dockerfile"
cp fly.toml "$ctx/"
(cd "$ctx" && fly deploy --ha=false --build-arg GIT_SHA="$sha")
