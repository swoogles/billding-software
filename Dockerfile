# syntax=docker/dockerfile:1
# The production image, built by Fly from the repo (fly.toml). The same image as `sbt release`:
# the host, with every app's optimized bundles, on a JRE with ffmpeg.

# ---- Build ----
FROM eclipse-temurin:21-jdk AS builder
ARG SBT_VERSION=2.1.2
RUN apt-get update && apt-get install -y --no-install-recommends curl ca-certificates \
 && curl -fsSL "https://github.com/sbt/sbt/releases/download/v${SBT_VERSION}/sbt-${SBT_VERSION}.tgz" | tar xz -C /usr/local \
 && ln -s /usr/local/sbt/bin/sbt /usr/local/bin/sbt \
 && rm -rf /var/lib/apt/lists/*
WORKDIR /app
# Fly's builder (Depot) has 3 GB in all. OpenSpaces' full optimize peaks near 2.3 GB, so the heap
# is just that and the links run one at a time, unparallelized (see the build step). Asking for
# 3 GB left the JVM swapping, which looked like a hang.
ENV SBT_OPTS="-Xmx2200m -XX:+UseG1GC -Xss4m -Dsbt.log.noformat=true -Dsbt.supershell=false" \
    SCALAJS_LOW_MEMORY=true \
    FLY_IMAGE_BUILD=true

# Dependencies in their own step, so a source-only change starts from them.
COPY build.sbt ./
COPY project/build.properties project/plugins.sbt project/*.scala project/
RUN --mount=type=cache,target=/root/.cache/coursier \
    --mount=type=cache,target=/root/.cache/sbt \
    --mount=type=cache,target=/root/.sbt \
    sbt --server -batch update

COPY . .
# `--server`: one foreground JVM that exits with the step, not sbt 2's thin client. FLY_IMAGE_BUILD
# makes it the optimized bundles, one full optimize at a time (project/HostImage.scala).
# Our own jars (com.billding.*, ~16 MB) go in /stage-app, apart from the ~150 MB of third-party
# ones, so the runtime image keeps those in a layer that a deploy neither rebuilds nor pushes.
RUN --mount=type=cache,target=/root/.cache/coursier \
    --mount=type=cache,target=/root/.cache/sbt \
    --mount=type=cache,target=/root/.sbt \
    --mount=type=cache,target=/app/target \
    echo "builder: $(nproc) CPUs, $(free -g | awk '/Mem:/ {print $2}') GB" \
 && sbt --server -batch host/stage \
 && cp -r target/out/jvm/scala-*/host/universal/stage /stage \
 && mkdir -p /stage-app/lib && mv /stage/lib/com.billding.* /stage-app/lib/

# ---- Runtime ----
FROM eclipse-temurin:21-jre
# DistributedDiscussion cleans up and joins recordings with ffmpeg (and measures them with ffprobe).
RUN apt-get update && apt-get install -y --no-install-recommends ffmpeg && rm -rf /var/lib/apt/lists/*
WORKDIR /app
COPY --from=builder /stage /app
COPY --from=builder /stage-app /app
ENV PORT=8080 \
    JAVA_OPTS="-XX:MaxRAMPercentage=60 -XX:+UseSerialGC -XX:+ExitOnOutOfMemoryError"
EXPOSE 8080
CMD ["/app/bin/host"]
