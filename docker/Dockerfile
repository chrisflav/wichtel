# The wichtel server, as a container.
#
# Build context is the repository root:  docker build -f docker/Dockerfile -t wichtel .

# ---- Build ----
# No official Lean image: elan installs exactly the toolchain lean-toolchain pins, as `lake`
# would locally.
FROM debian:bookworm-slim@sha256:8fc23199a66929a35c183c2592c022cd5a99f07fd512fc0e1b9cee4b7329fe2c AS build
# `build-essential` for the `cc` that compiles SQLite (vendored by leansqlite).
RUN apt-get update && apt-get install -y --no-install-recommends \
      ca-certificates curl git build-essential \
    && rm -rf /var/lib/apt/lists/*
ENV ELAN_HOME=/root/.elan
ENV PATH="${ELAN_HOME}/bin:${PATH}"
# A pinned elan release whose SHA-256 is checked here, not an install script piped into a shell.
ARG ELAN_VERSION=v4.5.0
ARG ELAN_SHA256_X86_64=797beeb1244d07a6887942f85b32b5c03339c5a69adbb24ffa6ca747eb6bd5e4
ARG ELAN_SHA256_AARCH64=bcbd317af7c5b6a14c55cbaa601045f4bd2513ec36ae38cc0764bd894e270695
RUN set -eu; \
    arch="$(uname -m)"; \
    case "$arch" in \
      x86_64)  sha="$ELAN_SHA256_X86_64" ;; \
      aarch64) sha="$ELAN_SHA256_AARCH64" ;; \
      *) echo "unsupported architecture: $arch" >&2; exit 1 ;; \
    esac; \
    asset="elan-${arch}-unknown-linux-gnu.tar.gz"; \
    mkdir /tmp/elan && cd /tmp/elan; \
    curl -sSfL -o "$asset" "https://github.com/leanprover/elan/releases/download/${ELAN_VERSION}/${asset}"; \
    echo "${sha}  ${asset}" | sha256sum -c -; \
    tar -xzf "$asset"; \
    ./elan-init -y --no-modify-path --default-toolchain none; \
    cd /; rm -rf /tmp/elan
WORKDIR /src
COPY lean-toolchain lakefile.lean lake-manifest.json ./
# The dependencies in a layer of their own, rebuilt only when the manifest changes.
RUN echo 'def main : IO Unit := pure ()' > Main.lean && mkdir Wichtel && echo '' > Wichtel.lean \
    && lake build Db && rm -rf Main.lean Wichtel Wichtel.lean
COPY Main.lean Wichtel.lean ./
COPY Wichtel ./Wichtel
# The server only: the test driver has no place in the image.
RUN lake build wichtel

# ---- Runtime ----
FROM debian:bookworm-slim@sha256:8fc23199a66929a35c183c2592c022cd5a99f07fd512fc0e1b9cee4b7329fe2c AS runtime
# `curl` sends email and Zulip messages, and is the health check; `ca-certificates` is what it
# verifies servers against.
RUN apt-get update && apt-get install -y --no-install-recommends \
      ca-certificates curl \
    && rm -rf /var/lib/apt/lists/*
COPY --from=build /src/.lake/build/bin/wichtel /usr/local/bin/wichtel
COPY static /usr/share/wichtel/static
# An unprivileged account with a fixed uid, so a deployment can own the data directory to it.
RUN useradd --system --uid 991 --home-dir /wichtel --no-create-home wichtel \
    && mkdir -p /wichtel/config /wichtel/data && chown wichtel /wichtel/data
# The defaults for a container: listen on every interface, the database in the volume, the page
# from the image. A mounted /wichtel/config/config.json overrides any of them.
RUN printf '{ "host": "0.0.0.0", "port": 8080, "dbPath": "/wichtel/data/wichtel.db", "staticDir": "/usr/share/wichtel/static" }\n' \
      > /wichtel/default-config.json
USER wichtel
WORKDIR /wichtel
EXPOSE 8080
VOLUME ["/wichtel/data"]
HEALTHCHECK --interval=30s --timeout=3s --start-period=5s \
  CMD curl -sf -o /dev/null http://127.0.0.1:8080/api/health || exit 1
ENTRYPOINT ["/bin/sh", "-c", "exec wichtel serve --config \"$(test -f /wichtel/config/config.json && echo /wichtel/config/config.json || echo /wichtel/default-config.json)\""]
