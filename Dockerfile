# The Broker Workbench calculation engine as a small container, for a hosted service (Render, Railway, ...).
#
#   docker build -t broker-workbench-hs .
#   docker run --rm -p 8080:8080 -e ACCESS_CODE=choose-a-long-random-code broker-workbench-hs
#
# Settings, all read from the environment:
#   PORT         the port to listen on (default 8080). Render and Railway set this for you.
#   HOST         the address to listen on. This image sets 0.0.0.0 so the platform can reach it.
#   ACCESS_CODE  the code every /api call must carry. Set it on the platform; it is NOT baked into the image.
#                Left unset, the engine runs open: do that only on your own computer.
#   CORS_ORIGINS optional, comma-separated browser origins allowed to call the engine (default: any).

# ---------------------------------------------------------------- 1. Builder
# GHC 9.10.3 and cabal 3.16.1 are installed with GHCup, because this package needs cabal-version 3.16
# (the stock haskell:9.10 image ships an older cabal).
FROM debian:bookworm-slim AS builder

RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      build-essential curl ca-certificates git xz-utils pkg-config \
      libgmp-dev libffi-dev libncurses-dev zlib1g-dev \
 && apt-get clean

ENV BOOTSTRAP_HASKELL_NONINTERACTIVE=1 \
    BOOTSTRAP_HASKELL_GHC_VERSION=9.10.3 \
    BOOTSTRAP_HASKELL_CABAL_VERSION=3.16.1.0 \
    BOOTSTRAP_HASKELL_INSTALL_NO_STACK=1 \
    BOOTSTRAP_HASKELL_ADJUST_BASHRC=0
RUN curl --proto '=https' --tlsv1.2 -sSf https://get-ghcup.haskell.org | sh
ENV PATH=/root/.ghcup/bin:/root/.cabal/bin:${PATH}

WORKDIR /src

# Build the engine. (A "dependencies first" layer would speed up rebuilds, but cabal also tries to compile the
# engine's own library in that step, so this is kept as one plain step. The first build takes a while.)
COPY . .
RUN cabal update \
 && cabal build exe:broker-workbench-hs \
 && cp "$(cabal list-bin exe:broker-workbench-hs)" /usr/local/bin/broker-workbench-hs \
 && strip /usr/local/bin/broker-workbench-hs

# ---------------------------------------------------------------- 2. Runtime
# Only the compiled program, its two shared libraries and a tiny client for the health check.
FROM debian:bookworm-slim

RUN apt-get update \
 && apt-get install -y --no-install-recommends libgmp10 zlib1g ca-certificates curl \
 && apt-get clean \
 && useradd --system --no-create-home --shell /usr/sbin/nologin engine

COPY --from=builder /usr/local/bin/broker-workbench-hs /usr/local/bin/broker-workbench-hs

ENV HOST=0.0.0.0 \
    PORT=8080
EXPOSE 8080
USER engine

# /health needs no access code. A platform that sets its own PORT is followed, because the shell reads it at check time.
HEALTHCHECK --interval=15s --timeout=3s --start-period=5s --retries=3 \
  CMD curl -fsS "http://127.0.0.1:${PORT:-8080}/health" >/dev/null || exit 1

CMD ["broker-workbench-hs"]
