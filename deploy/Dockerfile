# syntax=docker/dockerfile:1.7

FROM node:22-trixie-slim AS frontend-builder
WORKDIR /build/starter
COPY starter/package.json starter/package-lock.json ./
RUN npm ci
COPY starter/tsconfig.json starter/vite.config.ts ./
COPY starter/resources ./resources
RUN npm run typecheck && npm run build && test -f public/build/manifest.json

FROM debian:trixie-slim AS haskell-builder
ARG GHC_VERSION=9.12.5
ARG CABAL_VERSION=3.18.2.0
ARG ENABLE_DRIVERS=false
ARG CABAL_JOBS=2
ENV DEBIAN_FRONTEND=noninteractive \
    GHCUP_INSTALL_BASE_PREFIX=/opt \
    PATH=/opt/.ghcup/bin:/root/.cabal/bin:/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin

RUN apt-get update && apt-get install -y --no-install-recommends \
      build-essential \
      ca-certificates \
      curl \
      git \
      pkg-config \
      python3 \
      libffi-dev \
      libgmp-dev \
      libnuma-dev \
      libpq-dev \
      libssl-dev \
      zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

ARG GHCUP_VERSION=0.1.50.2
ARG GHCUP_SHA256_X86_64=ff6288df9758211372d8242fe830d8e6be6a8365d9406f1c9bde144b7e744143
ARG GHCUP_SHA256_AARCH64=a8f86745eb2381ca19f4ebd17652957c2e404dad8f7bb2bdfd62feab9fcf8ddd

RUN set -eu; \
    arch="$(uname -m)"; \
    case "${arch}" in \
      x86_64) ghcup_arch="x86_64"; ghcup_sha="${GHCUP_SHA256_X86_64}" ;; \
      aarch64) ghcup_arch="aarch64"; ghcup_sha="${GHCUP_SHA256_AARCH64}" ;; \
      *) echo "Unsupported architecture: ${arch}" >&2; exit 1 ;; \
    esac; \
    mkdir -p /opt/.ghcup/bin; \
    curl --proto '=https' --tlsv1.2 --retry 3 --retry-max-time 90 -fsSL \
      "https://downloads.haskell.org/~ghcup/${GHCUP_VERSION}/${ghcup_arch}-linux-ghcup-${GHCUP_VERSION}" \
      -o /opt/.ghcup/bin/ghcup; \
    echo "${ghcup_sha}  /opt/.ghcup/bin/ghcup" | sha256sum -c -; \
    chmod 0755 /opt/.ghcup/bin/ghcup; \
    export GHCUP_CURL_OPTS='--retry 3 --retry-max-time 90'; \
    ghcup --no-verbose install ghc "${GHC_VERSION}" --set; \
    ghcup --no-verbose install cabal "${CABAL_VERSION}" --set

WORKDIR /build
COPY cabal.project cabal.project.freeze cabal.project.drivers cabal.project.drivers.freeze ./
COPY scripts/audit-plan.py scripts/audit-plan.py
COPY packages/haskavel-contract/haskavel-contract.cabal packages/haskavel-contract/
COPY packages/haskavel-core/haskavel-core.cabal packages/haskavel-core/
COPY packages/haskavel-inertia/haskavel-inertia.cabal packages/haskavel-inertia/
COPY packages/haskavel-test/haskavel-test.cabal packages/haskavel-test/
COPY packages/haskavel-cli/haskavel-cli.cabal packages/haskavel-cli/
COPY packages/haskavel-driver-s3/haskavel-driver-s3.cabal packages/haskavel-driver-s3/
COPY packages/haskavel-driver-smtp/haskavel-driver-smtp.cabal packages/haskavel-driver-smtp/
COPY packages/haskavel-driver-redis/haskavel-driver-redis.cabal packages/haskavel-driver-redis/
COPY packages/haskavel-oauth/haskavel-oauth.cabal packages/haskavel-oauth/
COPY vendor/smtp-mail-0.3.0.0 vendor/smtp-mail-0.3.0.0
COPY starter/application.cabal starter/

RUN cat <<EOF > cabal.project.local
tests: False
jobs: ${CABAL_JOBS}

package haskavel-contract
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS

package haskavel-core
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
package haskavel-inertia
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
package haskavel-test
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
package haskavel-cli
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
package application
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
EOF

RUN cat <<EOF > cabal.project.drivers.local
tests: False
jobs: ${CABAL_JOBS}

package haskavel-contract
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS

package haskavel-core
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
package haskavel-inertia
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
package haskavel-test
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
package haskavel-cli
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
package haskavel-driver-s3
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
package haskavel-driver-smtp
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
package haskavel-driver-redis
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
package haskavel-oauth
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
package application
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
package smtp-mail
  ghc-options: -Wwarn
EOF

RUN cabal update

RUN if [ "${ENABLE_DRIVERS}" = "true" ]; then \
      cabal build --project-file=cabal.project.drivers --jobs="${CABAL_JOBS}" --only-dependencies all; \
    else \
      cabal build --jobs="${CABAL_JOBS}" --only-dependencies all; \
    fi

COPY packages packages
COPY starter starter
COPY LICENSE LICENSE

RUN if [ "${ENABLE_DRIVERS}" = "true" ]; then \
      cabal build --project-file=cabal.project.drivers --jobs="${CABAL_JOBS}" exe:application exe:starter-cli && \
      python3 scripts/audit-plan.py --plan dist-newstyle/cache/plan.json --allow-cloud --allow-mpl && \
      python3 scripts/audit-plan.py --check-freeze-parity cabal.project.freeze cabal.project.drivers.freeze && \
      APP_BIN="$(cabal list-bin --project-file=cabal.project.drivers -v0 exe:application)" && \
      CLI_BIN="$(cabal list-bin --project-file=cabal.project.drivers -v0 exe:starter-cli)"; \
    else \
      cabal build --jobs="${CABAL_JOBS}" exe:application exe:starter-cli && \
      python3 scripts/audit-plan.py --plan dist-newstyle/cache/plan.json && \
      APP_BIN="$(cabal list-bin -v0 exe:application)" && \
      CLI_BIN="$(cabal list-bin -v0 exe:starter-cli)"; \
    fi && \
    mkdir -p /out/bin && \
    cp "${APP_BIN}" /out/bin/application && \
    cp "${CLI_BIN}" /out/bin/starter-cli && \
    strip --strip-unneeded /out/bin/application /out/bin/starter-cli

FROM debian:trixie-slim AS runtime
ENV DEBIAN_FRONTEND=noninteractive \
    APP_ENV=production \
    HTTP_HOST=0.0.0.0 \
    PORT=3000 \
    VITE_MANIFEST_PATH=/app/public/build/manifest.json \
    VITE_BUILD_DIR=/app/public/build \
    STORAGE_LOCAL_ROOT=/app/storage/app \
    GHCRTS="-N -T -Iw60 -A32m"

RUN apt-get update && apt-get install -y --no-install-recommends \
      ca-certificates \
      curl \
      libffi8 \
      libgmp10 \
      libnuma1 \
      libpq5 \
      libssl3t64 \
      zlib1g \
    && rm -rf /var/lib/apt/lists/* \
    && groupadd --gid 10001 --system app \
    && useradd --uid 10001 --gid 10001 --system --home-dir /app --shell /usr/sbin/nologin app

WORKDIR /app
COPY --from=haskell-builder /out/bin/application /app/bin/application
COPY --from=haskell-builder /out/bin/starter-cli /app/bin/starter-cli
COPY --from=frontend-builder /build/starter/public/build /app/public/build
COPY starter/database/migrations /app/database/migrations
COPY deploy/entrypoint.sh /app/deploy/entrypoint.sh

RUN mkdir -p /app/storage/app /app/storage/tmp && \
    chmod 0555 /app/bin/application /app/bin/starter-cli /app/deploy/entrypoint.sh && \
    chown -R 10001:10001 /app/storage && \
    for bin in /app/bin/application /app/bin/starter-cli; do \
      libs="$(ldd "$bin")" || exit 1; \
      printf '%s\n' "$libs"; \
      if printf '%s\n' "$libs" | grep -q 'not found'; then exit 1; fi; \
    done

USER 10001:10001
EXPOSE 3000
STOPSIGNAL SIGTERM

HEALTHCHECK --interval=10s --timeout=3s --start-period=10s --retries=3 \
  CMD curl -fsS "http://127.0.0.1:${PORT}/healthz" >/dev/null || exit 1

ENTRYPOINT ["/app/deploy/entrypoint.sh"]
CMD ["web"]
