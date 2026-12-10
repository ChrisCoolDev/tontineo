# Stage 1: Build Haskell binary
FROM haskell:9.10.3-slim-bookworm AS builder

RUN apt-get update && apt-get install -y --no-install-recommends \
    ca-certificates \
    git \
    libpq-dev \
    pkg-config \
    zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /build

# Cache dependencies first
COPY cabal.project shine-api.cabal ./
RUN cabal update && cabal build --only-dependencies -j

# Copy source and build the executable
COPY app ./app
COPY src ./src
RUN cabal build exe:shine-api -j \
    && cp "$(cabal list-bin exe:shine-api)" /build/shine-api

# Stage 2: Lightweight runtime image
FROM debian:bookworm-slim AS runtime

RUN apt-get update && apt-get install -y --no-install-recommends \
    ca-certificates \
    libffi8 \
    libgmp10 \
    libpq5 \
    zlib1g \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /app

COPY --from=builder /build/shine-api /app/shine-api
COPY migrations /app/migrations

ENV APP_DEBUG=false
EXPOSE 10000

# Render injects PORT (default 10000); forward it to Ask's APP_PORT
CMD ["sh", "-c", "APP_PORT=\"${PORT:-${APP_PORT:-10000}}\" exec /app/shine-api"]
