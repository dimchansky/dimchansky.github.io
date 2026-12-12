# Stage 1: Builder
FROM haskell:9.12.4-bookworm AS builder

# libgmp-dev, required by GHC, is already part of the haskell image.


# Set the working directory inside the container
WORKDIR /app

# Copy only the cabal files first to leverage Docker cache
COPY blog.cabal ./
COPY cabal.project.freeze ./

# Use cache mounts for Cabal, GHC, and dist-newstyle
RUN --mount=type=cache,target=/root/.cabal \
    --mount=type=cache,target=/root/.ghc \
    --mount=type=cache,target=/app/dist-newstyle \
    cabal update && \
    cabal build --only-dependencies

# Now copy the rest of the source code
COPY site.hs ./

# Build and install the executable to /usr/local/bin with additional cache mounts
RUN --mount=type=cache,target=/root/.cabal \
    --mount=type=cache,target=/root/.ghc \
    --mount=type=cache,target=/app/dist-newstyle \
    cabal install --overwrite-policy=always --install-method=copy --installdir=/usr/local/bin/

# Stage 2: Final Image
# Same Debian release as the builder, so the binary finds a matching glibc.
FROM debian:bookworm-slim

# Runtime dependencies: GMP for the site binary, Graphviz for ```dot blocks;
# curl/ca-certificates only to fetch sass
ARG SASS_VERSION=1.83.4
RUN apt-get update && apt-get install -y --no-install-recommends \
    libgmp10 \
    graphviz \
    fonts-dejavu-core \
    ca-certificates \
    curl \
    && arch="$(dpkg --print-architecture)" \
    && case "$arch" in amd64) sass_arch=x64 ;; arm64) sass_arch=arm64 ;; *) echo "unsupported arch $arch"; exit 1 ;; esac \
    && curl -fsSL "https://github.com/sass/dart-sass/releases/download/${SASS_VERSION}/dart-sass-${SASS_VERSION}-linux-${sass_arch}.tar.gz" \
       | tar -xz -C /opt \
    && ln -s /opt/dart-sass/sass /usr/local/bin/sass \
    && apt-get purge -y curl && apt-get autoremove -y \
    && rm -rf /var/lib/apt/lists/*

# UTF-8 for the site binary and the tools it pipes text through (sass, dot):
# their output and warnings carry non-ASCII characters.
ENV LANG=C.UTF-8 LC_ALL=C.UTF-8

# Set the working directory in the final image
WORKDIR /app

# Copy the built executable from the builder stage
COPY --from=builder /usr/local/bin/site /usr/local/bin/site

# Set the entrypoint to the site executable
ENTRYPOINT ["site"]
