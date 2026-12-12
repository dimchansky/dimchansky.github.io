# Stage 1: Builder
FROM haskell:9.12.4-bookworm AS builder

# libgmp-dev, required by GHC, is already part of the haskell image.


# Set the working directory inside the container
WORKDIR /app

# Copy only the cabal files first to leverage Docker cache
COPY blog.cabal ./
COPY cabal.project.freeze ./

# Build the dependencies into the image layer itself, not a cache mount: CI
# restores layers from its cache but starts with empty cache mounts, so a
# site.hs-only change would find neither the package index nor the built
# dependencies.
RUN cabal update && \
    cabal build --only-dependencies

# Now copy the rest of the source code
COPY site.hs ./

# Build and install the executable to /usr/local/bin
RUN cabal install --overwrite-policy=always --install-method=copy --installdir=/usr/local/bin/

# Stage 2: Final Image
# Same Debian release as the builder, so the binary finds a matching glibc.
FROM debian:bookworm-slim

# Runtime dependencies: GMP for the site binary, Graphviz for ```dot blocks,
# libvips for the smaller copies of large images, Node.js and KaTeX to render
# formulas (tools/katex-render.js); curl/ca-certificates only to fetch sass
# and KaTeX. KATEX_VERSION must match the stylesheet in templates/default.html.
ARG SASS_VERSION=1.83.4
ARG KATEX_VERSION=0.19.1
RUN apt-get update && apt-get install -y --no-install-recommends \
    libgmp10 \
    graphviz \
    fonts-dejavu-core \
    libvips-tools \
    nodejs \
    ca-certificates \
    curl \
    && arch="$(dpkg --print-architecture)" \
    && case "$arch" in amd64) sass_arch=x64 ;; arm64) sass_arch=arm64 ;; *) echo "unsupported arch $arch"; exit 1 ;; esac \
    && curl -fsSL "https://github.com/sass/dart-sass/releases/download/${SASS_VERSION}/dart-sass-${SASS_VERSION}-linux-${sass_arch}.tar.gz" \
       | tar -xz -C /opt \
    && ln -s /opt/dart-sass/sass /usr/local/bin/sass \
    && mkdir /opt/katex \
    && curl -fsSL "https://registry.npmjs.org/katex/-/katex-${KATEX_VERSION}.tgz" \
       | tar -xz -C /opt/katex --strip-components=1 \
    && apt-get purge -y curl && apt-get autoremove -y \
    && rm -rf /var/lib/apt/lists/*

# Golos Text, the site's text font, so Graphviz lays out diagram labels with
# the same font the browser draws them in.
COPY docker/GolosText-VF.ttf docker/golos-text-OFL.txt /usr/local/share/fonts/golos/
RUN fc-cache -f

# UTF-8 for the site binary and the tools it pipes text through (sass, dot):
# their output and warnings carry non-ASCII characters.
ENV LANG=C.UTF-8 LC_ALL=C.UTF-8

# Set the working directory in the final image
WORKDIR /app

# Copy the built executable from the builder stage
COPY --from=builder /usr/local/bin/site /usr/local/bin/site

# Set the entrypoint to the site executable
ENTRYPOINT ["site"]
