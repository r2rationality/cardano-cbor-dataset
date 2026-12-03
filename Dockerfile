# syntax=docker/dockerfile:1

ARG HASKELL_IMAGE=docker.io/blinklabs/haskell:9.6.7-3.12.1.0-3@sha256:1bd8c6f444ded67763ed8d421e8623185a1ffadf6a0c60081d2ac9b82e77bb8a
# Each era is decoded by the Cardano Ledger revision that it names. Conway follows the ledger of the latest stable
# Cardano node, 11.1.3: cardano-ledger-conway-1.23.0.0 at f649f975.
# Dijkstra uses a revision from master taken on 2026-12-03.
ARG CONWAY_IMPLEMENTATION_COMMIT=048b78d2807ce9644dbe483c605625824f6be88f
ARG DIJKSTRA_IMPLEMENTATION_COMMIT=eac9a8b9b21c07f33a5191bd4294648b2303fc40

FROM ${HASKELL_IMAGE} AS crypto-base

ARG CABAL_JOBS=8

ENV LANG=C.UTF-8 \
    PKG_CONFIG_PATH=/usr/local/lib/pkgconfig

RUN apt-get update \
    && apt-get install -y --no-install-recommends \
      autoconf \
      automake \
      autotools-dev \
      libtool \
      pkg-config \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /opt/crypto

FROM crypto-base AS libsodium-builder

ARG LIBSODIUM_COMMIT=dbb48cce5429cb6585c9034f002568964f1ce567

RUN git init libsodium \
    && cd libsodium \
    && git remote add origin https://github.com/input-output-hk/libsodium.git \
    && git fetch --depth 1 origin "${LIBSODIUM_COMMIT}" \
    && git checkout --detach FETCH_HEAD \
    && test "$(git rev-parse HEAD)" = "${LIBSODIUM_COMMIT}" \
    && autoreconf -fi \
    && install -m 0755 /usr/share/misc/config.guess build-aux/config.guess \
    && install -m 0755 /usr/share/misc/config.sub build-aux/config.sub \
    && ./configure --prefix=/usr/local --with-pic \
    && make -j"${CABAL_JOBS}" \
    && make DESTDIR=/opt/crypto-root install

FROM crypto-base AS secp256k1-builder

ARG LIBSECP256K1_COMMIT=acf5c55ae6a94e5ca847e07def40427547876101

RUN git init secp256k1 \
    && cd secp256k1 \
    && git remote add origin https://github.com/bitcoin-core/secp256k1.git \
    && git fetch --depth 1 origin "${LIBSECP256K1_COMMIT}" \
    && git checkout --detach FETCH_HEAD \
    && test "$(git rev-parse HEAD)" = "${LIBSECP256K1_COMMIT}" \
    && ./autogen.sh \
    && ./configure \
      --prefix=/usr/local \
      --with-pic \
      --enable-module-schnorrsig \
      --enable-module-recovery \
      --enable-module-ecdh \
    && make -j"${CABAL_JOBS}" \
    && make DESTDIR=/opt/crypto-root install

FROM crypto-base AS blst-builder

ARG LIBBLST_COMMIT=8c7db7fe8d2ce6e76dc398ebd4d475c0ec564355

RUN git init blst \
    && cd blst \
    && git remote add origin https://github.com/supranational/blst.git \
    && git fetch --depth 1 origin "${LIBBLST_COMMIT}" \
    && git checkout --detach FETCH_HEAD \
    && test "$(git rev-parse HEAD)" = "${LIBBLST_COMMIT}" \
    && ./build.sh \
    && install -Dm 0644 libblst.a /opt/crypto-root/usr/local/lib/libblst.a \
    && install -Dm 0644 bindings/blst.h /opt/crypto-root/usr/local/include/blst.h \
    && install -Dm 0644 bindings/blst_aux.h /opt/crypto-root/usr/local/include/blst_aux.h \
    && mkdir -p /opt/crypto-root/usr/local/lib/pkgconfig \
    && printf '%s\n' \
      'prefix=/usr/local' \
      'exec_prefix=${prefix}' \
      'libdir=${exec_prefix}/lib' \
      'includedir=${prefix}/include' \
      '' \
      'Name: libblst' \
      'Description: BLS12-381 signature library' \
      'Version: 0.3.14' \
      'Libs: -L${libdir} -lblst' \
      'Cflags: -I${includedir}' \
      > /opt/crypto-root/usr/local/lib/pkgconfig/libblst.pc

FROM crypto-base AS crypto-builder

COPY --from=libsodium-builder /opt/crypto-root/ /
COPY --from=secp256k1-builder /opt/crypto-root/ /
COPY --from=blst-builder /opt/crypto-root/ /

RUN ldconfig \
    && ln -sf libsodium.pc /usr/local/lib/pkgconfig/libsodium-any.pc \
    && ln -sf libsecp256k1.pc /usr/local/lib/pkgconfig/libsecp256k1-any.pc \
    && ln -sf libblst.pc /usr/local/lib/pkgconfig/libblst-any.pc \
    && pkg-config --print-errors --exists \
      libsodium-any \
      libsecp256k1-any \
      'libblst-any >= 0.3.14'

# The Conway toolchain: the ledger revision that Conway names, with the tool built against it.
# Each toolchain has its own source tree, so the coverage data of one never mixes with the other.
FROM crypto-builder AS conway-builder

ARG CONWAY_IMPLEMENTATION_COMMIT

ENV CABAL_DIR=/root/.cabal

WORKDIR /opt/cardano-ledger-conway
RUN git init . \
    && git remote add origin https://github.com/IntersectMBO/cardano-ledger.git \
    && git fetch --depth 1 origin "${CONWAY_IMPLEMENTATION_COMMIT}" \
    && git checkout --detach FETCH_HEAD \
    && test "$(git rev-parse HEAD)" = "${CONWAY_IMPLEMENTATION_COMMIT}"

RUN cabal update

COPY cardano-cbor-dataset.cabal cbor-dataset/cardano-cbor-dataset.cabal
COPY app/ cbor-dataset/app/
COPY exe/ cbor-dataset/exe/
COPY scripts/stage-hpc /usr/local/bin/stage-hpc

RUN printf '%s\n' \
      'tests: False' \
      'benchmarks: False' \
      'coverage: True' \
      'optimization: False' \
      'packages: ./cbor-dataset' \
      'package cborg' \
      '  coverage: True' \
      '  optimization: False' \
      'package cardano-crypto-praos' \
      '  flags: -external-libsodium-vrf' \
      > cabal.project.local

RUN --mount=type=cache,id=cbor-blinklabs-9.6.7-3.12.1.0-3-store,target=/root/.cabal/store,sharing=locked \
    --mount=type=cache,id=cbor-blinklabs-9.6.7-3.12.1.0-3-build-conway,target=/opt/cardano-ledger-conway/dist-newstyle,sharing=locked \
    cabal build --jobs="${CABAL_JOBS}" \
      cardano-ledger-api:exe:generate-cbor \
      cardano-cbor-dataset:exe:cbor \
    && generate_cbor="$(cabal list-bin cardano-ledger-api:exe:generate-cbor | tail -n 1)" \
    && cbor="$(cabal list-bin cardano-cbor-dataset:exe:cbor | tail -n 1)" \
    && test -x "$generate_cbor" \
    && test -x "$cbor" \
    && install -m 0755 "$generate_cbor" /usr/local/bin/generate-cbor \
    && install -m 0755 "$cbor" /usr/local/bin/cbor \
    && sh /usr/local/bin/stage-hpc \
      /opt/cardano-ledger-conway \
      /opt/hpc/conway \
      /usr/local/bin/cbor

# The Dijkstra toolchain: the ledger revision that Dijkstra names, with the tool built against it.
# Each toolchain has its own source tree, so the coverage data of one never mixes with the other.
FROM crypto-builder AS dijkstra-builder

ARG DIJKSTRA_IMPLEMENTATION_COMMIT

ENV CABAL_DIR=/root/.cabal

WORKDIR /opt/cardano-ledger-dijkstra
RUN git init . \
    && git remote add origin https://github.com/IntersectMBO/cardano-ledger.git \
    && git fetch --depth 1 origin "${DIJKSTRA_IMPLEMENTATION_COMMIT}" \
    && git checkout --detach FETCH_HEAD \
    && test "$(git rev-parse HEAD)" = "${DIJKSTRA_IMPLEMENTATION_COMMIT}"

RUN cabal update

COPY cardano-cbor-dataset.cabal cbor-dataset/cardano-cbor-dataset.cabal
COPY app/ cbor-dataset/app/
COPY exe/ cbor-dataset/exe/
COPY scripts/stage-hpc /usr/local/bin/stage-hpc

RUN printf '%s\n' \
      'tests: False' \
      'benchmarks: False' \
      'coverage: True' \
      'optimization: False' \
      'packages: ./cbor-dataset' \
      'package cborg' \
      '  coverage: True' \
      '  optimization: False' \
      'package cardano-crypto-praos' \
      '  flags: -external-libsodium-vrf' \
      > cabal.project.local

RUN --mount=type=cache,id=cbor-blinklabs-9.6.7-3.12.1.0-3-store,target=/root/.cabal/store,sharing=locked \
    --mount=type=cache,id=cbor-blinklabs-9.6.7-3.12.1.0-3-build-dijkstra,target=/opt/cardano-ledger-dijkstra/dist-newstyle,sharing=locked \
    cabal build --jobs="${CABAL_JOBS}" \
      cardano-ledger-api:exe:generate-cbor \
      cardano-cbor-dataset:exe:cbor \
    && generate_cbor="$(cabal list-bin cardano-ledger-api:exe:generate-cbor | tail -n 1)" \
    && cbor="$(cabal list-bin cardano-cbor-dataset:exe:cbor | tail -n 1)" \
    && test -x "$generate_cbor" \
    && test -x "$cbor" \
    && install -m 0755 "$generate_cbor" /usr/local/bin/generate-cbor \
    && install -m 0755 "$cbor" /usr/local/bin/cbor \
    && sh /usr/local/bin/stage-hpc \
      /opt/cardano-ledger-dijkstra \
      /opt/hpc/dijkstra \
      /usr/local/bin/cbor

# The normalization vectors pin the specification, so checking them is its own
# stage: a stale vector fails here without blocking a build of the tool, and the
# runtime image never depends on this stage. The vectors do not depend on the era,
# so one toolchain checks them.
FROM dijkstra-builder AS vector-check

ARG CABAL_JOBS=8

COPY test/ cbor-dataset/test/
COPY dataset/normalization/ cbor-dataset/dataset/normalization/

RUN printf '%s\n' \
      'tests: True' \
      'benchmarks: False' \
      'optimization: False' \
      'packages: ./cbor-dataset' \
      'package cardano-crypto-praos' \
      '  flags: -external-libsodium-vrf' \
      > cabal.project.local

# The binary is run directly rather than through `cabal test`, so the vector
# directory can be named as an argument and a failure prints the offending case
# instead of a captured log path.
RUN --mount=type=cache,id=cbor-blinklabs-9.6.7-3.12.1.0-3-store,target=/root/.cabal/store,sharing=locked \
    --mount=type=cache,id=cbor-blinklabs-9.6.7-3.12.1.0-3-build-dijkstra,target=/opt/cardano-ledger-dijkstra/dist-newstyle,sharing=locked \
    cabal build --jobs="${CABAL_JOBS}" \
      cardano-cbor-dataset:test:normalization-vectors \
    && check="$(cabal list-bin cardano-cbor-dataset:test:normalization-vectors | tail -n 1)" \
    && test -x "$check" \
    && "$check" cbor-dataset/dataset/normalization

FROM ${HASKELL_IMAGE} AS runtime

ARG CONWAY_IMPLEMENTATION_COMMIT
ARG DIJKSTRA_IMPLEMENTATION_COMMIT

# The image keeps the ledger commit of each era. At run time, `cbor-entrypoint` picks the toolchain of the era that a
# command names, and exports the commit of that era as CBOR_IMPLEMENTATION_COMMIT for the reports.
ENV LANG=C.UTF-8 \
    CBOR_REPORT_SCRIPT=/usr/local/bin/make-report.py \
    CONWAY_IMPLEMENTATION_COMMIT=${CONWAY_IMPLEMENTATION_COMMIT} \
    DIJKSTRA_IMPLEMENTATION_COMMIT=${DIJKSTRA_IMPLEMENTATION_COMMIT}

RUN apt-get update \
    && apt-get install -y --no-install-recommends python3 \
    && rm -rf /var/lib/apt/lists/*

LABEL org.opencontainers.image.source="https://github.com/r2rationality/cardano-conway-cbor" \
      org.opencontainers.image.title="Cardano CBOR dataset generator and verifier" \
      CONWAY_IMPLEMENTATION_COMMIT="${CONWAY_IMPLEMENTATION_COMMIT}" \
      DIJKSTRA_IMPLEMENTATION_COMMIT="${DIJKSTRA_IMPLEMENTATION_COMMIT}"

COPY --from=conway-builder /usr/local/bin/generate-cbor /opt/conway/bin/generate-cbor
COPY --from=conway-builder /usr/local/bin/cbor /opt/conway/bin/cbor
COPY --from=dijkstra-builder /usr/local/bin/generate-cbor /opt/dijkstra/bin/generate-cbor
COPY --from=dijkstra-builder /usr/local/bin/cbor /opt/dijkstra/bin/cbor
COPY scripts/cbor-entrypoint /usr/local/bin/cbor-entrypoint
COPY scripts/make-report.py /usr/local/bin/make-report.py
COPY --from=conway-builder /opt/hpc/conway/mix/ /opt/hpc/conway/mix/
COPY --from=conway-builder /opt/hpc/conway/hpcdirs /opt/hpc/conway/hpcdirs
COPY --from=conway-builder /opt/hpc/conway/srcdirs /opt/hpc/conway/srcdirs
COPY --from=conway-builder /opt/hpc/conway/src/ /
COPY --from=dijkstra-builder /opt/hpc/dijkstra/mix/ /opt/hpc/dijkstra/mix/
COPY --from=dijkstra-builder /opt/hpc/dijkstra/hpcdirs /opt/hpc/dijkstra/hpcdirs
COPY --from=dijkstra-builder /opt/hpc/dijkstra/srcdirs /opt/hpc/dijkstra/srcdirs
COPY --from=dijkstra-builder /opt/hpc/dijkstra/src/ /
COPY --from=crypto-builder /usr/local/lib/ /usr/local/lib/

RUN ldconfig \
    && command -v hpc > /dev/null \
    && chmod 0755 /usr/local/bin/cbor-entrypoint \
    && mkdir -p /output

ENTRYPOINT ["/usr/local/bin/cbor-entrypoint"]
