# syntax=docker/dockerfile:1
FROM ocaml/opam:debian-12-ocaml-5.5@sha256:056d7ada96dc98268f3ea127dabd5c10fe24b80840c343a3e689c6a38ea03fac AS builder

USER root
RUN apt-get update && apt-get install -y --no-install-recommends \
    build-essential ninja-build pkg-config python3 libcurl4-openssl-dev \
    && rm -rf /var/lib/apt/lists/*

USER opam
WORKDIR /work/ocamlcc
COPY --chown=opam:opam . .
RUN rm -rf build \
    && opam exec -- ninja toolchain \
    && sh tools/dist.sh --install /tmp/occ-prefix \
    && chmod -R a+rX /tmp/occ-prefix

FROM debian:bookworm-slim@sha256:e67eeead736ff7bbe258ef088bff683635c561b1fcfefad0806c1df4ab49ce0e

LABEL org.opencontainers.image.source="https://github.com/tungd/ocamlcc" \
      org.opencontainers.image.description="OCamlCC (occ and ocpkg) Debian 12 toolchain"

RUN apt-get update && apt-get install -y --no-install-recommends \
    build-essential bzip2 ca-certificates libcurl4 pkg-config xz-utils \
    && rm -rf /var/lib/apt/lists/*

COPY --from=builder /tmp/occ-prefix/ /usr/local/

RUN ocpkg --version && ocpkg env
