# macnod/data-ui

#
# Stage 1: frontend build
#
FROM node:22-slim AS web-build

WORKDIR /web
COPY web/package.json web/package-lock.json ./
RUN npm ci
COPY web/ ./
# The app imports the same module that the public renderer inlines.
COPY lisp/public-code.js /lisp/public-code.js
RUN npm run build
# Build output is now in /web/dist

#
# Stage 2: runtime
#
FROM ubuntu:latest

ENV DEBIAN_FRONTEND=noninteractive

ARG ROSWELL_VERSION="v23.10.14.114"
ARG SBCL_VERSION="2.5.10"
ARG ROSWELL_URL_PREFIX="https://github.com/roswell/roswell/releases/download"
# The Quicklisp dist every image is built from: an archived release's
# distinfo.txt, never the rolling quicklisp.txt. ops/prod-2-host.sh
# (the AMI bake) reads this ARG out of this file and mirrors the two
# "Quicklisp dist pin" RUN lines below.
ARG QUICKLISP_DISTINFO_URL="http://beta.quicklisp.org/dist/quicklisp/2026-01-01/distinfo.txt"

RUN apt update && apt upgrade -y && apt install -y \
    ack \
    automake \
    build-essential \
    bzip2 \
    curl \
    emacs-nox \
    git \
    gnupg \
    jq \
    tzdata \
    libcurl4-openssl-dev \
    tar \
    tree \
    vim \
    zlib1g-dev

# Install Roswell. amd64 keeps the pinned .deb exactly; arm64 (no
# .deb is published for this Roswell version) downloads the prebuilt
# tarball and runs `make install` in roswell/ (prefix /usr/local;
# bzip2 and build-essential are installed above). Any other
# architecture fails the build — no emulation, no cross-arch fallback.
RUN arch="$(dpkg --print-architecture)" \
    && if [ "$arch" = "amd64" ]; then \
           url="${ROSWELL_URL_PREFIX}/${ROSWELL_VERSION}/roswell_${ROSWELL_VERSION#v}-1_amd64.deb" \
           && curl -fsSL "${url}" -o roswell.deb \
           || { echo "Failed to download Roswell ${ROSWELL_VERSION} (${arch})"; exit 1; } \
           && dpkg -i roswell.deb \
           && rm roswell.deb; \
       elif [ "$arch" = "arm64" ]; then \
           url="${ROSWELL_URL_PREFIX}/${ROSWELL_VERSION}/roswell-${ROSWELL_VERSION#v}-linux-arm64-glibc2.31.tar.bz2" \
           && curl -fsSL "${url}" -o roswell.tar.bz2 \
           || { echo "Failed to download Roswell ${ROSWELL_VERSION} (${arch})"; exit 1; } \
           && tar -xjf roswell.tar.bz2 \
           && cd roswell \
           && make install \
           && cd .. \
           && rm -rf roswell roswell.tar.bz2; \
       else \
           echo "Unsupported architecture ${arch} for the Roswell install"; exit 1; \
       fi

# Install SBCL
# ulimit -n: BuildKit RUN processes inherit the docker daemon's
# LimitNOFILE; when that is unlimited (systemd default on Ubuntu 26.04),
# SBCL's startup fd sweep (close() across the whole fd space) takes
# minutes per invocation. Clamp it to 1M — harmless, and builds run
# ~100x faster on such hosts.
# Quicklisp dist pin, part 1. Roswell bootstraps Quicklisp during the
# sbcl-bin install below, onto whatever dist is current on build day; a
# dist release can therefore change or break a build with no change of
# ours (2026-11-29: mgl-pax). A `quicklisp.dist` opt already in
# Roswell's config file (name, type, value — tab-separated) makes that
# bootstrap install the pinned dist instead: Roswell's setup hands the
# opt to `install quicklisp`. Must precede the first `ros` command.
RUN mkdir -p /root/.roswell && printf 'quicklisp.dist\t0\t%s\n' "${QUICKLISP_DISTINFO_URL}" > /root/.roswell/config
RUN ulimit -n 1048576 && ros install "sbcl-bin/${SBCL_VERSION}" && ros use "sbcl-bin/${SBCL_VERSION}"

# Quicklisp dist pin, part 2. The enforcement, before the first
# `ros install` below resolves a single library. :replace deletes the
# installed dist together with its releases and installs the pinned one
# (Quicklisp archives every release, so the URL is permanent). The
# first --eval prints the version the bootstrap installed: the pinned
# one while part 1 is in effect; any other version means part 1 has
# stopped working and part 2 is carrying the pin alone. Fail-closed:
# an errored --eval exits nonzero only under --disable-debugger (plain
# `ros run` exits 0 over an aborted eval — see the pre-compile step
# below), and the last --eval quits 1 unless the pinned dist is what
# is installed.
RUN ulimit -n 1048576 && ros run -- --disable-debugger \
    --eval '(format t "~&Quicklisp dist after bootstrap: ~a~%" (ql-dist:version (ql-dist:find-dist "quicklisp")))' \
    --eval '(ql-dist:install-dist (uiop:getenv "QUICKLISP_DISTINFO_URL") :prompt nil :replace t)' \
    --eval '(unless (string= (ql-dist:canonical-distinfo-url (ql-dist:find-dist "quicklisp")) (uiop:getenv "QUICKLISP_DISTINFO_URL")) (uiop:quit 1))' \
    --quit

# 3rd-party packages (any order ok, so alphabetical)
RUN ulimit -n 1048576 && ros install 3bmd
RUN ulimit -n 1048576 && ros install babel
RUN ulimit -n 1048576 && ros install cl-base64
RUN ulimit -n 1048576 && ros install cl-csv
RUN ulimit -n 1048576 && ros install cl-ppcre
RUN ulimit -n 1048576 && ros install cl-unicode
RUN ulimit -n 1048576 && ros install colorize
RUN ulimit -n 1048576 && ros install drakma
RUN ulimit -n 1048576 && ros install fiveam
RUN ulimit -n 1048576 && ros install hunchentoot
RUN ulimit -n 1048576 && ros install ironclad
RUN ulimit -n 1048576 && ros install jose
RUN ulimit -n 1048576 && ros install local-time
RUN ulimit -n 1048576 && ros install mgl-pax
RUN ulimit -n 1048576 && ros install postmodern
RUN ulimit -n 1048576 && ros install sanitize-html
RUN ulimit -n 1048576 && ros install swank
RUN ulimit -n 1048576 && ros install trivial-utf-8
RUN ulimit -n 1048576 && ros install uiop
RUN ulimit -n 1048576 && ros install yason

# macnod packages (specific order important here)
RUN ulimit -n 1048576 && ros install macnod/dc-dlist
RUN ulimit -n 1048576 && ros install macnod/dc-ds
RUN ulimit -n 1048576 && ros install macnod/dc-time
RUN ulimit -n 1048576 && ros install macnod/p-log
RUN ulimit -n 1048576 && ros install macnod/dc-eclectic
RUN ulimit -n 1048576 && ros install macnod/rbac

# data-ui package
COPY . /root/.roswell/local-projects/data-ui/
RUN ulimit -n 1048576 && ros run -- --eval "(ql:register-local-projects)" --quit
# Pre-compile at build time so container start is fast. Without this,
# every container start recompiles the system, which is slow enough to
# trip the liveness probe during first-boot database initialization.
#
# Failure must exit nonzero, or docker build ships broken images: plain
# `ros run --eval ... --quit` exits 0 even when the require aborts.
# Likewise for data-ui.lisp's *doc-root* error: build containers have no
# DOCUMENT_ROOT, so mkdir the defaults first and let load-time checks run.
RUN ulimit -n 1048576 && mkdir -p /app/shared-files /app/temp-files \
    && ros run -- --disable-debugger \
       --eval '(setf asdf:*compile-file-failure-behaviour* :error)' \
       --eval '(handler-case (progn (require :data-ui) (uiop:quit 0)) (error (c) (format t "data-ui load failed: ~a" c) (uiop:quit 1)))' \
       --quit

# Frontend (served by the Lisp server; see WEB_DIRECTORY, default /app/web)
COPY --from=web-build /web/dist /app/web

# --disable-debugger: on unhandled error, print a backtrace and exit
# instead of hanging at an interactive debugger prompt until the
# liveness probe kills the container.
# SBCL heap: DATA_UI_SBCL_HEAP_GB, in GB (see scripts/data-ui).
# Default 2 GB; "0" = SBCL's bare default (1 GB). An invalid value
# fails container startup, not silently. ENTRYPOINT's exec form cannot
# expand environment variables, so a tiny sh -c form bridges the
# variable to ros. The heap flag must ride before the Lisp options.
# (No ${DATA_UI_SBCL_HEAP_GB:+...} trick here: a default expansion and
# a conditional expansion in one expansion is not a thing; the case
# spells out all three paths.)
# Exec-form arrays are JSON: single quotes are not string delimiters
# there, so a single-quoted element swallows the rest of the line and
# the whole array becomes the sh -c script ("[/bin/sh,: not found").
# The escaped double quotes are load-bearing.
ENTRYPOINT ["/bin/sh", "-c", "H=${DATA_UI_SBCL_HEAP_GB:-2}; [ \"$H\" = 0 ] || set -- --dynamic-space-size \"${H}GB\"; exec ros run -- \"$@\" --disable-debugger --eval \"(require :data-ui)\" --eval \"(data-ui::main)\""]
