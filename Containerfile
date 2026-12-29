# TendroBot (Fortran). Works with Docker and Podman:
#   docker build -t tendrobot-fortran -f Containerfile .         (or: docker compose build)
#   docker build --target dev -t tendrobot-fortran-dev -f Containerfile .   (make / make test)
# Native dependencies: libcurl, libopus, OpenSSL (Debian), libdave (Discord),
# yt-dlp + Deno (YouTube JS challenges) and ffmpeg.

# Toolchain for building and testing.
FROM docker.io/library/debian:trixie-slim AS dev
RUN apt-get update && apt-get install -y --no-install-recommends \
      gfortran make pkg-config ca-certificates curl unzip \
      libcurl4-openssl-dev libopus-dev libssl-dev ffmpeg \
    && rm -rf /var/lib/apt/lists/*

# libdave from source for baseline x86-64: the upstream prebuilt uses AVX2/BMI2
# and dies with SIGILL on CPUs without them (e.g. Ivy Bridge Xeons).
FROM docker.io/library/debian:trixie-slim AS dave
ARG MLSPP_REF=1cc50a124a3bc4e143a787ec934280dc70c1034d
ARG MLSPP_SHA512=5d37631e2c47daae1133ef074e60cc09ca2d395f9e11c416f829060e374051cf219d2d7fe98dae49d1d045292e07d6a09f4814a5f16e6cc05e67e7cd96f146c4
ARG DAVE_TAG=v1.3.0/cpp
RUN apt-get update && apt-get install -y --no-install-recommends \
      g++ cmake make ca-certificates curl libssl-dev nlohmann-json3-dev \
    && rm -rf /var/lib/apt/lists/*
ENV CFLAGS="-O2 -march=x86-64 -mtune=generic" CXXFLAGS="-O2 -march=x86-64 -mtune=generic"
WORKDIR /b
RUN curl -fsSL -o mlspp.tar.gz "https://github.com/cisco/mlspp/archive/${MLSPP_REF}.tar.gz" \
    && echo "${MLSPP_SHA512}  mlspp.tar.gz" | sha512sum -c - \
    && tar --no-same-permissions --no-same-owner -xzf mlspp.tar.gz && mv mlspp-${MLSPP_REF} mlspp \
    && sed -i '/add_subdirectory(mls_ds)/d; /add_subdirectory(mls_vectors)/d' mlspp/lib/CMakeLists.txt \
    && cmake -S mlspp -B mlspp/build -DCMAKE_BUILD_TYPE=Release -DCMAKE_POSITION_INDEPENDENT_CODE=ON \
         -DDISABLE_GREASE=ON -DMLS_CXX_NAMESPACE=mlspp -DTESTING=OFF -DCMAKE_INSTALL_PREFIX=/opt/deps \
    && cmake --build mlspp/build -j"$(nproc)" && cmake --install mlspp/build
RUN curl -fsSL -o dave.tar.gz "https://github.com/discord/libdave/archive/refs/tags/${DAVE_TAG}.tar.gz" \
    && tar --no-same-permissions --no-same-owner -xzf dave.tar.gz && mv libdave-* dave \
    && sed -i 's/ -Werror//g' dave/cpp/CMakeLists.txt \
    && cmake -S dave/cpp -B dave/build -DCMAKE_BUILD_TYPE=Release -DBUILD_SHARED_LIBS=ON -DTESTING=OFF \
         -DCMAKE_PREFIX_PATH=/opt/deps -DCMAKE_INSTALL_PREFIX=/opt/dave \
    && cmake --build dave/build -j"$(nproc)" && cmake --install dave/build \
    && sha256sum dave.tar.gz > /opt/dave/SOURCE.sha256

FROM dev AS build
WORKDIR /src
COPY Makefile ./
COPY src ./src
COPY third_party ./third_party
COPY --from=dave /opt/dave/lib/libdave.so third_party/libdave/lib/libdave.so
RUN make -j"$(nproc)" && strip build/tendrobot

FROM docker.io/library/debian:trixie-slim
ARG YTDLP_VERSION=2026.12.12
# onedir build (yt-dlp_linux.zip): the onefile binary unpacks ~100 MB into /tmp
# on every run, which can take ~20 s per song on a slow single-CPU host
ARG YTDLP_SHA256=37490532c844b62736f0625b355ef7af7f9006ffc7a7fcb51a4a0edd07294367
ARG DENO_VERSION=v2.9.9
ARG DENO_SHA256=96d071a7efe3104f3aab665ea4cfd7be8268a9b0e1ecdb4648b0108da91dd909
RUN apt-get update && apt-get install -y --no-install-recommends \
      ca-certificates curl unzip ffmpeg libcurl4t64 libopus0 libssl3t64 libgfortran5 libgomp1 libstdc++6 \
    && curl -fsSL -o /tmp/yt-dlp.zip \
         "https://github.com/yt-dlp/yt-dlp/releases/download/${YTDLP_VERSION}/yt-dlp_linux.zip" \
    && echo "${YTDLP_SHA256}  /tmp/yt-dlp.zip" | sha256sum -c - \
    && unzip -q /tmp/yt-dlp.zip -d /opt/yt-dlp && rm /tmp/yt-dlp.zip \
    && ln -s /opt/yt-dlp/yt-dlp_linux /usr/local/bin/yt-dlp \
    && curl -fsSL -o /tmp/deno.zip \
         "https://github.com/denoland/deno/releases/download/${DENO_VERSION}/deno-x86_64-unknown-linux-gnu.zip" \
    && echo "${DENO_SHA256}  /tmp/deno.zip" | sha256sum -c - \
    && unzip -q /tmp/deno.zip -d /usr/local/bin && rm /tmp/deno.zip \
    && apt-get purge -y curl unzip && apt-get autoremove -y && rm -rf /var/lib/apt/lists/* \
    && useradd --uid 10001 --create-home --home-dir /home/tendrobot tendrobot \
    && mkdir -p /app/bin /app/lib /app/logs /app/CookieGoesHere && chown tendrobot:tendrobot /app/logs /app/CookieGoesHere
COPY --from=build /src/build/tendrobot /app/bin/tendrobot
COPY --from=dave /opt/dave/lib/libdave.so /app/lib/libdave.so
COPY third_party/libdave/licenses /app/licenses/libdave
WORKDIR /app
USER tendrobot
ENV NODE_ENV=production YTDLP_PATH=/usr/local/bin/yt-dlp HOME=/home/tendrobot
HEALTHCHECK --interval=30s --timeout=10s --start-period=40s --retries=3 \
  CMD sh -c 't=$(cat /tmp/bot-healthy 2>/dev/null || echo 0); now=$(($(date +%s%N)/1000000)); [ $((now - t)) -lt 60000 ]'
ENTRYPOINT ["/app/bin/tendrobot"]
