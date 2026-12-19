# Compute-wrapper image for an AMD or an Intel card.
#
# The compute-wrapper image plus Mesa's OpenCL driver, rusticl. It is an image of
# its own because the driver and its compiler are larger than the wrapper, and a
# node with no card needs neither.
#
# Built with:
#   podman build --format docker \
#     -t localhost/ores-compute-wrapper-mesa:local \
#     -t localhost/ores-compute-wrapper-mesa:<tag> \
#     -f docker/service-compute-mesa.Dockerfile .

ARG BASE_IMAGE=localhost/ores-compute-wrapper
ARG BASE_TAG=local

FROM debian:trixie-slim AS mesa
RUN apt-get update && apt-get install -y --no-install-recommends mesa-opencl-icd \
    && rm -rf /var/lib/apt/lists/*
# ldd does not name all that rusticl needs: it loads the driver of the card from
# gallium-pipe, and its compiler reads the files of clang and libclc, each at a
# fixed path. The C and C++ runtimes stay out, because the base image has newer ones.
RUN set -eu; lib=/usr/lib/x86_64-linux-gnu; mkdir -p /out/app/opencl "/out$lib/gallium-pipe"; \
    cp -L "$lib/libRusticlOpenCL.so.1" /out/app/opencl/; \
    cp "$lib"/gallium-pipe/pipe_radeonsi.so "$lib"/gallium-pipe/pipe_iris.so \
       "$lib"/gallium-pipe/pipe_swrast.so "/out$lib/gallium-pipe/"; \
    ldd /out/app/opencl/*.so.1 "/out$lib"/gallium-pipe/*.so | awk '$2 == "=>" {print $3}' | sort -u \
        | grep -vE '/(libc|libm|libdl|libpthread|librt|libgcc_s|libstdc\+\+)\.so' \
        | xargs -I{} cp -L {} /out/app/opencl/; \
    cp -a --parents /etc/OpenCL/vendors /usr/share/libdrm /usr/lib/clc/spirv* \
        /usr/lib/clang /usr/lib/llvm-*/lib/clang/*/include /out/

FROM ${BASE_IMAGE}:${BASE_TAG}
COPY --from=mesa /out/ /
ENV LD_LIBRARY_PATH=/app/lib:/app/opencl
# Mesa offers a card to OpenCL only when its driver is named here.
ENV RUSTICL_ENABLE=radeonsi,iris
