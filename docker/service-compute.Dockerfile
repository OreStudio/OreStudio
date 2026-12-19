# Compute-wrapper image.
#
# The wrapper is a single binary, so its image is the shared library image
# plus that binary: the libraries it loads are the same ones the services
# load, and a separate copy of them would only exist to be updated twice.
#
# Built with:
#   podman build --format docker \
#     --build-arg SERVICE_NAME=ores.compute.wrapper \
#     -t localhost/ores-compute-wrapper:local \
#     -t localhost/ores-compute-wrapper:<tag> \
#     -f docker/service-compute.Dockerfile .

ARG BASE_IMAGE=localhost/ores-service-libs
ARG BASE_TAG=local

FROM debian:trixie-slim AS opencl
RUN apt-get update && apt-get install -y --no-install-recommends ocl-icd-libopencl1 \
    && rm -rf /var/lib/apt/lists/*

FROM ${BASE_IMAGE}:${BASE_TAG}

# The OpenCL loader. A GPU build of ORE does not start without it, and it finds
# the driver of the card through /etc/OpenCL/vendors. The image holds no driver:
# the one of an NVIDIA card comes from the host, and service-compute-mesa.Dockerfile
# adds the one of an AMD or an Intel card.
COPY --from=opencl /usr/lib/x86_64-linux-gnu/libOpenCL.so.1 /app/lib/

ARG SERVICE_NAME=ores.compute.wrapper

# The wrapper binary, its build record and the entrypoint symlink, staged
# by library_partition.stage_for_build().
COPY build/docker-stage/services/${SERVICE_NAME}/bin/ /app/bin/

ENTRYPOINT ["./entrypoint"]
