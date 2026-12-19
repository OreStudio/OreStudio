#!/usr/bin/env bash
# Remote side of `compass env deploy <host>` — runs ON the target WSL
# host, piped in via `ssh <host> bash -s` (REMOTE_ROOT and ROLE arrive as
# inline environment assignments on the ssh command line).
#
# This mirrors docker/run-pod.sh but for the sprint-24 Newton-proven
# networking model: Postgres is a native install on the WSL host
# (localhost:5433), unreachable through a pod's slirp4netns, so both
# containers run with --network=host — no pod object, no -p mappings,
# and the services container passes --user <uid>:<gid> explicitly (no
# pod to carry --userns=keep-id on).
#
# Layout on the remote host (mirrors the local checkout):
#   $REMOTE_ROOT/docker/.env                          per-host env profile
#   $REMOTE_ROOT/build/keys/nats/                     NATS client certs
#   $REMOTE_ROOT/build/keys/iam-rsa-private.pem       IAM JWT signing key
#   $REMOTE_ROOT/build/credentials/<service>/         vault credentials, per service
#   $REMOTE_ROOT/build/config/nats-<label>.conf       rendered NATS config
#
# The compute role owns one directory per environment, so several
# environments can share a compute host without touching each other:
#   $REMOTE_ROOT/compute/<label>/compute.env          compute-node config
#   $REMOTE_ROOT/compute/<label>/keys/                compute client certs
#   $REMOTE_ROOT/compute/<label>/work/replica_<n>/    per-wrapper scratch
#   $REMOTE_ROOT/compute/<label>/work/packages/       engine package cache
#   $REMOTE_ROOT/compute/<label>/log/                 wrapper logs
#
# ROLE=runtime (default): service-runtime + NATS sidecar containers.
# ROLE=compute: just the ores.compute.wrapper compute node, connecting
# outward to the serving environment's NATS core (partial environment).
# The compute role requires LABEL (the environment) to be passed in.
#
# Idempotent: containers are rm -f'd before recreate; re-running picks
# up a newly transferred image or env without manual cleanup.
set -euo pipefail

REMOTE_ROOT="${REMOTE_ROOT:?REMOTE_ROOT not set}"
ROLE="${ROLE:-runtime}"
IMAGE_TAG="${IMAGE_TAG:-local}"

echo "=== remote-run starting ==="
echo "  REMOTE_ROOT : $REMOTE_ROOT"
echo "  ROLE        : $ROLE"
echo "  IMAGE_TAG   : $IMAGE_TAG"
echo "  hostname    : $(hostname)"
echo "  whoami      : $(whoami)"
echo "  uid/gid     : $(id -u)/$(id -g)"

# Rootless podman under a non-login ssh shell may not inherit the user
# session's XDG_RUNTIME_DIR (the sprint-24 Newton session hit exactly
# this — see its dbus.socket notes). Set it defensively.
export XDG_RUNTIME_DIR="${XDG_RUNTIME_DIR:-/run/user/$(id -u)}"
echo "  XDG_RUNTIME_DIR: $XDG_RUNTIME_DIR"

cd "$REMOTE_ROOT"
echo "  cwd : $(pwd)"

if [[ "$ROLE" == "compute" ]]; then
    # One environment per directory under the remote compute root, and the
    # label arrives from compass env deploy rather than from the host's own
    # state: a co-hosted environment must not be able to re-point or
    # replace this one's wrappers by deploying later.
    label="${LABEL:?LABEL not set — run: compass env deploy <host> --role compute}"
    container="ores-compute-node-${label}"
    certs_volume="ores-nats-client-certs-${label}"
    compute_root="$REMOTE_ROOT/compute/$label"
    compute_env="$compute_root/compute.env"
    if [[ ! -f "$compute_env" ]]; then
        echo "Error: $compute_env not found — run: compass env deploy <host> --role compute" >&2
        exit 1
    fi
    # shellcheck disable=SC1091
    source "$compute_env"

    keys_dir="$compute_root/keys"
    work_dir="$compute_root/work"
    # One cache for this environment's wrappers on this host, so the first
    # wrapper to need an engine package downloads it and the others wait on
    # its lock file. The entries are keyed by app_version_id, which belongs
    # to the serving environment's database, so a cache shared between
    # environments could not deduplicate anything.
    package_dir="$work_dir/packages"
    image="localhost/ores-compute-wrapper:${IMAGE_TAG}"
    # One wrapper per core but one, so the host stays responsive.
    cores="$(nproc)"
    replicas="${ORES_COMPUTE_REPLICAS:-$(( cores > 1 ? cores - 1 : 1 ))}"
    tenant_id="${ORES_COMPUTE_WRAPPER_TENANT_ID:?compute env missing ORES_COMPUTE_WRAPPER_TENANT_ID}"
    http_base_url="${ORES_COMPUTE_WRAPPER_HTTP_BASE_URL:-}"

    echo "=== Staging compute client certs into volume '$certs_volume' ==="
    podman volume create "$certs_volume" >/dev/null 2>&1 || true
    volume_mountpoint="$(podman volume inspect "$certs_volume" --format '{{.Mountpoint}}')"
    cp -a "$keys_dir"/. "$volume_mountpoint"/
    # Owner-only: the wrapper container reads this volume as the same
    # uid that staged it (--user below), and the keys are the serving
    # environment's client private key + CA.
    chmod -R u+rwX,go-rwx "$volume_mountpoint"

    mkdir -p "$work_dir" "$package_dir"
    log_dir="$compute_root/log"
    mkdir -p "$log_dir"

    # The wrappers run as systemd user services built from Quadlet files, so
    # they restart after a crash and start again at boot (the user must have
    # lingering enabled, which `compass env deploy --setup-host` does).
    export DBUS_SESSION_BUS_ADDRESS="${DBUS_SESSION_BUS_ADDRESS:-unix:path=$XDG_RUNTIME_DIR/bus}"
    unit_dir="${XDG_CONFIG_HOME:-$HOME/.config}/containers/systemd"
    mkdir -p "$unit_dir"
    user_manager="$(systemctl --user is-system-running 2>&1 || true)"
    case "$user_manager" in
        running | degraded | starting) ;;
        *)
            echo "Error: the systemd user manager is not running for $(whoami) ($user_manager)." >&2
            echo "  Run: loginctl enable-linger $(whoami)  (as root), then retry." >&2
            exit 1
            ;;
    esac

    # Check what the new deploy needs before the old one is removed.
    if ! command -v python3 >/dev/null 2>&1; then
        echo "Error: python3 is required on this host to derive the wrapper host ids." >&2
        exit 1
    fi
    podman_version="$(podman --version | awk '{print $3}')"
    if [[ "$(printf '%s\n4.4\n' "$podman_version" | sort -V | head -n1)" != "4.4" ]]; then
        echo "Error: Quadlet needs podman 4.4 or later (this host: $podman_version)." >&2
        exit 1
    fi

    # A host that names an OpenCL device gives its card to the first wrapper
    # alone: each job loads its own program and data onto the card. The card is
    # checked here, so a host that may not open it keeps its running wrappers.
    opencl_device="${ORES_COMPUTE_OPENCL_DEVICE:-}"
    dev_root="${DEV_ROOT:-/dev}"
    opencl_vendors="${OPENCL_VENDORS:-/etc/OpenCL/vendors}"
    gpu_nodes=()
    driver_units=()
    gpu_image="$image"
    if [[ -n "$opencl_device" ]]; then
        # Mesa names its OpenCL platform rusticl, and its driver is in an image of its own.
        if [[ "$opencl_device" == OpenCL/rusticl/* ]]; then
            gpu_image="localhost/ores-compute-wrapper-mesa:${IMAGE_TAG}"
        fi
        shopt -s nullglob
        if [[ -e "$dev_root/dxg" ]]; then
            gpu_nodes=("$dev_root/dxg")
        elif [[ -e "$dev_root/nvidiactl" && "$opencl_device" != OpenCL/rusticl/* ]]; then
            gpu_nodes=("$dev_root"/nvidia[0-9]* "$dev_root/nvidiactl" "$dev_root/nvidia-uvm")
        else
            gpu_nodes=("$dev_root"/dri/renderD*)
        fi
        shopt -u nullglob
        if (( ${#gpu_nodes[@]} == 0 )); then
            echo "Error: this host names the OpenCL device '$opencl_device' and has no GPU under $dev_root." >&2
            echo "  Remove ORES_COMPUTE_OPENCL_DEVICE from its profile, or install the driver of the card." >&2
            exit 1
        fi
        for node in "${gpu_nodes[@]}"; do
            if [[ ! -e "$node" ]]; then
                echo "Error: $node does not exist, and the OpenCL device '$opencl_device' needs it." >&2
                echo "  Load the driver of the card, for example with: sudo nvidia-modprobe -u" >&2
                exit 1
            fi
            if [[ ! -r "$node" || ! -w "$node" ]]; then
                echo "Error: $(whoami) may not open $node, which the OpenCL device '$opencl_device' needs." >&2
                echo "  Run: sudo usermod -aG $(stat -c %G "$node") $(whoami)  then restart the host, and retry." >&2
                exit 1
            fi
        done
        # The driver of an NVIDIA card must match the kernel module of the host, so the
        # container takes the files of the host and never a copy of its own.
        if [[ "${gpu_nodes[0]}" == */nvidia[0-9]* ]]; then
            while read -r name path; do
                driver_units+=("Volume=$(readlink -f "$path"):/app/driver/$name:ro")
            done < <(PATH="$PATH:/usr/sbin:/sbin" ldconfig -p | awk '/x86-64/ &&
                $1 ~ /^lib(nvidia-opencl|cuda|nvidia-nvvm[0-9]*|nvidia-ptxjitcompiler|nvidia-gpucomp)\.so\.[0-9.]+$/ &&
                !seen[$1]++ {print $1, $NF}')
            if [[ "${driver_units[*]}" != *"/libnvidia-opencl.so.1:ro"* || ! -d "$opencl_vendors" ]]; then
                echo "Error: this host has no NVIDIA OpenCL library or no $opencl_vendors, which the OpenCL device '$opencl_device' needs." >&2
                echo "  Install it, for example with: sudo apt install nvidia-opencl-icd" >&2
                exit 1
            fi
        fi
    fi

    echo "=== Replacing $replicas compute node unit(s) '$container-N' ==="
    # Remove the units and containers of an earlier deploy, including a
    # single-container deploy from before replicas existed.
    systemctl --user stop "$container-[0-9]*.service" >/dev/null 2>&1 || true
    for old_unit in "$unit_dir/$container"-[0-9]*.container; do
        [[ -e "$old_unit" ]] && rm -f "$old_unit"
    done
    for old in $(podman ps -aq --filter "name=^${container}(-[0-9]+)?$" 2>/dev/null); do
        podman rm -f "$old" >/dev/null 2>&1 || true
    done

    extra_args=""
    if [[ -n "$http_base_url" ]]; then
        extra_args=" --http-base-url $http_base_url"
    fi
    run_uid="${ORES_REMOTE_USER:-$(id -u)}"
    run_gid="${ORES_REMOTE_GROUP:-$(id -g)}"
    # Rootless podman needs keep-id to map the deploying user into the
    # container. A rootful podman does not: keep-id would create a user
    # namespace that does not own the host network namespace, and crun then
    # cannot mount sysfs inside it.
    userns_unit="UserNS=keep-id"
    # The group that owns the card is a group of the deploying user. Only a
    # rootless podman can keep groups, and root opens the card without them.
    groups_unit=$'\n'"PodmanArgs=--group-add=keep-groups"
    if [[ "$(podman info --format '{{.Host.Security.Rootless}}')" != "true" ]]; then
        userns_unit=""
        groups_unit=""
    fi
    gpu_unit=""
    if (( ${#gpu_nodes[@]} > 0 )); then
        gpu_unit="$(printf 'AddDevice=%s\n' "${gpu_nodes[@]}")$groups_unit"
        if [[ "${gpu_nodes[0]}" == */dxg ]]; then
            # WSL keeps the driver's libraries here, and the loader does not look there.
            gpu_unit+=$'\n'"Volume=/usr/lib/wsl:/usr/lib/wsl:ro"
            gpu_unit+=$'\n'"Environment=LD_LIBRARY_PATH=/app/lib:/app/opencl:/usr/lib/wsl/lib"
        fi
        if (( ${#driver_units[@]} > 0 )); then
            gpu_unit+=$'\n'"$(printf '%s\n' "${driver_units[@]}")"
            gpu_unit+=$'\n'"Volume=$opencl_vendors:/etc/OpenCL/vendors:ro"
            gpu_unit+=$'\n'"Environment=LD_LIBRARY_PATH=/app/lib:/app/driver"
        fi
    fi
    # systemd expands these characters inside the quotes of Exec=.
    opencl_arg="${opencl_device//\\/\\\\}"
    opencl_arg="${opencl_arg//%/%%}"
    opencl_arg="${opencl_arg//\$/\$\$}"
    node_name="$(hostname)"
    units=()
    for replica in $(seq 1 "$replicas"); do
        # Same derivation as the local services: UUID v5 of "<hostname>:<replica>".
        host_id="$(python3 -c 'import sys,uuid; print(uuid.uuid5(uuid.UUID("6ba7b810-9dad-11d1-80b4-00c04fd430c8"), sys.argv[1]))' "$node_name:$replica")"
        # Named for what it is: the work directory belongs to one wrapper
        # replica, and a bare number gives a reader nothing to go on.
        replica_dir="$work_dir/replica_$replica"
        mkdir -p "$replica_dir"
        replica_gpu_unit=""
        replica_gpu_args=""
        replica_image="$image"
        if (( replica == 1 )) && [[ -n "$gpu_unit" ]]; then
            replica_gpu_unit="$gpu_unit"
            replica_image="$gpu_image"
            replica_gpu_args=" --opencl-device \"$opencl_arg\""
        fi
        cat > "$unit_dir/$container-$replica.container" <<UNIT
[Unit]
Description=ORE Studio compute wrapper $replica ($label)
StartLimitIntervalSec=0

[Container]
Image=$replica_image
ContainerName=$container-$replica
Network=host
$userns_unit
User=$run_uid
Group=$run_gid
EnvironmentFile=$compute_env
Volume=$certs_volume:$keys_dir:ro
Volume=$work_dir:$work_dir:rw
Volume=$log_dir:/app/log:rw
$replica_gpu_unit
Exec=--log-enabled --log-level info --log-to-console --log-directory ../log --log-filename ores.compute.wrapper --log-replica-index $((replica - 1)) --host-id $host_id --tenant-id $tenant_id --work-dir $replica_dir --package-dir $package_dir$extra_args$replica_gpu_args

[Service]
Restart=always
RestartSec=10

[Install]
WantedBy=default.target
UNIT
        units+=("$container-$replica.service")
    done

    systemctl --user daemon-reload
    # A unit that systemd cannot see means the Quadlet generator is missing
    # (podman older than 4.4) or the file is malformed.
    if ! systemctl --user cat "${units[0]}" >/dev/null 2>&1; then
        echo "Error: systemd did not generate ${units[0]} from $unit_dir." >&2
        echo "  Quadlet needs podman 4.4 or later (this host: $(podman --version))." >&2
        exit 1
    fi
    systemctl --user start "${units[@]}"

    echo
    echo "$replicas compute node(s) started as '$container-N' (NATS: $ORES_COMPUTE_WRAPPER_NATS_URL)."
    echo "  Units: systemctl --user status $container-1.service (restart on failure, start at boot)"
    echo "  Logs : $log_dir/*.log (podman logs -f $container-1 for stdout)"
    echo "  Stop : compass env deploy <host> --role compute --stop"
    exit 0
fi

# --- Runtime role: per-service containers + NATS sidecar -------------------

env_file="$REMOTE_ROOT/docker/.env"
if [[ ! -f "$env_file" ]]; then
    echo "Error: $env_file not found on remote — run: compass env deploy <host>" >&2
    exit 1
fi
# shellcheck disable=SC1091
source "$env_file"

label="${ORES_CHECKOUT_LABEL:-ores}"
nats_container="ores-nats-${label}"
nats_image="localhost/ores-nats:${IMAGE_TAG}"
certs_volume="ores-nats-client-certs-${label}"
keys_dir="$REMOTE_ROOT/build/keys/nats"
nats_config="$REMOTE_ROOT/build/config/nats-${label}.conf"
nats_store_dir="${ORES_NATS_STORE_DIR:?ORES_NATS_STORE_DIR not set in remote env — re-run compass env deploy}"
jwt_key_file="$REMOTE_ROOT/build/keys/iam-rsa-private.pem"
credentials_dir="$REMOTE_ROOT/build/credentials"
log_dir="$REMOTE_ROOT/build/output/$ORES_PRESET/publish/log"
mkdir -p "$log_dir"
# Storage work dir.  /app/storage in the images is a 0755 placeholder
# (buildah normalizes COPY dir modes — see service-base.Dockerfile), so
# the writable storage dir is host-owned and bind-mounted, like /app/log.
storage_dir="$REMOTE_ROOT/build/output/$ORES_PRESET/publish/storage"
mkdir -p "$storage_dir"
# ORE service per-import work dir — same host-owned pattern; the env
# profile points ORES_ORE_SERVICE_WORK_DIR at ../var/ore-service/work
# (resolved against WORKDIR /app/bin → /app/var/ore-service/work), and
# that path does not exist writable in the image, so mount it here.
ore_work_dir="$REMOTE_ROOT/build/output/$ORES_PRESET/publish/ore-service-work"
mkdir -p "$ore_work_dir"

if [[ ! -f "$nats_config" ]]; then
    echo "Error: $nats_config not found on remote" >&2
    exit 1
fi
if [[ ! -d "$keys_dir" ]]; then
    echo "Error: $keys_dir not found on remote" >&2
    exit 1
fi

echo "=== Staging NATS client certs into volume '$certs_volume' ==="
podman volume create "$certs_volume" >/dev/null 2>&1 || true
volume_mountpoint="$(podman volume inspect "$certs_volume" --format '{{.Mountpoint}}')"
cp -a "$keys_dir"/. "$volume_mountpoint"/
chmod -R u+rwX,go-rwx "$volume_mountpoint"

mkdir -p "$nats_store_dir"

# The fleet's services dial the pooler, not PostgreSQL direct, so it is part of
# the deploy and starts before them. It mirrors the Quadlet unit: the same
# image, host networking, and the configuration directory `compass env deploy`
# stages.
pooler_enabled="${ORES_DB_POOLER_ENABLED:-0}"
pooler_container="ores-pgbouncer-${label}"
pooler_image="localhost/ores-pgbouncer:${IMAGE_TAG}"
pooler_config="$REMOTE_ROOT/build/config/pooler"
pooler_port="${ORES_DB_POOLER_PORT:-6432}"
if [[ "$pooler_enabled" == "1" && ! -f "$pooler_config/pgbouncer.ini" ]]; then
    echo "Error: $pooler_config/pgbouncer.ini not found on remote — run: compass env deploy <host>" >&2
    exit 1
fi

# Rootless podman needs keep-id to map the deploying user into the container.
# A rootful podman does not: keep-id would create a user namespace that does
# not own the host network namespace, and crun then cannot mount sysfs inside
# it ("mount sysfs to sys: Operation not permitted").
userns_args=()
if [[ "$(podman info --format '{{.Host.Security.Rootless}}')" == "true" ]]; then
    userns_args=(--userns=keep-id)
fi

# Every image the deploy needs must already be on this host. A deploy that
# removes the running fleet and only then discovers a missing image leaves the
# environment down, so the check comes before anything is stopped.
required_images=("localhost/ores-nats:${IMAGE_TAG}")
if [[ "$pooler_enabled" == "1" ]]; then
    required_images+=("$pooler_image")
fi
for svc in $SERVICES; do
    required_images+=("localhost/${svc}:${IMAGE_TAG}")
done
missing_images=()
for img in "${required_images[@]}"; do
    podman image exists "$img" || missing_images+=("$img")
done
if (( ${#missing_images[@]} > 0 )); then
    echo "Error: ${#missing_images[@]} image(s) missing on this host:" >&2
    printf '  - %s\n' "${missing_images[@]}" >&2
    echo "Nothing was stopped. Pull them first:" >&2
    echo "  compass env deploy <host> --pull" >&2
    exit 1
fi
echo "  Images: ${#required_images[@]} present"

echo "=== Stopping old containers ==="
# Scoped to this label (ores-nats-<label>, ores-<svc-dashed>-<label>) so a
# shared host's other environments' containers are left alone -- same
# filter as remote-stop.sh.
for c in $(podman ps -aq --filter "name=ores-.*-${label}" 2>/dev/null); do
    podman rm -f "$c" >/dev/null 2>&1 || true
done

if [[ "$pooler_enabled" == "1" ]]; then
    echo "=== Starting transaction pooler ($pooler_image) on port $pooler_port ==="
    pooler_cid=$(podman run -d --network=host --name "$pooler_container" \
        --env-file "$env_file" \
        -v "$pooler_config:/etc/pgbouncer:ro" \
        "$pooler_image")
    echo "  Pooler container ID : $pooler_cid"

    # Nothing starts before the port accepts a connection: a service that
    # cannot reach its database exits during startup.
    pooler_ready=0
    for attempt in $(seq 1 20); do
        if (exec 3<>"/dev/tcp/127.0.0.1/$pooler_port") 2>/dev/null; then
            pooler_ready=1
            break
        fi
        sleep 0.5
    done
    if [[ "$pooler_ready" != "1" ]]; then
        echo "Error: the pooler did not accept a connection on 127.0.0.1:$pooler_port" >&2
        podman logs "$pooler_container" >&2 || true
        exit 1
    fi
    echo "  Pooler ready on 127.0.0.1:$pooler_port"
fi

echo "=== Starting NATS sidecar ($nats_image) ==="
nats_cid=$(podman run -d --rm --network=host --name "$nats_container" \
    -v "$nats_config:$nats_config:ro" \
    -v "$keys_dir:$keys_dir:ro" \
    -v "$nats_store_dir:$nats_store_dir:rw" \
    "$nats_image" --config "$nats_config")
echo "  NATS container ID : $nats_cid"

# SERVICES is a space-separated list from env_deploy.py (_runtime_services).
SERVICES="${SERVICES:-}"
if [[ -z "$SERVICES" ]]; then
    echo "Error: SERVICES not set — env_deploy.py should pass the service list" >&2
    exit 1
fi

running=0
failed=0
for svc in $SERVICES; do
    container="ores-${svc//./-}-${label}"
    image="localhost/${svc}:${IMAGE_TAG}"
    tls_cert="$keys_dir/${svc}.crt"
    tls_key="$keys_dir/${svc}.key"

    # Only IAM needs the JWT signing key.
    jwt_args=()
    if [[ "$svc" == "ores.iam.service" && -f "$jwt_key_file" ]]; then
        jwt_args=(--env "ORES_IAM_SERVICE_JWT_PRIVATE_KEY=$(cat "$jwt_key_file")")
    fi

    # The vault material the service reads from CREDENTIALS_DIRECTORY, staged
    # per service by compass env deploy under the names a systemd unit is given.
    credential_args=()
    service_credentials="$credentials_dir/$svc"
    if [[ -d "$service_credentials" ]]; then
        credential_args=(-v "$service_credentials:/run/credentials/ores:ro"
                         --env CREDENTIALS_DIRECTORY=/run/credentials/ores)
        if [[ -f "$service_credentials.env" ]]; then
            credential_args+=(--env-file "$service_credentials.env")
        fi
    fi

    echo -n "  $svc ... "
    cid=$(podman run -d --network=host "${userns_args[@]}" \
        --name "$container" \
        --user "${ORES_REMOTE_USER:-$(id -u)}:${ORES_REMOTE_GROUP:-$(id -g)}" \
        --env-file "$env_file" \
        "${credential_args[@]}" \
        "${jwt_args[@]}" \
        -v "$certs_volume:$keys_dir:ro" \
        -v "$log_dir:/app/log:rw" \
        -v "$storage_dir:/app/storage:rw" \
        -v "$ore_work_dir:/app/var/ore-service/work:rw" \
        "$image" \
        --log-enabled --log-level info --log-to-console \
        --log-directory ../log --log-filename "$svc" --log-replica-index 0 \
        --nats-tls-ca "$keys_dir/ca.crt" \
        --nats-tls-cert "$tls_cert" \
        --nats-tls-key "$tls_key" \
        2>/dev/null) || true
    if [[ -n "$cid" ]]; then
        echo "running ($cid)"
        # ((running++)) would return the pre-increment value (0 on the
        # first service) and kill the script under `set -e` — use += so
        # the expression value is the new, always-nonzero count.
        ((running += 1))
    else
        echo "FAILED"
        ((failed += 1))
    fi
done

echo
echo "=== ${ROLE} containers started: ${running} running, ${failed} failed ==="
echo "  Logs (NATS) : podman logs -f $nats_container"
echo "  Logs        : $log_dir/*.log"
echo "  Stop        : compass env deploy <host> --stop"

echo "=== Waiting for healthcheck (5s) ==="
sleep 5
not_running=()
echo
echo "=== Runtime report ==="
printf '  %-32s %s\n' "ores-nats" "$(podman ps --filter "name=$nats_container" --format '{{.Status}}' | head -1 || echo MISSING)"
if [[ "$pooler_enabled" == "1" ]]; then
    pooler_status=$(podman ps --filter "name=$pooler_container" --format '{{.Status}}' 2>/dev/null | head -1)
    if [[ -n "$pooler_status" ]]; then
        printf '  %-32s %s\n' "ores-pgbouncer" "$pooler_status"
    else
        printf '  %-32s %s\n' "ores-pgbouncer" "MISSING (podman logs $pooler_container)"
        not_running+=("ores-pgbouncer")
    fi
fi
for svc in $SERVICES; do
    container="ores-${svc//./-}-${label}"
    status=$(podman ps --filter "name=$container" --format '{{.Status}}' 2>/dev/null | head -1)
    if [[ -n "$status" ]]; then
        printf '  %-32s %s\n' "$svc" "$status"
    else
        printf '  %-32s %s\n' "$svc" "MISSING (podman logs $container)"
        not_running+=("$svc")
    fi
done

echo
if (( ${#not_running[@]} > 0 )); then
    echo "=== Deploy incomplete: ${#not_running[@]} container(s) not running ===" >&2
    printf '  - %s\n' "${not_running[@]}" >&2
    exit 1
fi
echo "=== Deploy complete: every container is running ==="
