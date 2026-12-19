"""compass env deploy — build, stage, transfer, and deploy the ORE Studio
service runtime (or a compute node) to a named remote WSL host over SSH.

Replaces the manual podman build / save / ssh ... podman load / remote
run-pod.sh sequence used to deploy to Newton in sprint 24 (see the
offload-services-to-wsl-host story). Two deployment roles:

- runtime (default): the full service-runtime + NATS containers, run
  with --network=host (Postgres is native on the WSL host).
- compute: a *partial* environment — just the ores.compute.wrapper
  compute node, connecting outward to the serving environment's NATS
  core. No NATS server, no Postgres, no service set.

Image architecture
------------------
Instead of building N near-identical ~2.5 GB images (one per service,
differing only in the entrypoint symlink), the runtime role uses a
base + libraries + service model::

    ores-service-base (once, tens of MB on wire)
        The healthcheck probe and empty log/run/storage directories.
        Built from docker/service-base.Dockerfile.

    ores-service-libs (once, every library a service loads)
        Every shared library any service needs, so a library that eleven
        services load is transferred once.  Built from
        docker/service-libs.Dockerfile.

    Per-service images (N images, a few MB each on wire)
        Just the service binary, its build record and an entrypoint
        symlink.  FROM ores-service-libs.
        Built from docker/service-runtime.Dockerfile.

Binaries are stripped on the host (by stage-runtime.sh) BEFORE podman
sees them — no in-container strip stage, no redundant COPY of
unstripped data into the build context.

Transfer: an image is copied with the standard `podman image scp IMAGE
HOST::`, which writes no staging file; per-service images are scp'd as raw
files and built remotely on top of the already-loaded library image.  Nothing a deploy
writes on this machine is shared with a deploy to another host, so several
hosts can be deployed at the same time: name them all, as in
`compass env deploy newton laptop simba --role compute`.

Hosts are registered as named env files, .env.<host> at the repo root —
the host-registry concept compass already has (`compass ... --env
<host>` resolves to the same file, see how-do-i-use-named-env-files).
The profile is derived from docker/.env and gitignored (it carries the
same secrets). The remote-side run/stop logic lives in
docker/remote-run.sh and docker/remote-stop.sh, piped to the host via
`ssh <host> bash -s`.
"""

import argparse
import hashlib
import os
import re
import shlex
import shutil
import subprocess
import sys
from pathlib import Path

# Defaults used when the per-host profile does not override them.
DEFAULT_REMOTE_ROOT = "~/ores-deploy"
# PostgreSQL's own default. A host that keeps its database elsewhere says so in
# its profile, and only then does the profile carry a PGPORT.
DEFAULT_REMOTE_DB_PORT = "5432"

# Image names — keep in sync with image_build.py (single source of truth).
IMAGE_NATS = "localhost/ores-nats"
IMAGE_PGBOUNCER = "localhost/ores-pgbouncer"
IMAGE_COMPUTE = "localhost/ores-compute-wrapper"
IMAGE_COMPUTE_MESA = "localhost/ores-compute-wrapper-mesa"
IMAGE_BASE = "localhost/ores-service-base"
IMAGE_LIBS = "localhost/ores-service-libs"

_COMPUTE_REQUIRED = (
    "ORES_COMPUTE_TENANT_ID",
    "ORES_COMPUTE_NATS_URL",
    "ORES_COMPUTE_NATS_SUBJECT_PREFIX",
    "ORES_COMPUTE_NATS_WIRE_FORMAT",
    "ORES_COMPUTE_NATS_TLS_CA",
    "ORES_COMPUTE_NATS_TLS_CERT",
    "ORES_COMPUTE_NATS_TLS_KEY",
)


def _read_env(path: Path) -> dict:
    """Parse KEY=VALUE lines, stripping one pair of surrounding double
    quotes (docker/.env uses KEY="value" for values with escaped \n)."""
    result = {}
    try:
        text = path.read_text(encoding="utf-8")
    except FileNotFoundError:
        return result
    for line in text.splitlines():
        line = line.strip()
        if not line or line.startswith("#") or "=" not in line:
            continue
        key, _, value = line.partition("=")
        key = key.strip()
        if not re.match(r"^[A-Za-z_][A-Za-z0-9_]*$", key):
            continue
        value = value.strip()
        if len(value) >= 2 and value.startswith('"') and value.endswith('"'):
            value = value[1:-1]
        result[key] = value
    return result


def _run(cmd, project_root, check=True, **kwargs):
    """Run a local command from the project root, inheriting stdio."""
    return subprocess.run(cmd, cwd=project_root, check=check, **kwargs)


def _ssh(host, command, input_text=None, check=False, capture=True,
         **kwargs):
    """Run a command on the remote host; returns the CompletedProcess.

    Queries (HOME, reachability) capture output; script executions pass
    capture=False so their progress streams to the terminal.
    """
    if capture:
        kwargs.setdefault("capture_output", True)
    return subprocess.run(
        ["ssh", host, command],
        input=input_text,
        text=True,
        check=check,
        **kwargs,
    )


def _remote_script(host, script_text, env_vars):
    """Pipe a script to the remote host via `ssh <host> bash -s`, with
    the given variables as inline assignments on the command line."""
    assignments = " ".join(
        f"{k}={shlex.quote(str(v))}" for k, v in env_vars.items())
    print(f"  Piping remote script ({len(script_text)} bytes) to {host}")
    if env_vars:
        print(f"    Env vars: {' '.join(sorted(env_vars.keys()))}")
    cmd = f"{assignments} bash -s" if assignments else "bash -s"
    return _ssh(host, cmd, input_text=script_text, check=True,
                capture=False)


def _remote_root(host, root_value):
    """Expand a ~-prefixed remote root to the remote HOME (queried)."""
    if not root_value.startswith("~"):
        return root_value
    result = _ssh(host, "printf %s \"$HOME\"")
    home = (result.stdout or "").strip()
    if not home:
        raise RuntimeError(f"cannot resolve remote HOME via ssh {host}")
    return home + root_value[1:]


def _profile_path(project_root, host):
    # The named-env-file registry: `compass ... --env <host>` resolves to
    # the same file (see compass.py's _resolve_env_file).
    return project_root / f".env.{host}"


def _label(env: dict, project_root: Path) -> str:
    return env.get("ORES_CHECKOUT_LABEL", project_root.name)


def _version_tag(project_root: Path) -> str:
    """Return a short version-commit tag for container images (e.g.
    '0.0.25-ca621ac6d'). The version is read from CMakeLists.txt; the
    commit from `git rev-parse --short HEAD`."""
    cmake = project_root / "CMakeLists.txt"
    version = "0.0.0"
    if cmake.is_file():
        text = cmake.read_text(encoding="utf-8")
        m = re.search(r'project\(\s*OreStudio\s+VERSION\s+(\S+)\s', text)
        if m:
            version = m.group(1)
    result = subprocess.run(
        ["git", "rev-parse", "--short", "HEAD"],
        cwd=project_root, capture_output=True, text=True)
    commit = result.stdout.strip() if result.returncode == 0 else "unknown"
    return f"{version}-{commit}"


def _runtime_services(project_root: Path) -> list:
    """Enabled services that have a container image to transfer.

    Delegates to image_build so the set transferred and the set built
    cannot drift apart.
    """
    import image_build  # noqa: PLC0415
    return image_build.runtime_services(project_root)


# --- Profile generation ---------------------------------------------------

def _strip_quotes(line: str) -> str:
    m = re.match(r'^([A-Za-z_][A-Za-z0-9_]*)=(.*)$', line)
    if not m:
        return line
    key, value = m.group(1), m.group(2)
    if len(value) >= 2 and value.startswith('"') and value.endswith('"'):
        inner = value[1:-1]
        if re.search(r"\s", inner):
            # Keep the quotes when the inner value contains whitespace: the
            # profile doubles as a bash-sourced env file on the remote
            # (remote-run.sh `source`s it), and an unquoted value with
            # spaces would be executed as a command ("PRIVATE: command not
            # found"). podman's --env-file passes the quotes through
            # literally, but the only such value in practice — the IAM JWT
            # PEM — is overridden via --env from the real PEM file on the
            # remote side, so keeping the quotes is safe for both consumers.
            return line
        return f"{key}={inner}"
    # If the value is unquoted but contains whitespace (e.g. the JWT PEM
    # in docker/.env, whose header "-----BEGIN PRIVATE KEY-----" has
    # spaces), add quotes so that bash sourcing does not interpret the
    # spaces as command separators.
    if re.search(r"\s", value):
        return f'{key}="{value}"'
    return line


def _generate_profile(project_root, profile_path, src_env_path, host,
                      remote_root, remote_db_port):
    """Derive the .env.<host> profile from docker/.env using the
    sprint-24 Newton session's rewrites: every *_DB_PORT matching the
    local ORES_DB_PORT becomes the remote port, and every absolute path
    under the checkout becomes $REMOTE_ROOT (the remote host has no
    checkout of this repo). The remote configuration block is appended
    with the values in effect, so the file is inspectable/editable and
    self-contained — and usable by every other command via `--env
    <host>`."""
    src = src_env_path.read_text(encoding="utf-8")
    local_db_port = _read_env(src_env_path).get("ORES_DB_PORT", "5432")
    project_root_s = str(project_root)

    out = []
    for line in src.splitlines():
        # This names the card of the local host, and ORE crashes on a card it cannot find.
        if line.startswith("ORES_COMPUTE_OPENCL_DEVICE="):
            continue
        line = _strip_quotes(line)
        if "=" in line and not line.startswith("#"):
            key, _, value = line.partition("=")
            if ((key == "PGPORT" or key.endswith("_DB_PORT"))
                    and value == local_db_port
                    and remote_db_port != local_db_port):
                line = f"{key}={remote_db_port}"
        if project_root_s in line:
            line = line.replace(project_root_s, remote_root)
        out.append(line)

    # PGPORT is libpq's own env var (psql, and every libpq-based client,
    # read it natively); the source .env only carries it when the DB
    # already lives off 5432 (see env_init.py). The remote profile must
    # carry it whenever the remote Postgres is off the default port —
    # this is what makes `compass db recreate -y -k --env <host>` target
    # the remote DB.
    if remote_db_port != "5432" and not any(
            line.startswith("PGPORT=") for line in out):
        out.append(f"PGPORT={remote_db_port}")

    out.extend([
        "",
        "# ---------------------------------------------------------------------------",
        "# Remote host configuration (read by `compass env deploy <host>`)",
        "# ---------------------------------------------------------------------------",
        f"ORES_REMOTE_HOST={host}",
        f"ORES_REMOTE_ROOT={remote_root}",
        f"ORES_REMOTE_DB_PORT={remote_db_port}",
    ])
    profile_path.write_text("\n".join(out) + "\n", encoding="utf-8")
    print(f"  Wrote host profile: {profile_path}")
    print("  (inspect and adjust ORES_REMOTE_HOST / ORES_REMOTE_ROOT before re-running)")


# --- Per-host staging -----------------------------------------------------

def _host_stage(project_root, host):
    """The staging directory of one remote host.

    Deploys to two hosts can run at the same time, so nothing a deploy writes may be shared:
    the compute env file differs for each host (its replica count, its node), and an image
    tarball written by two saves of one image is refused by podman. Each host stages under
    its own directory.
    """
    # Two hosts that differ only in a character the name drops must not share a stage, so a
    # short digest of the host as written ends the name.
    digest = hashlib.sha256(host.encode("utf-8")).hexdigest()[:8]
    safe = re.sub(r"[^A-Za-z0-9_.-]", "_", host) + "-" + digest
    stage = project_root / "build" / "docker-stage" / "hosts" / safe
    stage.mkdir(parents=True, exist_ok=True)
    return stage


# --- Compute-node config --------------------------------------------------

def _compute_label(profile_env, project_root):
    """The name this environment's compute deployment owns on the host.

    It is the directory under the remote compute root, so every caller
    must agree on it: deploy, transfer and stop all name one environment.
    """
    return profile_env.get("ORES_COMPUTE_LABEL",
                           _label(profile_env, project_root))


def _write_compute_env(project_root, profile_env, label, remote_root, host):
    """Build the compute node's env file (app-prefixed
    ORES_COMPUTE_WRAPPER_NATS_* block — the wrapper parser reads its env
    via make_mapper("COMPUTE_WRAPPER"), and the TLS trio is deliberately
    not in the shared-domain fallback, so it must be app-prefixed) and
    stage the serving environment's client certs. Returns (env_path,
    keys_stage_dir)."""
    stage = _host_stage(project_root, host)

    # The remote compute root is per environment, not per host: co-hosted
    # environments each own compute/<label>/, so one deploy cannot rename
    # or re-point the other's wrappers. The staging tree mirrors that
    # layout, so a recursive scp into the remote compute/ parent lands on
    # compute/<label>/ as compute.env and remote-run.sh expect.
    keys_stage = stage / label / "keys"
    keys_stage.mkdir(parents=True, exist_ok=True)
    tls_bases = {}
    for tls in ("CA", "CERT", "KEY"):
        src = Path(profile_env[f"ORES_COMPUTE_NATS_TLS_{tls}"])
        if not src.is_file():
            raise RuntimeError(
                f"compute TLS file not found: {src} "
                "(set ORES_COMPUTE_NATS_TLS_{tls} in the host profile)")
        base = src.name
        (keys_stage / base).write_bytes(src.read_bytes())
        tls_bases[tls] = base

    env_path = stage / label / "compute.env"
    lines = [
        f"ORES_COMPUTE_WRAPPER_NATS_URL={profile_env['ORES_COMPUTE_NATS_URL']}",
        f"ORES_COMPUTE_WRAPPER_NATS_SUBJECT_PREFIX={profile_env['ORES_COMPUTE_NATS_SUBJECT_PREFIX']}",
        f"ORES_COMPUTE_WRAPPER_NATS_WIRE_FORMAT={profile_env['ORES_COMPUTE_NATS_WIRE_FORMAT']}",
        f"ORES_COMPUTE_WRAPPER_NATS_TLS_CA={remote_root}/compute/{label}/keys/{tls_bases['CA']}",
        f"ORES_COMPUTE_WRAPPER_NATS_TLS_CERT={remote_root}/compute/{label}/keys/{tls_bases['CERT']}",
        f"ORES_COMPUTE_WRAPPER_NATS_TLS_KEY={remote_root}/compute/{label}/keys/{tls_bases['KEY']}",
        f"ORES_COMPUTE_WRAPPER_TENANT_ID={profile_env['ORES_COMPUTE_TENANT_ID']}",
        f"ORES_COMPUTE_LABEL={label}",
    ]
    # Unset, the host runs one wrapper per core but one.
    if profile_env.get("ORES_COMPUTE_REPLICAS"):
        lines.append(f"ORES_COMPUTE_REPLICAS={profile_env['ORES_COMPUTE_REPLICAS']}")
    if profile_env.get("ORES_COMPUTE_HTTP_BASE_URL"):
        lines.append(
            f"ORES_COMPUTE_WRAPPER_HTTP_BASE_URL={profile_env['ORES_COMPUTE_HTTP_BASE_URL']}")
    if profile_env.get("ORES_COMPUTE_OPENCL_DEVICE"):
        # The remote script sources this file, and the name of a card has spaces.
        lines.append("ORES_COMPUTE_OPENCL_DEVICE="
                     + shlex.quote(profile_env["ORES_COMPUTE_OPENCL_DEVICE"]))
    env_path.write_text("\n".join(lines) + "\n", encoding="utf-8")
    print(f"  Wrote compute env: {env_path}")
    return env_path, keys_stage


def _needs_mesa(profile_env):
    """Whether the card of the host takes Mesa's OpenCL driver.

    Mesa names its OpenCL platform rusticl, so the name of the device says it.
    docker/remote-run.sh reads the name in the same way.
    """
    return profile_env.get("ORES_COMPUTE_OPENCL_DEVICE", "").startswith(
        "OpenCL/rusticl/")


# --- Transfer helpers -----------------------------------------------------

def _stream_images(project_root, host, images):
    """Transfer images to the remote host.

    Two-phase strategy (base + libraries + service model):
    1. Base and library images: save → gzip → scp → remote load (once).
    2. Per-service images: scp staging dirs + build remotely on top of
       the already-loaded library image (each is just the binary — a few
       MB — not a full image tarball).
    """
    remote_tmp = f"/tmp/ores-deploy-{host}"

    # Separate the base and library images from the per-service images and
    # the standalone ones (NATS, compute-wrapper — not part of the model).
    base_images = [i for i in images if "ores-service-base" in i]
    libs_images = [i for i in images if "ores-service-libs" in i]
    nats_images = [i for i in images if "ores-nats" in i]
    pgbouncer_images = [i for i in images if "ores-pgbouncer" in i]
    compute_images = [i for i in images if "ores-compute-wrapper" in i]
    # Everything else is a per-service image (localhost/<service_name>).
    overlay_images = [i for i in images
                      if i not in base_images + libs_images
                      + nats_images + pgbouncer_images
                      + compute_images]

    # -- Phase 1: Transfer base and library images (once) -----------------
    for img in base_images + libs_images:
        _transfer_one_image(project_root, host, img)

    # -- Phase 2: Transfer standalone images (NATS, compute) --------------
    for img in nats_images + pgbouncer_images + compute_images:
        _transfer_one_image(project_root, host, img)

    # -- Phase 3: Remote-build per-service overlays -----------------------
    if overlay_images:
        tag = _version_tag(project_root)
        services_stage = project_root / "build" / "docker-stage" / "services"
        dlf = project_root / "docker" / "service-runtime.Dockerfile"

        # Mirror the local directory layout on the remote so the
        # Dockerfile's relative COPY paths resolve correctly:
        #   build/docker-stage/services/<svc>/bin/…
        remote_build_context = f"{remote_tmp}/build-context"
        remote_services_dir = f"{remote_build_context}/build/docker-stage/services"

        print(f"  Transferring per-service staging tree to {host} ...")
        _ssh(host, f"mkdir -p {shlex.quote(remote_services_dir)}", check=True)
        _scp(project_root, host, services_stage,
             f"{remote_build_context}/build/docker-stage/", recursive=True)
        _ssh(host, f"mkdir -p {shlex.quote(remote_build_context + '/docker')}",
             check=True)
        _scp(project_root, host, dlf,
             f"{remote_build_context}/docker/service-runtime.Dockerfile")

        # Build each overlay remotely — FROM the already-loaded base image.
        print(f"  Building {len(overlay_images)} overlays remotely on {host} ...")
        svc_names = " ".join(
            img.split("/")[-1].split(":")[0] for img in overlay_images)
        build_script = (
            f"set -euo pipefail; "
            f"DOCKERFILE={shlex.quote(remote_build_context + '/docker/service-runtime.Dockerfile')}; "
            f"CTX={shlex.quote(remote_build_context)}; "
            f"TAG={shlex.quote(tag)}; "
            f"echo 'Building per-service overlays...'; "
            f"cd \"$CTX\"; "
            f"for svc in {svc_names}; do "
            f"  echo \"  $svc\"; "
            f"  podman build --format docker "
            f"    --build-arg SERVICE_NAME=\"$svc\" "
            f"    --build-arg BASE_TAG=\"$TAG\" "
            f"    -t \"localhost/$svc:$TAG\" "
            f"    -t \"localhost/$svc:local\" "
            f"    -f \"$DOCKERFILE\" .; "
            f"done; "
            f"echo 'Overlay builds complete.'"
        )
        _ssh(host, f"bash -c {shlex.quote(build_script)}",
             check=True, capture=False)
        # Clean up the remote staging area.
        _ssh(host, f"rm -rf {shlex.quote(remote_build_context)}", check=True)



def _pull_images(project_root, host, registry, tag, names):
    """Pull the published images on the remote host.

    Each image is re-tagged under the local name remote-run.sh resolves, so
    a pull deploy and a transfer deploy run the same remote script. The
    registry holds one tag per commit, so a pull either gets the exact
    build this checkout produced or fails; --image-tag selects a moving tag
    such as main instead.
    """
    lines = [
        "set -euo pipefail",
        'export XDG_RUNTIME_DIR="${XDG_RUNTIME_DIR:-/run/user/$(id -u)}"',
        'echo "=== Pulling images from ${REGISTRY} ==="',
    ]
    for name in names:
        lines += [
            f'echo "  {name}"',
            f'podman pull "${{REGISTRY}}/{name}:${{TAG}}"',
            f'podman tag "${{REGISTRY}}/{name}:${{TAG}}" "localhost/{name}:${{TAG}}"',
            f'podman tag "${{REGISTRY}}/{name}:${{TAG}}" "localhost/{name}:local"',
        ]
    lines.append('echo "  pull complete."')
    _remote_script(host, "\n".join(lines) + "\n",
                   {"REGISTRY": registry, "TAG": tag,
                    "PULLED_NAMES": " ".join(names)})

def _transfer_one_image(project_root, host, img):
    """Copy a single image to the remote host with the standard podman command.

    `podman image scp IMAGE HOST::` saves the image and loads it on the host over ssh. It
    writes no staging file, so deploys to several hosts can run at the same time without
    sharing anything on this machine. The host is written USER@ADDRESS, as ORES_REMOTE_HOST
    is. Podman does not read an alias from ~/.ssh/config, so a custom port or a jump host needs
    a podman system connection, which the host would then name instead.
    """
    print(f"  Transferring image: {img}")
    _run(["podman", "image", "scp", img, f"{host}::"], project_root)
    print(f"    Transfer complete: {img}")


def _scp(project_root, host, local, remote, recursive=False):
    print(f"  scp: {local} -> {host}:{remote}")
    flags = "-q" + (" -r" if recursive else "")
    _run(["scp", *flags.split(), str(local), f"{host}:{remote}"],
         project_root, check=True)
    print(f"    scp done: {local}")


# --- Pipeline stages ------------------------------------------------------

def _preflight(project_root, profile_path, role, env):
    if not (project_root / ".env").is_file():
        raise RuntimeError(".env not found — run: compass env configure")
    if not (project_root / "docker" / ".env").is_file():
        print("=== Generating docker/.env ===")
        _run(["bash", "docker/generate-env.sh"], project_root)
    if role == "runtime":
        label = _label(env, project_root)
        nats_conf = project_root / "build" / "config" / f"nats-{label}.conf"
        if not nats_conf.is_file():
            raise RuntimeError(
                f"{nats_conf} not found — run: compass nats init")
        preset = env.get("ORES_PRESET", "linux-clang-debug-make")
        publish = project_root / "build" / "output" / preset / "publish"
        if not publish.is_dir():
            raise RuntimeError(
                f"{publish} not found — run: compass build first")
        keys_dir = project_root / "build" / "keys" / "nats"
        if not keys_dir.is_dir():
            raise RuntimeError(
                f"{keys_dir} not found — run: compass env configure "
                "(generates the NATS certs)")


def _pooler_enabled(project_root: Path) -> bool:
    """Whether this environment's .env runs a transaction pooler."""
    env_file = project_root / ".env"
    if not env_file.is_file():
        return False
    for line in env_file.read_text(encoding="utf-8").splitlines():
        if line.startswith("ORES_DB_POOLER_ENABLED="):
            return line.split("=", 1)[1].strip() == "1"
    return False


def _stage_credentials(defs, keys_dir, stage):
    """Write, under stage, a directory per service holding the credentials it
    reads from CREDENTIALS_DIRECTORY, and beside it <service>.env holding the
    environment that goes with them.

    The names and files are the ones a systemd unit is given, from the same
    function, so a container and a unit cannot be given different keys. A
    service whose material was never provisioned gets neither file.
    """
    import systemd_generate  # noqa: PLC0415
    shutil.rmtree(stage, ignore_errors=True)
    stage.mkdir(parents=True)
    stage.chmod(0o700)
    staged = 0
    for d in defs:
        credentials, environment = systemd_generate.service_credentials(d, keys_dir)
        if not credentials:
            continue
        service_dir = stage / d["service_name"]
        service_dir.mkdir(mode=0o700)
        for name, source in credentials:
            target = service_dir / name
            shutil.copyfile(source, target)
            target.chmod(0o600)
        if environment:
            env_file = stage / f"{d['service_name']}.env"
            env_file.write_text(
                "".join(f"{k}={v}\n" for k, v in environment.items()),
                encoding="utf-8")
            env_file.chmod(0o600)
        staged += 1
    return staged


def _transfer_runtime(project_root, host, remote_root, profile_path,
                      label):
    print("=== Transferring to the remote host ===")
    keys_dir = project_root / "build" / "keys" / "nats"
    jwt_key = project_root / "build" / "keys" / "iam-rsa-private.pem"
    nats_conf = project_root / "build" / "config" / f"nats-{label}.conf"

    # Render a path-rewritten copy of the NATS config for the remote
    # (the remote has no checkout; every /mnt/development/... path in it
    # must point at $REMOTE_ROOT).
    stage_conf = project_root / "build" / "docker-stage" / f"nats-{label}.conf"
    stage_conf.parent.mkdir(parents=True, exist_ok=True)
    rewritten = nats_conf.read_text(encoding="utf-8").replace(
        str(project_root), remote_root)
    stage_conf.write_text(rewritten, encoding="utf-8")

    # scp -r <dir> <existing-target> creates <target>/<dir> (nesting) rather
    # than merging contents. Remove the remote keys/nats directory and let
    # scp re-create it by targeting its parent directory.
    _ssh(host, f"rm -rf {shlex.quote(remote_root)}/build/keys/nats "
               f"&& mkdir -p {shlex.quote(remote_root)}/build/keys "
               f"{shlex.quote(remote_root)}/build/config "
               f"{shlex.quote(remote_root)}/docker", check=True)
    _scp(project_root, host, keys_dir, f"{remote_root}/build/keys/",
         recursive=True)
    if jwt_key.is_file():
        _scp(project_root, host, jwt_key, f"{remote_root}/build/keys/")
    else:
        print("  Warning: iam-rsa-private.pem not found — services will "
              "start without a JWT signing key")
    _scp(project_root, host, stage_conf,
         f"{remote_root}/build/config/nats-{label}.conf")

    # The pooler's configuration is generated for a container, not for the host:
    # it listens on the pod's interface and reaches the database on the host that
    # runs the pod. One script generates both shapes. A host that runs no pooler
    # receives neither the configuration nor the credential file it carries.
    if _pooler_enabled(project_root):
        stage_pooler = project_root / "build" / "docker-stage" / "pooler"
        # Written in full each run, but a file this run does not write would
        # outlive the user it names, so the stage starts empty.
        shutil.rmtree(stage_pooler, ignore_errors=True)
        stage_pooler.mkdir(parents=True, exist_ok=True)
        pooler_port = (_read_env(project_root / ".env").get("ORES_DB_POOLER_PORT")
                       or "6432")
        # A remote environment keeps PostgreSQL off the default port, so the
        # pooler is told the port the remote host listens on, not this one's.
        profile = _read_env(profile_path)
        remote_db_port = profile.get("PGPORT", "5432")
        # The verifiers are read from the remote host's database: this machine's
        # belong to its own database, and the passwords on the two differ.
        pooler_env = dict(os.environ, PGPORT=remote_db_port,
                          ORES_POOLER_DB_SSH_HOST=host)
        if profile.get("PGPASSWORD"):
            pooler_env["PGPASSWORD"] = profile["PGPASSWORD"]
        subprocess.run([
            "bash", str(project_root / "build" / "scripts" / "start_ci_pooler.sh"),
            # The quadlet unit runs the pooler with Network=host, so the database
            # is on the container's own loopback rather than on a pod alias.
            "print-config", str(pooler_port), str(stage_pooler), "127.0.0.1"],
            check=True,
            env=pooler_env,
            stdout=subprocess.DEVNULL)
        # The directory carries the credential file, so scp's own modes are not
        # enough: the copy is made private here, and the directory traversable
        # but not listable. Read by the pooler and by root, and by nobody else.
        pooler_dir = f"{remote_root}/build/config/pooler"
        _ssh(host,
             f"mkdir -p {shlex.quote(pooler_dir)} && chmod 711 {shlex.quote(pooler_dir)}",
             check=True)
        _scp(project_root, host, stage_pooler, f"{remote_root}/build/config/",
             recursive=True)
        _ssh(host,
             f"chmod 711 {shlex.quote(pooler_dir)} && chmod 600 {shlex.quote(pooler_dir)}/*",
             check=True)

    # Each service's credentials, which remote-run.sh mounts into its container.
    # Replaced whole, so a key a rotation retired does not outlive it there.
    stage_credentials = project_root / "build" / "docker-stage" / "credentials"
    import systemd_generate  # noqa: PLC0415
    wanted = set(_runtime_services(project_root))
    defs = [d for d in systemd_generate.fetch_service_definitions(
                systemd_generate.load_service_registry(project_root))
            if d["service_name"] in wanted]
    staged = _stage_credentials(defs, project_root / "build" / "keys",
                                stage_credentials)
    credentials_dir = f"{remote_root}/build/credentials"
    _ssh(host,
         f"rm -rf {shlex.quote(credentials_dir)} && mkdir -p {shlex.quote(remote_root)}/build",
         check=True)
    if staged:
        _scp(project_root, host, stage_credentials, f"{remote_root}/build/",
             recursive=True)
        _ssh(host, f"chmod -R go-rwx {shlex.quote(credentials_dir)}", check=True)
    print(f"  Credentials: {staged} service(s)")
    _scp(project_root, host, profile_path, f"{remote_root}/docker/.env")


def _transfer_compute(project_root, host, remote_root, env_path, keys_stage):
    print("=== Transferring to the remote host ===")
    # scp -r <dir> <existing-target> creates <target>/<dir> (nesting) rather
    # than merging contents — the same trap _transfer_runtime avoids. Only
    # the env file and the keys are replaced; the environment's work and log
    # directories are left alone, so the engine package cache the wrappers
    # on this host share survives a redeploy.
    env_dir = env_path.parent
    label = env_dir.name
    remote_env_dir = f"{remote_root}/compute/{label}"
    _ssh(host, f"rm -rf {shlex.quote(remote_env_dir)}/keys "
               f"&& mkdir -p {shlex.quote(remote_env_dir)}", check=True)
    _scp(project_root, host, keys_stage, f"{remote_env_dir}/",
         recursive=True)
    _scp(project_root, host, env_path, f"{remote_env_dir}/compute.env")


def _deploy_runtime(project_root, host, profile_env, remote_root, tag=None):
    label = _label(profile_env, project_root)
    tag = tag or _version_tag(project_root)
    services = _runtime_services(project_root)
    print(f"=== Deploying runtime to {host} (label '{label}', tag '{tag}') ===")
    print(f"  Services: {len(services)}")
    # Space-separated list for remote-run.sh to loop over.
    services_arg = " ".join(services)
    script = (project_root / "docker" / "remote-run.sh").read_text(
        encoding="utf-8")
    _remote_script(host, script,
                   {"REMOTE_ROOT": remote_root, "ROLE": "runtime",
                    "IMAGE_TAG": tag, "SERVICES": services_arg})


def _deploy_compute(project_root, host, remote_root, label, tag=None):
    tag = tag or _version_tag(project_root)
    print(f"=== Deploying compute node to {host} (label '{label}', "
          f"tag '{tag}') ===")
    script = (project_root / "docker" / "remote-run.sh").read_text(
        encoding="utf-8")
    # The label is passed rather than read back from the host: it names the
    # directory this deploy owns, so the remote cannot be the one to decide
    # which environment's wrappers are being replaced.
    _remote_script(host, script,
                   {"REMOTE_ROOT": remote_root, "ROLE": "compute",
                    "IMAGE_TAG": tag, "LABEL": label})


def _stop(project_root, host, profile_env, remote_root, role, purge):
    script = (project_root / "docker" / "remote-stop.sh").read_text(
        encoding="utf-8")
    env_vars = {"REMOTE_ROOT": remote_root, "ROLE": role}
    # The compute role stops the wrappers of the environment named by this
    # profile. That label used to be read back from the host's compute.env,
    # which holds one environment only, so stopping a co-hosted environment
    # tore down whichever one deployed last.
    if role == "compute":
        env_vars["LABEL"] = _compute_label(profile_env, project_root)
    if purge:
        env_vars["PURGE"] = "1"
    _remote_script(host, script, env_vars)


def _missing_compute_keys(profile_env: dict) -> list:
    """Compute-profile keys that must be present for --role compute."""
    return [k for k in _COMPUTE_REQUIRED if not profile_env.get(k)]


def _require_podman(host):
    """Fail before any transfer when the remote host has no podman, so a
    host that was not prepared leaves nothing behind on it."""
    result = _ssh(host, "command -v podman >/dev/null 2>&1")
    if result.returncode != 0:
        raise RuntimeError(
            f"podman is not installed on {host}. Install it first, e.g. "
            "(Debian/Ubuntu):  sudo apt install podman  "
            "-- then run: compass env deploy <host> --setup-host")


def _setup_host(project_root, host):
    script = """set -euo pipefail
export XDG_RUNTIME_DIR="${XDG_RUNTIME_DIR:-/run/user/$(id -u)}"
if ! command -v podman >/dev/null 2>&1; then
    echo "Error: podman is not installed on the remote host." >&2
    echo "Install it first, e.g. (Debian/Ubuntu WSL):  sudo apt install podman" >&2
    exit 1
fi
echo "=== podman on remote ==="
podman --version
echo "=== enabling linger (keeps the user session alive for rootless podman) ==="
loginctl enable-linger "$(id -un)" 2>/dev/null || echo "  (enable-linger skipped — no permission; run it yourself if services die after logout)"
echo "=== starting user dbus socket (sprint-24 Newton finding) ==="
systemctl --user start dbus.socket 2>/dev/null || true
echo "Done — host is ready for \\`compass env deploy <host>\\`."
"""
    _ssh(host, "bash -s", input_text=script, check=True, capture=False)


# --- Commands -------------------------------------------------------------

def _cmd_list(project_root):
    profiles = sorted(p for p in project_root.glob(".env.*")
                      if p.name not in (".env.old",) and not p.name.endswith(".old"))
    if not profiles:
        print("No host profiles found (.env.<host> at the repo root).")
        print("Deploy to a host to generate its profile: compass env deploy <host>")
        return 0
    print("Host profiles (also targetable via `compass ... --env <host>`):")
    for p in profiles:
        env = _read_env(p)
        alias = p.name[len(".env."):]
        host = env.get("ORES_REMOTE_HOST", "(alias)")
        root = env.get("ORES_REMOTE_ROOT", DEFAULT_REMOTE_ROOT)
        print(f"  {alias:<16} host={host:<24} root={root}")
    return 0


def _deploy_many(args, project_root):
    """Deploy to several hosts at the same time, one child process for each.

    Each child is a plain single-host deploy, so what one host gets does not depend on the
    others, and each stages under its own directory. The output of a host is prefixed with its
    name and arrives as the child writes it. The exit code is non-zero when any host failed, and
    the summary names the ones that did. A host named twice is deployed once. A host with no
    profile is refused before any deploy starts, because the child would otherwise stop to ask
    about it with nobody reading its output. An interrupt stops the children.
    """
    import threading  # noqa: PLC0415

    hosts = list(dict.fromkeys(args.host))
    unknown = [h for h in hosts if not _profile_path(project_root, h).is_file()]
    if unknown:
        raise RuntimeError(
            "no host profile for " + ", ".join(unknown) + "; deploy each new host once on its own "
            "first, so that its profile is made and checked")

    flags = ["--role", args.role]
    for name in ("stop", "purge", "setup_host"):
        if getattr(args, name):
            flags.append("--" + name.replace("_", "-"))
    # The children write to a pipe, and Python buffers a pipe in blocks, so they are told to
    # write each line at once.
    env = {**os.environ, "PYTHONUNBUFFERED": "1"}
    children, codes = {}, {}
    for host in hosts:
        try:
            children[host] = subprocess.Popen(
                [str(project_root / "compass.sh"), "env", "deploy", host, *flags],
                cwd=project_root, env=env, stdin=subprocess.DEVNULL,
                stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
        except OSError as error:
            print(f"[{host}] could not start: {error}")
            codes[host] = 127

    def pump(host, child):
        for line in child.stdout:
            # podman prints a line for every layer it copies; they are not worth the noise.
            if line.startswith("Copying blob") or line.startswith("Getting image source"):
                continue
            sys.stdout.write(f"[{host}] {line}")
            sys.stdout.flush()

    threads = [threading.Thread(target=pump, args=(h, c)) for h, c in children.items()]
    try:
        for thread in threads:
            thread.start()
        for thread in threads:
            thread.join()
        for host, child in children.items():
            codes[host] = child.wait()
    finally:
        for child in children.values():
            if child.poll() is None:
                child.terminate()
    failed = [host for host in hosts if codes.get(host, 1) != 0]
    print("=== Deploy summary ===")
    for host in hosts:
        code = codes.get(host, 1)
        print(f"  {host:<16} {'ok' if code == 0 else f'FAILED (exit {code})'}")
    return 1 if failed else 0


def _cmd_deploy(argv, project_root):
    ap = argparse.ArgumentParser(
        prog="compass env deploy <host>",
        description="Build, stage, transfer, and deploy the service "
                    "runtime (or a compute node) to a remote WSL host "
                    "over SSH. Idempotent: re-running safely picks up a "
                    "new build without manual cleanup.",
        formatter_class=argparse.ArgumentDefaultsHelpFormatter)
    ap.add_argument("host", nargs="+",
                    help="Host alias (docker/.env.<host> profile). Name several to "
                         "deploy to all of them at the same time")
    ap.add_argument("--role", choices=("runtime", "compute"),
                    default="runtime",
                    help="runtime = full service/DB environment; "
                         "compute = partial environment with just the "
                         "ores.compute.wrapper node")
    ap.add_argument("--stop", action="store_true",
                    help="Stop the remote containers instead of deploying")
    ap.add_argument("--purge", action="store_true",
                    help="With --stop: also remove the staged certs volume")
    ap.add_argument("--pull", action="store_true",
                    help="Pull the published images on the host instead of "
                         "transferring the local ones")
    ap.add_argument("--registry", type=str, default="ghcr.io/orestudio",
                    help="Registry prefix the images are published to "
                         "(with --pull; default: ghcr.io/orestudio)")
    ap.add_argument("--image-tag", type=str, default=None,
                    help="Tag to pull (with --pull; default: the version "
                         "and commit this checkout would publish)")
    ap.add_argument("--setup-host", action="store_true",
                    help="One-time remote host prep (podman present, "
                         "linger, dbus.socket) and exit")
    args = ap.parse_args(argv)

    if len(args.host) > 1:
        return _deploy_many(args, project_root)
    args.host = args.host[0]

    profile_path = _profile_path(project_root, args.host)

    # Existing profile? Its remote config keys are authoritative; for a
    # missing profile, generate one from docker/.env with defaults.
    if profile_path.is_file():
        print(f"Using existing host profile: {profile_path}")
        profile_env = _read_env(profile_path)
    else:
        src_env = project_root / "docker" / ".env"
        if not src_env.is_file():
            # The profile derives from docker/.env (the podman-safe,
            # quote-stripped copy), which derives from .env.
            if not (project_root / ".env").is_file():
                raise RuntimeError(".env not found — run: compass env configure")
            print("=== Generating docker/.env ===")
            _run(["bash", "docker/generate-env.sh"], project_root)
        print(f"=== Generating host profile {profile_path} ===")
        _generate_profile(project_root, profile_path, src_env, args.host,
                          DEFAULT_REMOTE_ROOT, DEFAULT_REMOTE_DB_PORT)
        profile_env = _read_env(profile_path)

    # The remote host may differ from the alias (ssh-config name vs
    # actual target); everything remote goes through it.
    remote_host = profile_env.get("ORES_REMOTE_HOST", args.host)
    print(f"=== Checking ssh {remote_host} ===")
    _ssh(remote_host, "true", check=True)

    # Expand a ~-prefixed remote root against the remote HOME and pin
    # the expanded form back into the profile: the profile is what gets
    # scp'd to the remote and consumed by podman --env-file / the C++
    # parsers, neither of which expand ~.
    remote_root_value = profile_env.get("ORES_REMOTE_ROOT",
                                         DEFAULT_REMOTE_ROOT)
    remote_root = _remote_root(remote_host, remote_root_value)
    if remote_root != remote_root_value:
        text = profile_path.read_text(encoding="utf-8").replace(
            remote_root_value, remote_root)
        profile_path.write_text(text, encoding="utf-8")
        profile_env = _read_env(profile_path)
        print(f"  Pinned expanded remote root into {profile_path}: "
              f"{remote_root}")

    if args.setup_host:
        _setup_host(project_root, remote_host)
        return 0

    if args.stop:
        _stop(project_root, remote_host, profile_env, remote_root,
              args.role, args.purge)
        return 0

    _preflight(project_root, profile_path, args.role, profile_env)
    _require_podman(remote_host)

    # A transfer deploy needs the images built locally; a pull deploy fetches
    # them from the registry instead.
    import image_build  # noqa: PLC0415
    if not args.pull and not image_build.check_images_exist(
            project_root, args.role, tag=args.image_tag,
            mesa=_needs_mesa(profile_env)):
        return 1

    if args.role == "compute":
        missing = _missing_compute_keys(profile_env)
        if missing:
            raise RuntimeError(
                f"compute role requires {', '.join(missing)} in "
                f"{profile_path} — add them (from the serving "
                "environment's checkout) and re-run")
        tag = args.image_tag or _version_tag(project_root)
        label = _compute_label(profile_env, project_root)
        images = [IMAGE_COMPUTE]
        if _needs_mesa(profile_env):
            images.append(IMAGE_COMPUTE_MESA)
        if args.pull:
            _pull_images(project_root, remote_host, args.registry, tag,
                         [i.removeprefix("localhost/") for i in images])
        else:
            _stream_images(project_root, remote_host,
                           [f"{i}:{tag}" for i in images])
        env_path, keys_stage = _write_compute_env(
            project_root, profile_env, label, remote_root, remote_host)
        _transfer_compute(project_root, remote_host, remote_root, env_path,
                          keys_stage)
        _deploy_compute(project_root, remote_host, remote_root, label, tag)
        return 0

    tag = args.image_tag or _version_tag(project_root)
    if args.pull:
        pulled = ["ores-service-base", "ores-service-libs", "ores-nats"]
        # The pooler is pulled only where the environment runs one, because it is
        # only then that its unit is generated and something asks for it.
        if _pooler_enabled(project_root):
            pulled.append("ores-pgbouncer")
        pulled += _runtime_services(project_root)
        _pull_images(project_root, remote_host, args.registry, tag, pulled)
    else:
        svc_images = [f"localhost/{s}:{tag}"
                      for s in _runtime_services(project_root)]
        streamed = [f"{IMAGE_BASE}:{tag}", f"{IMAGE_LIBS}:{tag}",
                    *svc_images, f"{IMAGE_NATS}:{tag}"]
        # The stream path carries the same standalone images the pull path does,
        # so a host that runs a pooler receives its image here too.
        if _pooler_enabled(project_root):
            streamed.append(f"{IMAGE_PGBOUNCER}:{tag}")
        _stream_images(project_root, remote_host, streamed)
    _transfer_runtime(project_root, remote_host, remote_root,
                      profile_path, _label(profile_env, project_root))
    _deploy_runtime(project_root, remote_host, profile_env, remote_root, tag)
    return 0


def _reachable(host, timeout=5):
    """Whether `ssh <host> true` succeeds within `timeout` seconds, without
    ever prompting: a host that is switched off must not stall the run."""
    try:
        result = subprocess.run(
            ["ssh", "-o", "BatchMode=yes", "-o", f"ConnectTimeout={timeout}",
             host, "true"],
            capture_output=True, text=True, timeout=timeout + 5)
    except subprocess.TimeoutExpired:
        return False
    return result.returncode == 0


def _compute_aliases(project_root):
    """Aliases of the host profiles that describe a compute node."""
    aliases = []
    for p in sorted(project_root.glob(".env.*")):
        if p.name.endswith(".old"):
            continue
        if _read_env(p).get("ORES_COMPUTE_NATS_URL"):
            aliases.append(p.name[len(".env."):])
    return aliases


def _cmd_deploy_all(argv, project_root):
    """Deploy (or stop) the compute node on every host profile that has one.

    Not every host is always up, so each is probed first: a host that does
    not answer is reported and skipped, and the rest still deploy. The exit
    status is non-zero when any host was down or failed."""
    ap = argparse.ArgumentParser(
        prog="compass env deploy all",
        description="Deploy the compute node to every host profile that "
                    "has compute settings, skipping hosts that are down.")
    ap.add_argument("--stop", action="store_true",
                    help="Stop the compute nodes instead of deploying")
    args = ap.parse_args(argv)

    aliases = _compute_aliases(project_root)
    if not aliases:
        print("No host profile has compute settings (ORES_COMPUTE_NATS_URL).")
        return 1
    outcomes = {}
    for alias in aliases:
        profile = _read_env(_profile_path(project_root, alias))
        remote = profile.get("ORES_REMOTE_HOST", alias)
        print(f"=== {alias} ({remote}) ===")
        if not _reachable(remote):
            print("  down: no answer over ssh, skipped")
            outcomes[alias] = "down"
            continue
        deploy_argv = [alias, "--role", "compute"]
        if args.stop:
            deploy_argv.append("--stop")
        try:
            code = _cmd_deploy(deploy_argv, project_root)
        except (subprocess.CalledProcessError, RuntimeError, OSError, SystemExit) as e:
            print(f"  failed: {e}", file=sys.stderr)
            outcomes[alias] = "failed"
            continue
        outcomes[alias] = "ok" if code == 0 else "failed"

    print("=== Summary ===")
    for alias, outcome in outcomes.items():
        print(f"  {alias:<16} {outcome}")
    return 0 if all(o == "ok" for o in outcomes.values()) else 1


def run(argv, project_root: Path) -> int:
    if argv and argv[0] == "list":
        return _cmd_list(project_root)
    if argv and argv[0] == "all":
        return _cmd_deploy_all(argv[1:], project_root)
    try:
        return _cmd_deploy(argv, project_root)
    except subprocess.CalledProcessError as e:
        print(f"error: {e} (exit code {e.returncode})", file=sys.stderr)
        return 1
    except RuntimeError as e:
        print(f"error: {e}", file=sys.stderr)
        return 1
