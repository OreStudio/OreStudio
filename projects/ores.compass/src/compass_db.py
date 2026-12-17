# -*- coding: utf-8 -*-
"""compass db — Provision pillar: database lifecycle.

Native port of the projects/ores.sql shell scripts:

    recreate_database.sh  ->  compass db recreate
    setup_database.sh     ->  compass db setup
    drop_database.sh      ->  compass db drop
    run_sql.sh            ->  compass db sql
    reset_system.sh       ->  compass db reset-system
    reset_tenant.sh       ->  compass db reset-tenant
    (new)                 ->  compass db status

The .sql files in projects/ores.sql/ remain the single source of truth
for schema and seed logic; this module owns only the orchestration the
shell scripts used to do (env plumbing, validation, sequenced psql
invocations).
"""

import argparse
import os
import re
import subprocess
import sys
import tempfile
import time
from datetime import datetime
from pathlib import Path

PROTECTED_DBS = ("postgres", "template0", "template1")


# --- environment ------------------------------------------------------------

def load_env(project_root: Path, env_file: Path | None = None) -> dict:
    """Parse .env (or an alternate env_file) into a dict (KEY=VALUE lines; quotes stripped)."""
    if env_file is None:
        env_file = project_root / ".env"
    if not env_file.exists():
        print(f"error: env file not found at {env_file}", file=sys.stderr)
        print("       run: ./projects/ores.compass/compass.sh env configure "
              "--preset <preset>", file=sys.stderr)
        sys.exit(1)
    env = {}
    for line in env_file.read_text().splitlines():
        line = line.strip()
        if not line or line.startswith("#") or "=" not in line:
            continue
        key, _, value = line.partition("=")
        value = value.strip()
        if len(value) >= 2 and value[0] == value[-1] and value[0] in "\"'":
            value = value[1:-1]
        env[key.strip()] = value
    return env


def validate_env_version(project_root: Path, env: dict):
    """Port of utility/validate_env_version.sh."""
    import env_init
    required = int(env_init.current_version(project_root))
    current = int(env.get("ORES_ENV_VERSION", "0") or "0")
    if current > required:
        print(f"Warning: .env version {current} is newer than required "
              f"{required} — proceeding.", file=sys.stderr)
        return
    if current < required:
        preset = env.get("ORES_PRESET", "<preset>")
        print(f"""
=== ERROR: .env is out of date ===

  Your .env:  version {current}
  Required:   version {required}

See compass/checks/env_format.org for what each version changed.

Fix: re-run 'compass env configure' to regenerate .env:
  ./projects/ores.compass/compass.sh env configure --preset {preset} -y
""", file=sys.stderr)
        sys.exit(1)


def service_names(project_root: Path):
    """Parse SERVICE_NAMES from projects/ores.sql/service_vars.sh (generated)."""
    text = (project_root / "projects/ores.sql/service_vars.sh").read_text()
    m = re.search(r"SERVICE_NAMES=\((.*?)\)", text, re.S)
    if not m:
        print("error: could not parse SERVICE_NAMES from service_vars.sh",
              file=sys.stderr)
        sys.exit(1)
    names = []
    for line in m.group(1).splitlines():
        line = line.split("#")[0].strip()
        names.extend(line.split())
    return names


# --- psql helpers -----------------------------------------------------------

# The log a command keeps while it runs, or None. A recreate applies every
# schema and populate script the checkout holds, and each one prints what it
# did: the stream is thousands of lines nobody reads on a terminal. The
# command puts it in a file and tells the operator where the file is, so the
# terminal keeps the phases and the record keeps everything.
_LOG = None


def _log_path(project_root, env, name):
    """The log for one command, under the checkout's tmp directory.

    The checkout's label names the file, so two worktrees recreating at the
    same time do not write one log over the other.
    """
    label = env.get("ORES_CHECKOUT_LABEL", "") or "checkout"
    return project_root / "tmp" / f"{label}_{name}.log"


def _open_log(path):
    global _LOG
    path.parent.mkdir(parents=True, exist_ok=True)
    _LOG = open(path, "w", encoding="utf-8", buffering=1)


def _close_log():
    global _LOG
    if _LOG is not None:
        _LOG.close()
        _LOG = None


def _say(*args, **kwargs):
    """States a line on the terminal and in the log, in that order.

    The log is line buffered and flushed before a child writes to its own
    file description, so the two streams cannot interleave inside one line.
    """
    print(*args, **kwargs)
    if _LOG is not None:
        _LOG.write(" ".join(str(a) for a in args) + "\n")
        _LOG.flush()


def _log_tail(path, lines=40):
    """The last @p lines of @p path, or none when it cannot be read."""
    try:
        return path.read_text(encoding="utf-8",
                              errors="replace").splitlines()[-lines:]
    except OSError:
        return []


def _report_failure(path, exc, lines=40):
    """States the failure and the end of its log, so the reason is on screen."""
    print(f"\n❌ Database recreation failed: {exc}", file=sys.stderr)
    tail = _log_tail(path, lines)
    if not tail:
        print(f"   The log is empty: {path}", file=sys.stderr)
        return
    print(f"   Last {len(tail)} lines of {path}:", file=sys.stderr)
    for line in tail:
        print(f"   {line}", file=sys.stderr)


def _psql(env, *args, user="postgres", password=None, database=None,
          check=True, capture=False, cwd=None):
    cmd = ["psql", "-h", env.get("ORES_DB_HOST", "localhost"), "-U", user]
    if database:
        cmd += ["-d", database]
    cmd += list(args)
    e = os.environ.copy()
    e.update(env)
    if password is not None:
        e["PGPASSWORD"] = password
    # cwd matters: the .sql entry points use relative \i includes, so they
    # must run from projects/ores.sql (the shell scripts cd'd there).
    #
    # The file description, not the object, is handed to the child: the log's
    # buffered writes are flushed by _say before the spawn, and a shared
    # description keeps one offset for both writers.
    if _LOG is not None and not capture:
        return subprocess.run(cmd, env=e, check=check, cwd=cwd,
                              stdout=_LOG.fileno(),
                              stderr=subprocess.STDOUT, text=True)
    return subprocess.run(cmd, env=e, check=check, cwd=cwd,
                          capture_output=capture, text=True)


# How long a closed backend is given to let go. A service closes its
# connections as its process goes, so a fleet of them can still be closing
# when the next command runs. The window is a minute so that a slow host
# converges, and it is bounded so a backend that never closes fails the
# command instead of hanging it.
DRAIN_SECONDS = 60

# How often the drain takes the count again while it waits.
DRAIN_POLL_SECONDS = 0.5


def check_connections(env, db_name, kill=False) -> bool:
    """Whether no backend is attached to @p db_name, waiting while they close.

    Port of utility/check_db_connections.sh + kill_db_connections.sh. Both the
    drop and the recreate ask before they go, so both wait: with @p kill the
    backends are terminated and given up to DRAIN_SECONDS to let go.
    """
    pw = env.get("PGPASSWORD", "")

    def active():
        out = _psql(env, "-At", "-c",
                    f"SELECT count(*) FROM pg_stat_activity WHERE datname = "
                    f"'{db_name}' AND pid <> pg_backend_pid();",
                    password=pw, check=False, capture=True)
        # The count is cluster-wide, so a database that does not exist answers
        # "0" and needs no special case. An answer that did not come back at
        # all is a different thing, and must not read as "no connections".
        answer = (out.stdout or "").strip()
        if out.returncode != 0 or not answer:
            return None
        return answer

    if kill:
        # Terminating only signals a backend, and one still closing counts as
        # active, so each kill waits for its backend to exit and the count is
        # taken again until it is zero or the deadline passes.
        deadline = time.monotonic() + DRAIN_SECONDS
        reported = None
        while True:
            _psql(env, "-At", "-c",
                  f"SELECT pg_terminate_backend(pid, 2000) FROM pg_stat_activity "
                  f"WHERE datname = '{db_name}' AND pid <> pg_backend_pid();",
                  password=pw, check=False, capture=True)
            count = active()
            if count in (None, "0") or time.monotonic() >= deadline:
                break
            # The count is said when it changes, so a long wait shows the work
            # moving and flushes when output is piped.
            if count != reported:
                print(f"Waiting for {count} connection(s) to {db_name} to close "
                      f"(up to {DRAIN_SECONDS}s)...", flush=True)
                reported = count
            time.sleep(DRAIN_POLL_SECONDS)
    count = active()
    if count is None:
        print(f"\nERROR: could not read the connections to {db_name}.",
              file=sys.stderr)
        return False
    if int(count) > 0:
        print(f"\nERROR: there are {count} active connection(s) to "
              f"{db_name}.", file=sys.stderr)
        if kill:
            print(f"They did not close within {DRAIN_SECONDS} seconds.",
                  file=sys.stderr)
        else:
            print("Hint: pass --kill (-k) to terminate them, or stop the "
                  "services first (compass services stop).", file=sys.stderr)
        return False
    return True


def _confirm(prompt, assume_yes):
    if assume_yes:
        return True
    reply = input(f"{prompt} Type 'yes' to proceed: ")
    return reply.strip() == "yes"


def _placed_password_args(project_root, names):
    """The passwords of the two services that keep a credential file.

    The vault cannot answer its own request, and IAM has to exist before the
    vault does, so neither resolves its own password: the deployment places each
    as a file and the unit reads it. Recreate hands the role the same value,
    because a role with no password is a service that cannot start. A checkout
    that has not provisioned yet has no file, and the role is created without
    one.
    """
    from service_registry import SELF_PROVISIONING

    args = []
    for psql_var in SELF_PROVISIONING:
        if psql_var.removesuffix("_service") not in names:
            continue
        path = project_root / "build/keys" / f"{psql_var}.db-password"
        value = path.read_text(encoding="utf-8").strip() if path.is_file() else ""
        args += ["-v", f"{psql_var}_password={value}"]
    return args


def _svc_psql_args(env, names):
    """The database user of each service, for the scripts that create them.

    The password is not among them: a service role is created without one, and
    compass vault provision writes it when the deployment places its secrets.
    """
    args = []
    for svc in names:
        upper = svc.upper() + "_SERVICE"
        args += ["-v", f"{svc}_service_user={env.get(f'ORES_{upper}_DB_USER', '')}"]
    return args


def schema_fingerprint(project_root):
    """The fingerprint of the SQL compass db recreate reads.

    Twin of projects/ores.sql/schema_fingerprint.cmake, which compiles the same
    value into the database library: every .sql file under create/, populate/
    and instance/ and at the top of projects/ores.sql contributes the line
    "<relative path> <sha256 of its bytes>"; the lines are sorted by path and
    the fingerprint is the first sixteen hex digits of their sha256. Change
    both together; test_schema_fingerprint checks they agree."""
    import hashlib
    sql_dir = Path(project_root) / "projects" / "ores.sql"
    files = [p for sub in ("create", "populate", "instance")
             for p in (sql_dir / sub).rglob("*.sql")]
    files += sorted(sql_dir.glob("*.sql"))
    relatives = sorted(p.relative_to(sql_dir).as_posix() for p in files)
    lines = "".join(
        f"{r} {hashlib.sha256((sql_dir / r).read_bytes()).hexdigest()}\n"
        for r in relatives)
    return hashlib.sha256(lines.encode()).hexdigest()[:16]


def database_info(env):
    """Latest ores_database_info_tbl row, or None when unreachable.

    Returns {restored_at, schema_fingerprint, git_commit, git_date}. Used by
    compass bearings for the environment status; degrades silently."""
    db_name = env.get("ORES_TEST_DB_DATABASE", "")
    pw = env.get("PGPASSWORD", "")
    if not db_name or not pw:
        return None
    try:
        out = _psql(env, "-At", "-c",
                    "SELECT to_char(created_at, 'YYYY-MM-DD HH24:MI'), "
                    "schema_fingerprint, git_commit, git_date "
                    "FROM ores_database_info_tbl "
                    "ORDER BY created_at DESC LIMIT 1;",
                    password=pw, database=db_name, check=False, capture=True)
    except OSError:
        return None
    line = (out.stdout or "").strip()
    if out.returncode or not line:
        return None
    restored, fingerprint, commit, git_date = (line.split("|") + ["", "", ""])[:4]
    return {"restored_at": restored, "schema_fingerprint": fingerprint,
            "git_commit": commit, "git_date": git_date}


# How old a restore may be before it stops reading as healthy. `compass db
# status` colours the line from these, and `compass env status --json`
# reports the same level, so the two cannot disagree about one database.
RESTORED_WARN_HOURS = 4
RESTORED_CRITICAL_HOURS = 24

# How much of the connection budget may be in use before it stops reading
# as healthy, on the same terms.
CONNECTION_WARN_PERCENT = 60
CONNECTION_CRITICAL_PERCENT = 85


# TimescaleDB is loaded by a version-named library: the unversioned
# shared_preload_libraries entry loads a stub, which then loads
# timescaledb-<version>.so for whichever version the database's own
# pg_extension catalog records. An apt upgrade replaces that file, so every
# database still stamped with the old version fails on its first query with
# `could not access file "timescaledb-X.Y.Z"`. `compass db status` names the
# mismatch and the one statement that fixes it.

TIMESCALEDB_FIX = 'compass sql -- -c "alter extension timescaledb update;"'


def timescaledb_libraries(pkglibdir=None):
    """The timescaledb versions whose library is on disk, newest last.

    Reads the server's own library directory when psql can tell us where it
    is, and every installed postgres cluster's directory otherwise, because a
    database can outlive the server package that created it."""
    if pkglibdir:
        dirs = [Path(pkglibdir)]
    else:
        dirs = sorted(Path("/usr/lib/postgresql").glob("*/lib"))
    found = set()
    for directory in dirs:
        for path in directory.glob("timescaledb-*.so"):
            found.add(path.name[len("timescaledb-"):-len(".so")])
    return sorted(found)


def server_libdir(version_num, root=None):
    """The library directory of the server major that reports @p version_num.

    Debian keeps one tree per major. The directory follows from the server's
    own version number, not from `pg_config`: that answers for the client's
    default installation, which can be a different major from the server that
    is running, and then the scan looks in a directory that never held the
    extension. Returns None when no such tree exists.
    """
    root = Path("/usr/lib/postgresql") if root is None else Path(root)
    try:
        major = int(str(version_num).strip()) // 10000
    except (TypeError, ValueError):
        return None
    if major < 1:
        return None
    candidate = root / str(major) / "lib"
    return str(candidate) if candidate.is_dir() else None


def timescaledb_verdict(recorded, installed):
    """What to say about one database's timescale extension.

    Returns (label, level) where level is ok, none or critical. `none` is not
    a problem: the extension is optional, and a database without it reads the
    same as one whose recorded version is installed."""
    if recorded is None:
        return "not installed in this database", "none"
    if not installed:
        return f"recorded {recorded}, but no timescaledb library is on disk", "critical"
    if recorded in installed:
        return f"{recorded}, and its library is on disk", "ok"
    on_disk = ", ".join(installed)
    return (f"recorded {recorded}, but only {on_disk} is on disk", "critical")


def _server_libdir(env, db_name, pw):
    """Ask the server for its version, and take the directory that follows."""
    try:
        out = _psql(env, "-At", "-c",
                    "SELECT current_setting('server_version_num');",
                    password=pw, database=db_name, check=False, capture=True)
    except OSError:
        return None
    if out.returncode:
        return None
    return server_libdir((out.stdout or "").strip())


def timescaledb_state(env):
    """The recorded and installed timescale versions for this environment.

    Returns {recorded, installed} or None when the database cannot be read."""
    db_name = env.get("ORES_TEST_DB_DATABASE", "")
    pw = env.get("PGPASSWORD", "")
    if not db_name or not pw:
        return None
    recorded = None
    try:
        out = _psql(env, "-At", "-c",
                    "SELECT extversion FROM pg_extension "
                    "WHERE extname = 'timescaledb';",
                    password=pw, database=db_name, check=False, capture=True)
    except OSError:
        return None
    if out.returncode:
        return None
    version = (out.stdout or "").strip()
    if version:
        recorded = version
    pkglibdir = _server_libdir(env, db_name, pw)
    if pkglibdir is None:
        try:
            probe = subprocess.run(["pg_config", "--pkglibdir"],
                                   capture_output=True, text=True, check=False)
            if probe.returncode == 0 and probe.stdout.strip():
                pkglibdir = probe.stdout.strip()
        except OSError:
            pkglibdir = None
    return {"recorded": recorded, "installed": timescaledb_libraries(pkglibdir)}


def level_of(value, warn_at, critical_at):
    """ok / warn / critical for a number against two thresholds.

    The one place a threshold becomes a level, so a caller renders a colour
    and a caller emits JSON from the same rule."""
    if value is None:
        return "unknown"
    if value >= critical_at:
        return "critical"
    if value >= warn_at:
        return "warn"
    return "ok"


def bootstrap_mode(env):
    """The system.bootstrap_mode setting, or None when it cannot be read.

    True means the provisioning wizard has not run, so the database carries
    seed data only."""
    db_name = env.get("ORES_TEST_DB_DATABASE", "")
    pw = env.get("PGPASSWORD", "")
    if not db_name or not pw:
        return None
    try:
        out = _psql(env, "-At", "-c",
                    "SELECT value FROM ores_variability_system_settings_tbl "
                    "WHERE name = 'system.bootstrap_mode' "
                    "AND valid_to = ores_utility_infinity_timestamp_fn() "
                    "LIMIT 1;",
                    password=pw, database=db_name, check=False, capture=True)
    except OSError:
        return None
    value = (out.stdout or "").strip()
    if out.returncode or not value:
        return None
    return value.lower() == "true"


# --- subcommands ------------------------------------------------------------

def cmd_sql(project_root, env, args, passthrough):
    """Port of run_sql.sh."""
    if args.user == "postgres":
        user = "postgres"
        password = env.get("PGPASSWORD", "")
    else:  # ddl
        user = env.get("ORES_DB_DDL_USER", "")
        password = env.get("ORES_DB_DDL_PASSWORD", "")
        if not user or not password:
            print("error: ORES_DB_DDL_USER / ORES_DB_DDL_PASSWORD not set "
                  "in .env", file=sys.stderr)
            return 1
    if not password:
        print("error: PGPASSWORD not set and not found in .env",
              file=sys.stderr)
        return 1
    db_name = env.get("ORES_TEST_DB_DATABASE", "")
    if not db_name:
        print("error: ORES_TEST_DB_DATABASE not set in .env", file=sys.stderr)
        return 1
    host = env.get("ORES_TEST_DB_HOST", "localhost")
    e = os.environ.copy()
    e.update(env)
    e["PGPASSWORD"] = password
    return subprocess.run(
        ["psql", "-h", host, "-U", user, "-d", db_name] + passthrough,
        env=e).returncode


def cmd_drop(project_root, env, args):
    """Port of drop_database.sh."""
    db_name = args.database
    if db_name in PROTECTED_DBS:
        print(f"error: cannot drop protected database: {db_name}",
              file=sys.stderr)
        return 1
    pw = env.get("PGPASSWORD", "")
    if not pw:
        print("error: PGPASSWORD is required (set via .env)", file=sys.stderr)
        return 1
    out = _psql(env, "-At", "-c",
                f"SELECT 1 FROM pg_database WHERE datname = '{db_name}';",
                password=pw, check=False, capture=True)
    if not (out.stdout or "").strip():
        print(f"Database '{db_name}' does not exist.")
        return 0
    if not check_connections(env, db_name, kill=args.kill):
        return 1
    if not _confirm(f"WARNING: this will DROP database '{db_name}'.",
                    args.yes):
        print("Aborted.")
        return 1
    _psql(env, "-c", f'DROP DATABASE IF EXISTS "{db_name}";', password=pw)
    print(f"Dropped database '{db_name}'.")
    return 0


def cmd_setup(project_root, env, args):
    """Port of setup_database.sh: create db, schema, metadata."""
    sql_dir = project_root / "projects/ores.sql"
    db_name = args.database
    ddl_user = env.get("ORES_DB_DDL_USER", "")
    ddl_password = env.get("ORES_DB_DDL_PASSWORD", "")
    for var, val in [("ORES_DB_DDL_USER", ddl_user),
                     ("ORES_DB_DDL_PASSWORD", ddl_password)]:
        if not val:
            print(f"error: {var} must be set", file=sys.stderr)
            return 1
    roles = {name: env.get(f"ORES_DB_{name}", "")
             for name in ("OWNER_ROLE", "RW_ROLE", "RO_ROLE", "SERVICE_ROLE")}
    for name, val in roles.items():
        if not val:
            print(f"error: ORES_DB_{name} must be set", file=sys.stderr)
            return 1
    pw = env.get("PGPASSWORD", "")
    names = service_names(project_root)

    print(f"--- Phase 1: Creating database {db_name} ---")
    _psql(env, "--set", "ON_ERROR_STOP=on",
          "-v", f"db_name={db_name}",
          "-v", f"owner_role={roles['OWNER_ROLE']}",
          "-v", f"rw_role={roles['RW_ROLE']}",
          "-v", f"ro_role={roles['RO_ROLE']}",
          "-v", f"service_role={roles['SERVICE_ROLE']}",
          "-v", f"ddl_user={ddl_user}",
          "-f", "create_database.sql", password=pw, cwd=str(sql_dir))

    print("--- Phase 2: Setting up schema ---")
    skip = "on" if args.skip_validation else "off"
    schema_args = [
        "--set", "ON_ERROR_STOP=on",
        "-v", f"skip_validation={skip}",
        "-v", f"owner_role={roles['OWNER_ROLE']}",
        "-v", f"rw_role={roles['RW_ROLE']}",
        "-v", f"ro_role={roles['RO_ROLE']}",
        "-v", f"ddl_user={ddl_user}",
        "-v", f"shell_user={env.get('ORES_DB_SHELL_USER', '')}",
        "-v", f"http_user={env.get('ORES_DB_HTTP_USER', '')}",
        "-v", f"compute_wrapper_user={env.get('ORES_DB_COMPUTE_WRAPPER_USER', '')}",
        "-v", f"marketdata_official_user={env.get('ORES_DB_MARKETDATA_OFFICIAL_USER', '')}",
        "-v", f"test_ddl_user={env.get('ORES_TEST_DB_DDL_USER', '')}",
        "-v", f"test_dml_user={env.get('ORES_TEST_DB_USER', '')}",
        "-v", f"marketdata_writer_user={env.get('ORES_MARKETDATA_SERVICE_WRITER_DB_USER', '')}",
    ] + _svc_psql_args(env, names) + [
        "-f", "setup_schema.sql",
    ]
    _psql(env, *schema_args, user=ddl_user, password=ddl_password,
          database=db_name, cwd=str(sql_dir))

    print("--- Phase 3: Populating database metadata ---")
    fingerprint = schema_fingerprint(project_root)
    build_env = env.get("ORES_BUILD_ENVIRONMENT", "local")

    def _git(*gargs, default=""):
        out = subprocess.run(["git", "-C", str(sql_dir)] + list(gargs),
                             capture_output=True, text=True)
        return out.stdout.strip() if out.returncode == 0 else default

    commit = _git("rev-parse", "--short", "HEAD", default="unknown")
    if _git("status", "--porcelain"):
        commit += "-dirty"
    git_date = _git("log", "-1", "--format=%ad",
                    "--date=format:%Y/%m/%d %H:%M:%S", "HEAD",
                    default="unknown")
    print(f"  Schema fingerprint: {fingerprint}")
    print(f"  Build environment: {build_env}")
    print(f"  Git commit:        {commit}")
    print(f"  Git date:          {git_date}")
    _psql(env, "--set", "ON_ERROR_STOP=on", "-c",
          f"INSERT INTO ores_database_info_tbl "
          f"(id, schema_fingerprint, build_environment, git_commit, git_date) "
          f"VALUES (gen_random_uuid(), '{fingerprint}', '{build_env}', "
          f"'{commit}', '{git_date}');",
          password=pw, database=db_name)
    _VALID_ENV_TYPES = {"development", "staging", "production"}
    env_type = env.get("ORES_ENV_TYPE", "development")
    if env_type not in _VALID_ENV_TYPES:
        print(f"  Warning: unknown ORES_ENV_TYPE '{env_type}', defaulting to 'development'",
              file=sys.stderr)
        env_type = "development"
    _psql(env, "-c",
          f"ALTER DATABASE \"{db_name}\" SET ores.env_type = '{env_type}';",
          password=pw, database=db_name)
    print(f"  env_type: {env_type}")
    print(f"\nDatabase {db_name} is ready.")
    return 0


def _recreate(project_root, env, args, log_path):
    """Recreates the database, stating each phase on the terminal and in the log."""
    sql_dir = project_root / "projects/ores.sql"
    db_name = args.database or env.get("ORES_DATABASE_NAME",
                                       "ores_frosty_leaf")
    names = service_names(project_root)

    required = ["ORES_DB_HOST", "PGPASSWORD", "ORES_DB_OWNER_ROLE",
                "ORES_DB_RW_ROLE", "ORES_DB_RO_ROLE", "ORES_DB_SERVICE_ROLE",
                "ORES_DB_DDL_USER",
                "ORES_DB_SHELL_USER", "ORES_DB_HTTP_USER",
                "ORES_DB_READONLY_USER", "ORES_TEST_DB_DDL_USER",
                "ORES_TEST_DB_USER", "ORES_DB_DDL_PASSWORD",
                "ORES_DB_SHELL_PASSWORD", "ORES_DB_HTTP_PASSWORD",
                "ORES_TEST_DB_DDL_PASSWORD", "ORES_TEST_DB_PASSWORD",
                "ORES_DB_READONLY_PASSWORD",
                "ORES_MARKETDATA_SERVICE_WRITER_DB_USER",
                "ORES_MARKETDATA_SERVICE_WRITER_DB_PASSWORD"]
    for svc in names:
        upper = svc.upper() + "_SERVICE"
        required += [f"ORES_{upper}_DB_USER"]
    missing = [v for v in required if not env.get(v)]
    if missing:
        print("error: missing required environment variables:",
              file=sys.stderr)
        for v in missing:
            print(f"  - {v}", file=sys.stderr)
        print("\nRun ./projects/ores.compass/compass.sh env configure to "
              "generate a .env file.", file=sys.stderr)
        return 1

    start = time.time()
    _say("=== ORE Studio Database Recreation ===")
    _say(f"Database name: {db_name}")
    _say(f"Start: {time.strftime('%Y-%m-%d %H:%M:%S')}\n")

    _say("--- Checking for active connections ---")
    if not check_connections(env, db_name, kill=args.kill):
        return 1
    if not _confirm("WARNING: this will DROP all ORES databases and "
                    "recreate from scratch!", args.yes):
        _say("Aborted.")
        return 1

    owner = env["ORES_DB_OWNER_ROLE"]
    env_label = re.sub(r"_owner$", "", re.sub(r"^ores_", "", owner))
    if not env_label:
        print(f"error: could not derive env_label from "
              f"ORES_DB_OWNER_ROLE: {owner}", file=sys.stderr)
        return 1
    pw = env["PGPASSWORD"]

    _say(f"--- Dropping target database: {db_name} ---")
    _psql(env, "-c", f'DROP DATABASE IF EXISTS "{db_name}";', password=pw)

    _psql(env, "-v", f"env_label={env_label}",
          "-f", "drop_roles.sql", password=pw, cwd=str(sql_dir))

    _say("--- Recreating roles and users ---")
    role_args = [
        "-f", "recreate_database.sql",
        "-v", f"owner_role={owner}",
        "-v", f"rw_role={env['ORES_DB_RW_ROLE']}",
        "-v", f"ro_role={env['ORES_DB_RO_ROLE']}",
        "-v", f"service_role={env['ORES_DB_SERVICE_ROLE']}",
        "-v", f"ddl_user={env['ORES_DB_DDL_USER']}",
        "-v", f"shell_user={env['ORES_DB_SHELL_USER']}",
        "-v", f"http_user={env['ORES_DB_HTTP_USER']}",
        "-v", f"readonly_user={env['ORES_DB_READONLY_USER']}",
        "-v", f"test_ddl_user={env['ORES_TEST_DB_DDL_USER']}",
        "-v", f"test_dml_user={env['ORES_TEST_DB_USER']}",
        "-v", f"ddl_password={env['ORES_DB_DDL_PASSWORD']}",
        "-v", f"shell_password={env['ORES_DB_SHELL_PASSWORD']}",
        "-v", f"http_password={env['ORES_DB_HTTP_PASSWORD']}",
        "-v", f"test_ddl_password={env['ORES_TEST_DB_DDL_PASSWORD']}",
        "-v", f"test_dml_password={env['ORES_TEST_DB_PASSWORD']}",
        "-v", f"ro_password={env['ORES_DB_READONLY_PASSWORD']}",
        "-v", f"marketdata_writer_user={env['ORES_MARKETDATA_SERVICE_WRITER_DB_USER']}",
        "-v", f"marketdata_writer_password={env['ORES_MARKETDATA_SERVICE_WRITER_DB_PASSWORD']}",
    ] + _svc_psql_args(env, names) + _placed_password_args(project_root, names) + [
        "-v", f"db_name={db_name}",
    ]
    _psql(env, *role_args, password=pw, cwd=str(sql_dir))

    setup_ns = argparse.Namespace(database=db_name,
                                  skip_validation=args.no_sql_validation)
    rc = cmd_setup(project_root, env, setup_ns)
    if rc:
        return rc

    # The JetStream store outlives the database, so the workflow service
    # still holds start messages that name the tenants the recreate just
    # deleted. The database is already wiped here, so a purge that cannot
    # run is a warning, not a failure: returning non-zero would report the
    # completed wipe as the thing that broke.
    _say("\n--- Clearing this environment's JetStream ---")
    try:
        import nats_purge
        rc = nats_purge.run([], project_root)
        if rc != 0:
            print("Warning: JetStream was not cleared; stale work may be "
                  "replayed into the new database.", file=sys.stderr)
    except (ImportError, OSError) as e:
        print(f"Warning: JetStream was not cleared ({e}); stale work may be "
              f"replayed into the new database.", file=sys.stderr)

    mins, secs = divmod(int(time.time() - start), 60)
    _say("\n=== Database recreation complete ===")
    _say(f"Duration: {mins}m {secs:02d}s")
    # Every service role was created without a password, because the environment
    # file no longer carries one. Saying it here is the difference between an
    # operator who runs the next step and one who reads a pooler fault.
    _say("\nThe deployment's secrets are not provisioned: run "
          "./compass.sh vault provision before starting the services.")
    _say(f"\nLog: {log_path}")
    return 0


def cmd_recreate(project_root, env, args):
    """Recreates the database, keeping what it prints in a log.

    The setup applies every schema and populate script the checkout holds, so
    the terminal would carry a torrent nobody reads. The whole stream goes to a
    file under the checkout's tmp directory, the terminal states where it is,
    and a failure prints the end of it: an operator reads the reason without
    opening anything, and reads the rest when they want to.
    """
    path = _log_path(project_root, env, "db_recreate")
    print(f"📝 Database recreation log: {path} (tail -f to follow)")
    try:
        _open_log(path)
        return _recreate(project_root, env, args, path)
    except subprocess.CalledProcessError as exc:
        _report_failure(path, exc)
        return 1
    finally:
        _close_log()


def _reset(project_root, env, sql_body, extra_args, label, warning,
           assume_yes):
    if not env.get("PGPASSWORD") or not env.get("ORES_TEST_DB_DATABASE"):
        print("error: PGPASSWORD and ORES_TEST_DB_DATABASE must be set "
              "(run compass env configure).", file=sys.stderr)
        return 1
    print(f"=== {label} ===")
    print(warning)
    if not _confirm("", assume_yes):
        print("Aborted.")
        return 1
    with tempfile.NamedTemporaryFile("w", suffix=".sql", delete=False) as f:
        f.write(sql_body)
        tmp = f.name
    try:
        ns = argparse.Namespace(user="postgres")
        rc = cmd_sql(project_root, env, ns, ["-f", tmp] + extra_args)
    finally:
        os.unlink(tmp)
    if rc == 0:
        print(f"\n=== {label} complete ===")
    return rc


def cmd_reset_system(project_root, env, args):
    """Port of reset_system.sh."""
    sql = ("\\set ON_ERROR_STOP on\n"
           "SELECT * FROM ores_iam_set_tenant_fn('system');\n"
           "SELECT ores_iam_reset_system_fn();\n")
    return _reset(project_root, env, sql, [],
                  "System bootstrap reset",
                  "This purges ALL non-system tenants, soft-deletes system "
                  "admin accounts,\nand re-enables bootstrap mode. The "
                  "SystemProvisionerWizard fires on next start.",
                  args.yes)


def cmd_reset_tenant(project_root, env, args):
    """Port of reset_tenant.sh."""
    sql = ("\\set ON_ERROR_STOP on\n"
           "SELECT * FROM ores_iam_set_tenant_fn('system');\n"
           "SELECT ores_iam_reset_tenant_bootstrap_fn(:'tenant_code');\n")
    return _reset(project_root, env, sql,
                  ["-v", f"tenant_code={args.tenant}"],
                  f"Tenant bootstrap reset: {args.tenant}",
                  "This resets the tenant's provisioned data and re-enables "
                  "its bootstrap mode;\nthe tenant record, admin account and "
                  "base reference data are preserved.",
                  args.yes)


# --- entry point ------------------------------------------------------------

def schema_sync(project_root, info):
    """Compare the database's schema fingerprint with the checkout's.

    Returns (expected_fingerprint, label, ansi_colour_code, warning_or_none).
    'compass bearings', 'compass db status' and 'compass env status' all use
    it, so the wording stays in one place."""
    _C_GREEN = "\033[32m"
    _C_RED = "\033[31m"
    _C_RESET = "\033[0m"
    expected = schema_fingerprint(project_root)
    actual = info.get("schema_fingerprint", "")
    if actual == expected:
        return expected, f"in sync ({actual})", _C_GREEN, None
    warn = (f"{_C_RED}⚠  Database schema {actual or '(none)'} does not match this "
            f"checkout's {expected} — run: compass services stop && "
            f"compass db recreate -y -k{_C_RESET}")
    return expected, f"out of sync (database {actual or '(none)'}, checkout {expected})", _C_RED, warn


def schema_match_required(env):
    """Whether a mismatch must stop the caller rather than warn it.

    A deployment must not serve a database its code was not built against, so
    the strict answer is the safe one and can be asked for by setting
    ORES_REQUIRE_SCHEMA_MATCH, here or in the environment. The default is the
    developer's: a checkout that has moved past its database still starts, so
    the mismatch can be seen working rather than only read about."""
    return bool(env.get("ORES_REQUIRE_SCHEMA_MATCH") or
                os.environ.get("ORES_REQUIRE_SCHEMA_MATCH"))


def check_schema_in_sync(project_root, env):
    """Warn, loudly, when the database was built from other SQL.

    Returns True when the caller may start. A mismatch prints a banner naming
    both fingerprints, the commit the database was built from and the fix, and
    then lets the caller continue; it returns False only when
    ORES_REQUIRE_SCHEMA_MATCH asks for the strict answer, which a deployment
    and continuous integration do."""
    info = database_info(env)
    expected = schema_fingerprint(project_root)
    if info and info.get("schema_fingerprint") == expected:
        print(f"✅ Database schema fingerprint {expected} matches this checkout.")
        return True
    actual = info.get("schema_fingerprint") if info else None
    built = (f"built from commit {info.get('git_commit', '?')} at {info.get('git_date', '?')}"
             if info else "unreachable, or never stamped by compass db recreate")
    required = schema_match_required(env)
    rule = "=" * 78
    print(rule, file=sys.stderr)
    if required:
        print("REFUSING TO START: the database schema does not match this checkout.",
              file=sys.stderr)
    else:
        print("WARNING: the database schema does not match this checkout.", file=sys.stderr)
        print("  The services start anyway, because ORES_REQUIRE_SCHEMA_MATCH is not set.",
              file=sys.stderr)
        print("  Queries against a table that moved will fail, and the rest of the",
              file=sys.stderr)
        print("  product is unaffected. Set ORES_REQUIRE_SCHEMA_MATCH=1 to refuse.",
              file=sys.stderr)
    print(f"  Expected schema fingerprint (this checkout): {expected}", file=sys.stderr)
    print(f"  Actual schema fingerprint (database)       : {actual or '(none)'}", file=sys.stderr)
    print(f"  Database {env.get('ORES_TEST_DB_DATABASE', '?')}: {built}", file=sys.stderr)
    print("  Fix: compass services stop && compass db recreate -y -k", file=sys.stderr)
    print(rule, file=sys.stderr)
    return not required


def cmd_db_status(project_root, env):
    """Print a full database health overview."""
    db_name = env.get("ORES_TEST_DB_DATABASE", "")
    pw = env.get("PGPASSWORD", "")

    try:
        import ui
    except ImportError:
        ui = None

    def _header(text):
        if ui:
            return ui.header(text)
        return f"\033[1;36m{text}\033[0m"

    def _ycmd(text):
        if ui:
            return ui.ycmd(text)
        return f"\033[33m{text}\033[0m"

    def _col(code, text):
        return f"{code}{text}\033[0m"

    _C_GREEN  = ui.GREEN  if ui else "\033[32m"
    _C_YELLOW = ui.YELLOW if ui else "\033[33m"
    _C_RED    = ui.RED    if ui else "\033[31m"
    _C_CYAN   = ui.CYAN   if ui else "\033[36m"
    _C_RESET  = ui.RESET  if ui else "\033[0m"

    def _cyan(text):   return f"{_C_CYAN}{text}{_C_RESET}"
    def _green(text):  return f"{_C_GREEN}{text}{_C_RESET}"
    def _yellow(text): return f"{_C_YELLOW}{text}{_C_RESET}"
    def _red(text):    return f"{_C_RED}{text}{_C_RESET}"

    print(_header("🗄️  compass db status"))
    print()

    if not db_name or not pw:
        print(_red("❌  DB credentials not configured (ORES_TEST_DB_DATABASE / PGPASSWORD missing)"))
        print(f"    {_ycmd('compass db recreate -y -k')}")
        return 1

    # ── Schema / restore info ─────────────────────────────────────────────────

    info = database_info(env)
    if not info:
        print(_red(f"❌  Database unreachable: {db_name}"))
        print(f"    {_ycmd('compass services stop && compass db recreate -y -k')}")
        return 1

    expected, drift_label, drift_ansi, drift_warn = schema_sync(project_root, info)
    drift_str = f"{drift_ansi}{drift_label}{_C_RESET}" if drift_ansi else drift_label

    print(f"📦  Schema")
    print()
    def _restored_rag(restored_at):
        try:
            dt = datetime.strptime(restored_at, "%Y-%m-%d %H:%M")
        except (ValueError, TypeError):
            return restored_at
        age_hours = (datetime.now() - dt).total_seconds() / 3600
        level = level_of(age_hours, RESTORED_WARN_HOURS,
                         RESTORED_CRITICAL_HOURS)
        col = {"ok": _green, "warn": _yellow}.get(level, _red)
        return col(f"{restored_at}  ({age_hours:.0f}h ago)")

    print(f"    fingerprint: {_cyan(info['schema_fingerprint'] or '(none)')}  (checkout {expected})")
    print(f"    restored  : {_restored_rag(info['restored_at'])}")
    print(f"    built from: {_cyan(info['git_commit'][:12] if info['git_commit'] else '?')}  ({info['git_date']})")
    print(f"    schema    : {drift_str}")
    if drift_warn:
        print(f"    {drift_warn}")

    ext = timescaledb_state(env)
    if ext is not None:
        label, level = timescaledb_verdict(ext["recorded"], ext["installed"])
        colour = {"ok": _green, "none": _cyan}.get(level, _red)
        print(f"    timescaledb: {colour(label)}")
        if level == "critical":
            print(f"    {_ycmd(TIMESCALEDB_FIX)}")
    print()

    def _query(sql):
        try:
            out = _psql(env, "-At", "-c", sql,
                        password=pw, database=db_name, check=False, capture=True)
            if out.returncode:
                return None
            return (out.stdout or "").strip()
        except OSError:
            return None

    # ── Bootstrap mode ────────────────────────────────────────────────────────

    boot_val = bootstrap_mode(env)
    print(f"🔧  Bootstrap mode")
    print()
    if boot_val is None:
        print(f"    {_yellow('? (could not read)')}")
    elif boot_val:
        print(f"    {_yellow('true')}  — system provisioning wizard not yet run")
        print(f"    {_ycmd('compass db setup')} or run the provisioning wizard")
    else:
        print(f"    {_green('false')}  — system provisioned")
    print()

    # ── Tenants ───────────────────────────────────────────────────────────────

    tenant_rows = _query(
        "SELECT code, status, to_char(valid_from,'YYYY-MM-DD') "
        "FROM ores_iam_tenants_tbl "
        "WHERE valid_to = ores_utility_infinity_timestamp_fn() "
        "AND id <> ores_utility_system_tenant_id_fn() "
        "ORDER BY valid_from;"
    )
    print(f"🏢  Tenants (non-system)")
    print()
    if not tenant_rows:
        print(f"    {_yellow('(none)')}")
    else:
        for row in tenant_rows.splitlines():
            parts = (row.split("|") + ["", ""])[:3]
            code, status, created = parts[0], parts[1], parts[2]
            status_str = _green(status) if status == "active" else _yellow(status)
            print(f"    {_cyan(code)}  [{status_str}]  created {created}")
    print()

    # ── Connections ───────────────────────────────────────────────────────────

    conn_total = _query("SELECT count(*) FROM pg_stat_activity;")
    conn_max = _query("SHOW max_connections;")
    print(f"🔌  Connections")
    print()
    if conn_total is None or conn_max is None:
        print(f"    {_yellow('? (could not read)')}")
    else:
        total, cap = int(conn_total), int(conn_max)
        pct = (total / cap * 100) if cap else 0
        level = level_of(pct, CONNECTION_WARN_PERCENT,
                         CONNECTION_CRITICAL_PERCENT)
        col = {"ok": _green, "warn": _yellow}.get(level, _red)
        print(f"    total: {col(f'{total} / {cap}')}  ({pct:.0f}% used)")
        by_env = _query(
            "SELECT datname, count(*) FROM pg_stat_activity "
            "WHERE datname IS NOT NULL GROUP BY datname "
            "ORDER BY count(*) DESC;"
        )
        if by_env:
            print(f"    by environment:")
            for row in by_env.splitlines():
                name, n = (row.split("|") + [""])[:2]
                marker = _green(" ← this env") if name == db_name else ""
                print(f"      {_cyan(f'{name:<26}')} {n:>4}{marker}")
        if pct >= 85:
            print(f"    {_red(f'⚠  Connection pool nearly exhausted ({pct:.0f}% used)')}")
            print(f"    {_red('   consider stopping idle environments (compass services stop)')}")
        elif pct >= 60:
            print(f"    {_yellow(f'⚠  Connection usage elevated ({pct:.0f}% used)')}")
    print()

    # ── Counts ────────────────────────────────────────────────────────────────

    print(f"📊  Data counts")
    print()

    def _count(sql, label, warn_zero=False):
        val = _query(sql)
        if val is None:
            print(f"    {label:<20} {_yellow('?')}")
            return
        n = int(val) if val.isdigit() else 0
        col = _yellow(val) if (warn_zero and n == 0) else _cyan(val)
        print(f"    {label:<20} {col}")

    _count(
        "SELECT count(*) FROM ores_refdata_parties_tbl "
        "WHERE valid_to = ores_utility_infinity_timestamp_fn();",
        "parties", warn_zero=True
    )
    _count(
        "SELECT count(*) FROM ores_iam_accounts_tbl "
        "WHERE valid_to = ores_utility_infinity_timestamp_fn() "
        "AND account_type NOT IN ('service','algorithm','llm');",
        "user accounts", warn_zero=True
    )
    _count(
        "SELECT count(*) FROM ores_refdata_currencies_tbl "
        "WHERE valid_to = ores_utility_infinity_timestamp_fn();",
        "currencies", warn_zero=True
    )
    print()

    return 0


def run(argv, project_root: Path, env_file: Path | None = None) -> int:
    ap = argparse.ArgumentParser(
        prog="compass db",
        description="Provision pillar: database lifecycle "
                    "(.sql sources stay in projects/ores.sql/).")
    sub = ap.add_subparsers(dest="subcmd", required=True)

    sub.add_parser("status", help="Show database health overview: "
                              "schema version, drift, bootstrap state, tenants, counts")

    rc = sub.add_parser("recreate",
                        help="Drop and recreate the database, roles and "
                             "schema from scratch")
    rc.add_argument("-D", "--database", default=None,
                    help="Database name (default: ORES_DATABASE_NAME)")
    rc.add_argument("-y", "--yes", action="store_true",
                    help="Skip confirmation prompt")
    rc.add_argument("-k", "--kill", action="store_true",
                    help="Kill active connections first")
    rc.add_argument("--no-sql-validation", action="store_true",
                    help="Skip input validation in seed functions (faster)")

    st = sub.add_parser("setup", help="Create database, schema and metadata "
                                      "(roles must already exist)")
    st.add_argument("database", help="Database name")
    st.add_argument("--skip-validation", action="store_true")

    dr = sub.add_parser("drop", help="Drop a database safely")
    dr.add_argument("database", help="Database name")
    dr.add_argument("-y", "--yes", action="store_true")
    dr.add_argument("-k", "--kill", action="store_true")

    sq = sub.add_parser("sql", help="Run psql against the database "
                                    "(remaining args pass through)")
    sq.add_argument("-u", "--user", choices=["postgres", "ddl"],
                    default="postgres")

    rs = sub.add_parser("reset-system",
                        help="Return the system to pre-bootstrap state")
    rs.add_argument("-y", "--yes", action="store_true")

    rt = sub.add_parser("reset-tenant",
                        help="Reset a tenant's provisioned data and "
                             "re-enable its bootstrap")
    rt.add_argument("-t", "--tenant", required=True,
                    help="Tenant code (e.g. ores.dev.local3)")
    rt.add_argument("-y", "--yes", action="store_true")

    args, passthrough = ap.parse_known_args(argv)
    if passthrough and passthrough[0] == "--":
        passthrough = passthrough[1:]

    env = load_env(project_root, env_file)
    validate_env_version(project_root, env)

    if args.subcmd == "status":
        return cmd_db_status(project_root, env)
    if args.subcmd == "recreate":
        return cmd_recreate(project_root, env, args)
    if args.subcmd == "setup":
        return cmd_setup(project_root, env, args)
    if args.subcmd == "drop":
        return cmd_drop(project_root, env, args)
    if args.subcmd == "sql":
        return cmd_sql(project_root, env, args, passthrough)
    if args.subcmd == "reset-system":
        return cmd_reset_system(project_root, env, args)
    if args.subcmd == "reset-tenant":
        return cmd_reset_tenant(project_root, env, args)
    return 1
