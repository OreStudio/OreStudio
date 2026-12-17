"""Provision the deployment's own custody material, and rotate it.

A service cannot ask for the database password it needs to start, because asking
is what needs the password. The circle is broken where the keys already are:
`ores.vault.service --provision` reads one document from a pipe and writes it
with the key encryption key it holds. This module builds that document and hands
it over, and it makes the values it writes.

One value, four homes, one act. A service proves the same password to its
database role and to IAM, which keeps a hash of it, and the transaction pooler
authenticates it from the verifier the server derived. So a run invents a
password per service and writes it to the role, to the IAM credential, to the
verifier the pooler reads under ``build/keys``, and to the vault. A value that
reaches three of those four is a service nobody can sign in, which is why they
are not separate steps.

Because a run invents every value, running it rotates every password: the units
and the pooler read theirs at start, so a run is followed by a restart of the
fleet. Rotation is what a second run is for; provisioning a new service and
rotating an old one are the same act.

The two services that cannot ask keep a credential file instead of a vault entry:
the vault, which would have to answer its own request, and IAM, which has to
exist before the vault does.

Provisioning acts as the database's own administrator, because a role cannot set
its own password to a value it does not know. It therefore needs PGPASSWORD, and
the deployment's shell account is not involved.
"""

from __future__ import annotations

import base64
import json
import os
import secrets
import subprocess
import sys
from pathlib import Path

import vault_credentials
from service_registry import SELF_PROVISIONING
from service_registry import load_service_registry

# The services whose password never enters the vault: they cannot ask for it, so
# each gets a credential file instead.

# The vault's key encryption key, transport key and the version that says which
# key a write uses. The service reads them from here, and so does provisioning.
KEYS_DIRECTORY = "build/keys"

# Where a person keeps the secrets only they can issue: one directory per placed
# folder, and nothing generated. A checkout that states no other directory reads
# them from build/keys, which is where they were kept before this was a setting;
# the point of stating one is that a secret issued by a provider or a publisher
# need not be copied into every checkout that resolves it.
PLACED_SECRETS_VARIABLE = "ORES_SECRETS_DIR"


# Where a person keeps them when the checkout says nothing and the directory
# exists: the platform's own config home, which is outside every checkout. It is
# a convention rather than a setting so that a new environment gets the pattern
# by having the directory, and a checkout that states nothing and has no
# directory keeps reading build/keys, as it did before any of this.
def default_placed_secrets_dir() -> Path | None:
    candidate = Path.home() / ".config" / "ores" / "secrets"
    return candidate if candidate.is_dir() else None


def placed_directory(flag: str | None, stated: str, keys_dir: Path) -> Path:
    """Where the folders a person fills are read from, in the order they win.

    The flag, then the variable the environment states, then the person's config
    home when it exists, and the checkout's own keys last. The last two are what
    let an environment adopt the store without stating anything, and what keep a
    checkout that has neither reading exactly what it read before.
    """
    if flag:
        return Path(flag)
    if stated:
        return Path(stated)
    return default_placed_secrets_dir() or keys_dir


# How a service's own key pair is named under the keys directory.
KEY_SUFFIX = ".vault.key"

# What the pooler authenticates a service with: the verifier the server derived,
# which is not a password and is useless without one.
VERIFIER_SUFFIX = "db-verifier"
PUBLIC_SUFFIX = ".vault.pub"


# The credential a unit that cannot ask reads its own password from, which is
# the name the runner looks for in the directory the deployment places.
PASSWORD_CREDENTIAL = "db-password"

# Where a person drops the keys the public publishers issued: one file per
# secret, named as the secret is. A run stores each one, so a key that ORE had
# to obtain from a publisher never enters the environment file.
PUBLISHER_KEY_DIRECTORY = "publishers"

# The kind label a provider's client secret carries, so a screen or an operator
# reads what a value is for without reading its path a second time.
CLIENT_SECRET_KIND = "client_secret"

# Where a deployment states the identity providers it offers: one JSON document
# per provider, beside the folders a person fills rather than inside one. A
# client id names a client somebody registered at the provider, so no run can
# invent it and no checkout should hold it; the secret the client needs is the
# file =identity_providers/<code>=, which the vault seals like any other value.
PROVIDER_DEFINITIONS_DIRECTORY = "provider_definitions"

# The fields a provider definition must state. The rest are derived.
PROVIDER_REQUIRED_FIELDS = ("code", "tenant", "issuer", "client_id")


def write_password_credential(keys_dir: Path, psql_var: str, password: str) -> Path:
    """Places the password of a service that cannot ask the vault for it.

    Only the two that have to start before the vault answers reach this: the
    vault itself, and IAM, which the vault waits for. The file is read-only to
    its owner, and the unit is given it as a credential rather than through the
    environment file, which no longer carries a value.
    """
    path = keys_dir / f"{psql_var}.{PASSWORD_CREDENTIAL}"
    path.write_text(password, encoding="utf-8")
    path.chmod(0o600)
    return path


def consumer_key_paths(keys_dir: Path, psql_var: str) -> tuple[Path, Path]:
    """The private and public halves of one consumer's key pair."""
    return (keys_dir / f"{psql_var}{KEY_SUFFIX}", keys_dir / f"{psql_var}{PUBLIC_SUFFIX}")


def ensure_consumer_key(keys_dir: Path, psql_var: str, announce) -> Path:
    """Generates the consumer's key pair when it is absent, and answers the public half.

    The pair is generated once and kept: a copy that a run replaced would have to
    be re-registered with the vault, and the value already stored for it would be
    sealed to a key nobody holds.
    """
    private, public = consumer_key_paths(keys_dir, psql_var)
    vault_credentials._generate_pair(keys_dir, private.name, public.name, announce)
    return public


def invent_password() -> str:
    """A database password, made by the step that puts it in both places.

    The environment file names the vault's entry and not its value, so the value
    has to be made where it can reach every place that checks it: the role, the
    IAM credential that the same value signs a service in with, and the vault.
    """
    return secrets.token_urlsafe(24)


def declared_publisher_keys(service) -> list[str]:
    """The publisher keys a unit declares, in the order the registry names them."""
    raw = service.get("publisher_keys", "")
    return [name.strip() for name in raw.split(",") if name.strip()]


def placed_secret_folders(service) -> list[str]:
    """The folders a unit's own secrets are placed from, one file per secret.

    A provider's client secret is obtained from the provider, not invented by a
    run, the same way a publisher's key is: a person places the file and the run
    stores it under the folder's name with the unit's account as its owner. The
    vault keeps the value and the key the unit proves itself with decides who
    reads it.
    """
    raw = service.get("placed_secrets", "")
    return [name.strip() for name in raw.split(",") if name.strip()]


def build_document(services, keys_dir: Path, placed_dir: Path, announce,
                   environment: str = "development") -> tuple[dict, list[dict]]:
    """The document the vault writes, and the roles it belongs with.

    Each database service gets a fresh password, so a run rotates them all.
    Rotation and provisioning are one act on purpose: two steps would leave the
    vault, the role and the IAM credential disagreeing if one of them failed, and
    the next run is what repairs any of them.

    A unit that holds no database gets no role, and still gets a consumer: the
    adapter that reads the public publishers opens a key sealed to the account it
    acts for, and the vault answers a consumer, never a name. A unit that states
    a password secret but holds no database also gets a password, because it
    signs in to IAM: the password is stored under the name the unit states, and
    only the hash IAM compares is set, since there is no role to rotate.

    A secret is named by a short path: services/<psql_var>_password for a unit
    that holds a database, because a screen walks a folder at a time and a
    namespace three levels deep turns a list into a walk. A unit that holds none
    states the name its password lives under. The labels say what the secret is,
    and never repeat the path.

    A unit that reads a public publisher declares the keys it needs, and each one
    is stored from the file a person placed under =publishers/<name>= in the
    placed directory: the publisher issued it to a person, so no run invents it,
    and a declared key with no file is named rather than silently left out. These
    are the only secrets a run stores that it did not make.

    The second list is what the caller needs to set the same values on the
    database roles, which is the half this module cannot do itself. An entry
    whose unit holds no database leaves its psql_var empty, and then only the IAM
    credential is set.
    """
    consumers: list[dict] = []
    secrets: list[dict] = []
    roles: list[dict] = []

    for service in services:
        psql_var = service.get("psql_var", "")
        env_key = service.get("env_key", "")
        account = service.get("email", "")
        # A unit that holds a database runs as the account named for it, and a
        # unit that holds none is still a consumer when it names one.
        consumer = service.get("vault_consumer", "") or account
        if not consumer:
            continue

        holds_database = bool(psql_var and env_key)
        if holds_database:
            password = invent_password()
            roles.append({
                "name": account,
                "psql_var": psql_var,
                "user": f"{{ORES_{env_key}_DB_USER}}",
                "username": f"{{ORES_{env_key}_DB_USER}}",
                "value": password,
            })

            if psql_var in SELF_PROVISIONING:
                # A service that cannot ask the vault still needs a value, and
                # the environment file no longer carries one. It goes where the
                # deployment places credentials, by the name the runner looks
                # for.
                continue

        # A unit that holds no database still signs in to IAM, and states the
        # name its password lives under. Nothing is derived from a role here,
        # because there is no role: the account stands on its own.
        password_secret = service.get("password_secret", "")
        if not holds_database and password_secret:
            account_var = service.get("account_var", "")
            if not account_var:
                # The name the account signs in with is the one the deployment
                # states, and without that name there is no account to set a
                # credential on.
                announce(f"  secret  {password_secret}: the unit states no account_var, so "
                         f"no account owns it and no credential is set")
            else:
                password = invent_password()
                # The environment states a unit's account in the variable named
                # from its psql variable, so account_var is the psql name and the
                # file spells the environment name out of it.
                env_name = f"ORES_DB_{account_var.upper()}"
                roles.append({
                    "name": account,
                    "psql_var": "",
                    "user": f"{{{env_name}}}",
                    "username": f"{{{env_name}}}",
                    "value": password,
                })
                secrets.append({
                    "name": password_secret,
                    "owner": account,
                    "value": password,
                    "labels": {"kind": "service_password", "environment": environment},
                })

        # The adapter that reads a public publisher holds no database and still
        # needs a key pair: the publisher's key is sealed to the account the
        # unit acts for.
        public = ensure_consumer_key(keys_dir, psql_var or consumer.split("@")[0], announce)
        consumers.append({
            "name": consumer,
            "actor": account,
            "public_key": base64.b64encode(public.read_bytes()).decode("ascii"),
        })
        for folder in placed_secret_folders(service):
            placed = placed_dir / folder
            if not placed.is_dir():
                announce(f"  keys    {folder}/: no directory at {placed}, so this unit's "
                         f"secrets are placed by hand or not at all")
                continue
            for path in sorted(placed.iterdir()):
                if not path.is_file() or path.name.startswith("."):
                    continue
                secrets.append({
                    "name": f"{folder}/{path.name}",
                    "owner": account,
                    "value": path.read_text(encoding="utf-8").strip(),
                    "labels": {"kind": CLIENT_SECRET_KIND},
                })

        for name in declared_publisher_keys(service):
            # A publisher's key is placed by the same rule as a provider's
            # secret: a person reads it out of a console, so it is read from the
            # store a person fills and not from the checkout.
            path = placed_dir / PUBLISHER_KEY_DIRECTORY / name
            if not path.is_file():
                announce(f"  keys    {name}: no file at {path}, so this publisher "
                         f"is placed by hand or not at all")
                continue
            secrets.append({
                "name": f"publishers/{name}",
                "owner": account,
                "value": path.read_text(encoding="utf-8").strip(),
                "labels": {"kind": "api_key"},
            })

        if not holds_database:
            continue
        secrets.append({
            "name": f"services/{psql_var}_password",
            "owner": account,
            "value": password,
            "labels": {
                "kind": "database",
                "environment": environment,
            },
        })

    return {"consumers": consumers, "secrets": secrets}, roles



def _refresh_placed_in_env(env_file, keys_dir) -> None:
    """Writes the two placed passwords into the environment file.

    The units read them from there and from their credential files; the run has
    just invented both, so a copy the file still carries is the previous one.
    """
    import re
    if env_file is None or not env_file.is_file():
        return
    text = env_file.read_text(encoding="utf-8")
    for key, name in (("ORES_IAM_SERVICE_DB_PASSWORD", "iam_service"),
                      ("ORES_VAULT_SERVICE_DB_PASSWORD", "vault_service")):
        placed = keys_dir / f"{name}.db-password"
        if not placed.is_file():
            continue
        value = placed.read_text(encoding="utf-8").strip()
        text = re.sub(rf"^{key}=.*$", f"{key}={value}", text, count=1, flags=re.M)
    env_file.write_text(text, encoding="utf-8")
    env_file.chmod(0o600)


def database(env: dict):
    """A psql that runs one statement against the environment's own database.

    The administrative password is the deployment's, so it comes from the
    environment or the file and fails loudly when it is absent."""
    host = env.get("ORES_DB_HOST", "localhost")
    name = env.get("ORES_TEST_DB_DATABASE", "")
    password = env.get("PGPASSWORD", "")
    if not password:
        print("error: PGPASSWORD is set neither in the environment nor in .env",
              file=sys.stderr)
        raise SystemExit(1)

    child = os.environ.copy()
    child.update(env)
    child["PGPASSWORD"] = password

    def psql(*args):
        done = subprocess.run(
            ["psql", "-h", host, "-U", "postgres", "-d", name, "-v", "ON_ERROR_STOP=1"]
            + list(args), text=True, capture_output=True, env=child)
        if done.returncode != 0:
            print(f"error: {done.stderr.strip()}", file=sys.stderr)
            raise SystemExit(done.returncode)
        return done.stdout
    return psql


def apply_roles(env: dict, roles: list[dict]) -> None:
    """Puts one value into every place that checks it, for every role.

    A service proves the same value twice: it logs in to its database role, and
    it signs in to IAM, which compares it against the account's stored hash. The
    two must move together, so they move in one statement list. The pooler also
    needs the value, but only as the verifier the server derived from it, which
    is read back after the rotation and written where the pooler looks.
    """
    psql = database(env)

    accounts = {
        line.strip() for line in
        psql("-t", "-A", "-c",
             "select username from ores_iam_accounts_tbl "
             "where valid_to = ores_utility_infinity_timestamp_fn()").splitlines()
        if line.strip()
    }

    statements = []
    for role in roles:
        user = env.get(role["user"].strip("{}"), "")
        if not user:
            continue
        value = role["value"].replace("'", "''")
        if role["psql_var"]:
            statements.append(f"ALTER ROLE \"{user}\" WITH PASSWORD '{value}';")
        if user in accounts:
            statements.append(
                f"select ores_iam_service_account_credential_set_fn('{user}', '{value}');")
        elif not role["psql_var"]:
            print(f"  account {user}: the database holds no such account, so no credential is "
                  f"set", file=sys.stderr)
    if statements:
        psql("-q", "-c", "\n".join(statements))
    print(f"  roles   {len(statements)} statement(s) applied")

    # The verifier the server derived, which is what the pooler authenticates a
    # client with. It is not a password: without the plaintext it is useless.
    users = [env.get(r["user"].strip("{}"), "") for r in roles]
    users = [u for u in users if u]
    if not users:
        return
    listed = ", ".join(f"'{u}'" for u in users)
    rows = psql("-t", "-A", "-F", "|", "-c",
                f"select usename, passwd from pg_shadow where usename in ({listed})")
    verifiers = {}
    for line in rows.splitlines():
        if "|" in line:
            name, verifier = line.split("|", 1)
            verifiers[name.strip()] = verifier.strip()
    print(f"  pooler  {len(verifiers)} verifier(s) read")
    return verifiers


def _child_environment(env: dict, keys_dir: Path) -> dict:
    """The environment the vault's own process runs with.

    It is the file's, because the unit's is drawn from the same file, plus the
    directory the platform states its credentials in — which on this host is the
    checkout's own key directory, the deployment's master copy.
    """
    child = os.environ.copy()
    child.update(env)
    child["CREDENTIALS_DIRECTORY"] = str(keys_dir)

    # PostgreSQL itself, not the pooler: a run rewrites the passwords the
    # pooler's user list was built from, so a pooler asked during the run would
    # refuse the password this run just invented. The restart that follows
    # rebuilds that list.
    child["ORES_VAULT_SERVICE_DB_HOST"] = env.get("ORES_DB_HOST", "localhost")
    child["ORES_VAULT_SERVICE_DB_PORT"] = env.get("PGPORT") or "5432"

    # The vault's own password is not in the environment file any more: it is the
    # file the deployment places, and the unit reads it as a credential. This
    # invocation is not the unit, so it is handed the same value the way the
    # option mapper reads it.
    # The file, and not the environment file, because a run has just invented this
    # value: a copy the environment file still carries is the password the role
    # held before the run, and presenting it is a refused login.
    own = keys_dir / "vault_service.db-password"
    if own.is_file():
        child["ORES_VAULT_SERVICE_DB_PASSWORD"] = own.read_text(encoding="utf-8").strip()

    # The vault reads its own password as the credential the unit places under
    # the name `db-password` (LoadCredential=db-password:<file>). This run is not
    # the unit, so it places the same value under the same name; without it the
    # verb exits non-zero having written nothing, and the roles it already
    # rewrote are left holding a password the vault never received.
    named = keys_dir / "db-password"
    if own.is_file() and child.get("ORES_VAULT_SERVICE_DB_PASSWORD"):
        named.write_text(child["ORES_VAULT_SERVICE_DB_PASSWORD"], encoding="utf-8")
        named.chmod(0o600)
    return child


def restart_pooler(env: dict) -> None:
    """Rebuilds the pooler's user list from the passwords this run invented.

    The pooler authenticates each service with the verifier the server holds, so
    a list built before the run names the passwords the run replaced. Restarting
    it is the step that makes the new ones usable, and it belongs here rather
    than in the operator's hands: nothing else knows the values just changed.
    A host that runs no pooler has no unit to restart, which is not a failure.
    """
    label = env.get("ORES_ENV_NAME", "")
    if not label:
        return

    import systemctl_bus

    systemctl_bus.adopt_transport_setting(env)
    unit = f"ores-pooler-{label}.service"
    done = systemctl_bus.run(["--user", "restart", unit],
                             capture_output=True, text=True, check=False)
    if done.returncode == 0:
        print("  pooler  restarted on the new passwords")
    else:
        print("  pooler  not restarted; start it before the services that "
              "resolve at start", file=sys.stderr)


def acceptance_advice(missing: list[str], awaiting_bootstrap: bool) -> tuple[list[str], bool]:
    """The lines that report the publishers whose terms nobody has accepted.

    Each entry of missing is a publisher code and its terms page, separated by
    a tab. A database awaiting its bootstrap has no administrator yet, so no
    acceptance can be recorded, and bootstrap setup records one for every public
    source unless given --no-accept-terms: the advice says so instead of asking
    for a manual step. A bootstrapped database still missing acceptances was set
    up with --no-accept-terms, or a publisher was added later, so the advice
    names the manual route. The flag returned says whether the lines warn.
    """
    if not missing:
        return ["  accepts every publisher whose terms are stated has accepted them"], False

    if awaiting_bootstrap:
        return [
            f"  accepts {len(missing)} publisher(s) hold terms nobody has accepted yet;",
            "          the database awaits its bootstrap, which accepts them:",
            "          bootstrap setup accepts every public source's terms as the",
            "          new administrator, unless run with --no-accept-terms.",
            "          Nothing is left to do by hand.",
        ], False

    lines = [f"  accepts {len(missing)} publisher(s) hold terms nobody has accepted:"]
    for line in missing:
        code, _, url = line.partition("\t")
        lines.append(f"          {code:<20} {url}")
    lines += [
        "          The database was bootstrapped with --no-accept-terms, or these",
        "          publishers were added later. A read of a cache dataset carrying",
        "          one of these licences is refused until its terms are accepted.",
        "          A person reads each page first, then records the acceptance in",
        "          the shell, signed in as an administrator, with one of:",
        "",
        "            provider_terms_operations accept-provider-terms <publisher>",
        "            provider_terms_operations accept-all",
        "",
        "          Accept the terms this way, not with an update of your own: the",
        "          digest covers the terms page, the credit the terms require and",
        "          whether they allow the values to be stored, so a digest written",
        "          by hand matches nothing and the read goes on refusing.",
        "          An agent accepts a publisher only where a person states that",
        "          its terms were read, and records that person, never itself.",
    ]
    return lines, True


def report_missing_acceptances(env: dict) -> None:
    """Names the publishers whose terms nobody has accepted.

    A read of a cache is refused for a dataset that carries a licence nobody accepted,
    and each refusal names one licence, so a deployment that recorded no
    acceptance learns about them one publisher at a time, at the moment a cache
    is wanted. Naming them together, at provisioning, turns a run of refusals
    into one instruction.

    The acceptance is a person's act. This reports what is missing and how it is
    recorded; it accepts nothing itself.
    """
    host = env.get("ORES_DB_HOST", "localhost")
    database = env.get("ORES_TEST_DB_DATABASE", "")
    child = os.environ.copy()
    child.update(env)
    if not database:
        print("  accepts not checked: ORES_TEST_DB_DATABASE names no database",
              file=sys.stderr)
        return

    def read(query: str):
        return subprocess.run(
            ["psql", "-h", host, "-U", "postgres", "-d", database,
             "-v", "ON_ERROR_STOP=1", "-t", "-A", "-c", query],
            text=True, capture_output=True, env=child)

    done = read("select code || E'\\t' || terms_url "
                "from ores_marketdata_providers_tbl "
                "where tenant_id = ores_utility_system_tenant_id_fn() "
                "and valid_to = ores_utility_infinity_timestamp_fn() "
                "and terms_url <> '' and terms_accepted_digest = '' "
                "order by code")
    if done.returncode != 0:
        print(f"  accepts the publishers could not be read: {done.stderr.strip()}",
              file=sys.stderr)
        return
    missing = [line for line in done.stdout.splitlines() if line.strip()]

    mode = read("select value from ores_variability_system_settings_tbl "
                "where tenant_id = ores_utility_system_tenant_id_fn() "
                "and name = 'system.bootstrap_mode' "
                "and valid_to = ores_utility_infinity_timestamp_fn()")
    if mode.returncode != 0:
        print(f"  accepts the bootstrap flag could not be read: {mode.stderr.strip()}",
              file=sys.stderr)
    awaiting_bootstrap = mode.returncode == 0 and mode.stdout.strip().lower() == "true"

    lines, warns = acceptance_advice(missing, awaiting_bootstrap)
    print("\n".join(lines), file=sys.stderr if warns else sys.stdout)


def _sql_literal(value: str) -> str:
    """@p value as a SQL string literal, with its quotes doubled."""
    return "'" + str(value).replace("'", "''") + "'"


def _stated_tenants(document: dict) -> list[str]:
    """The tenants a document names, one or several, each written once."""
    stated = document.get("tenants") or document.get("tenant") or []
    names = [stated] if isinstance(stated, str) else list(stated)
    seen = []
    for name in names:
        name = str(name).strip()
        if name and name not in seen:
            seen.append(name)
    return seen


def load_provider_definitions(placed_dir: Path, announce) -> list[dict]:
    """The identity providers a deployment states, one JSON document each.

    The document says what a deployment knows and a run cannot: which client it
    registered at the provider, which tenant offers that provider, and which
    issuer answers. A document that states no client id is named and left alone,
    because a provider written with an empty client id is a door that refuses
    every person who tries it."""
    directory = placed_dir / PROVIDER_DEFINITIONS_DIRECTORY
    if not directory.is_dir():
        return []
    providers = []
    for path in sorted(directory.glob("*.json")):
        try:
            document = json.loads(path.read_text(encoding="utf-8"))
        except json.JSONDecodeError as error:
            announce(f"  {path.name}: not JSON ({error}); left alone")
            continue
        missing = [field for field in PROVIDER_REQUIRED_FIELDS
                   if not str(document.get(field, "")).strip()]
        if missing:
            announce(f"  {path.name}: no {', '.join(missing)}; left alone")
            continue
        # A deployment may offer one provider to several tenants, and the
        # document states one or a list. The row is written per tenant, because
        # a provider belongs to a tenant and the gateway resolves a request to
        # the tenant of the host the browser used.
        document["tenants"] = _stated_tenants(document)
        if not document["tenants"]:
            announce(f"  {path.name}: names no tenant; left alone")
            continue
        document["display_name"] = document.get("display_name") or document["code"].title()
        document["scopes"] = document.get("scopes") or "openid email profile"
        document["client_secret_ref"] = (document.get("client_secret_ref")
                                         or f"identity_providers/{document['code']}")
        document["allowed_email_domains"] = document.get("allowed_email_domains") or ""
        providers.append(document)
    return providers


def apply_providers(env: dict, providers: list[dict], announce) -> None:
    """Writes the provider row a deployment states, once per tenant.

    A row that is already there is left exactly as it is: provisioning is what
    puts the row back after a database is recreated, not what overwrites an
    administrator's edit. A tenant the deployment does not have is named rather
    than invented, because a provider row belongs to a tenant and the gateway
    resolves a sign-in to the tenant of the host the browser used."""
    if not providers:
        return
    psql = database(env)
    infinity = "ores_utility_infinity_timestamp_fn()"
    # The row names who wrote it, and the store refuses a name that is no
    # account: provisioning writes as the deployment's own IAM service account,
    # which every environment states.
    actor = (env.get("ORES_IAM_SERVICE_DB_USER", "")
             or env.get("ORES_DB_SERVICE_ROLE", "")
             or "system")
    for provider in providers:
        code = _sql_literal(provider["code"])
        for tenant_name in _stated_tenants(provider):
            tenant = _sql_literal(tenant_name)
            live = psql("-t", "-A", "-c",
                        "select count(*) from ores_iam_identity_providers_tbl "
                        f"where code = {code} and valid_to = {infinity} "
                        "and tenant_id in (select id from ores_iam_tenants_tbl "
                        f"where code = {tenant} and valid_to = {infinity})").strip()
            if live != "0":
                announce(f"  {provider['code']}: stated already for {tenant_name}; "
                         "left alone")
                continue
            known = psql("-t", "-A", "-c",
                         "select count(*) from ores_iam_tenants_tbl "
                         f"where code = {tenant} and valid_to = {infinity}").strip()
            if known == "0":
                announce(f"  {provider['code']}: no tenant {tenant_name}; left alone")
                continue
            domains = (_sql_literal(provider["allowed_email_domains"])
                       if provider["allowed_email_domains"] else "null")
            psql("-c",
                 "insert into ores_iam_identity_providers_tbl ("
                 "id, tenant_id, version, code, display_name, issuer, client_id, "
                 "client_secret_ref, scopes, allowed_email_domains, is_enabled, "
                 "modified_by, performed_by, change_reason_code, change_commentary, "
                 "valid_from, valid_to) select gen_random_uuid(), t.id, 0, "
                 f"{code}, {_sql_literal(provider['display_name'])}, "
                 f"{_sql_literal(provider['issuer'])}, "
                 f"{_sql_literal(provider['client_id'])}, "
                 f"{_sql_literal(provider['client_secret_ref'])}, "
                 f"{_sql_literal(provider['scopes'])}, {domains}, true, "
                 f"{_sql_literal(actor)}, {_sql_literal(actor)}, "
                 "'system.new_record', "
                 "'The deployment states this provider at provisioning', "
                 f"now(), {infinity} "
                 "from ores_iam_tenants_tbl t "
                 f"where t.code = {tenant} and t.valid_to = {infinity}")
            announce(f"  {provider['code']}: written for {tenant_name}")


def run(argv, project_root: Path, env_file: Path | None = None) -> int:
    import argparse

    from compass_db import load_env

    ap = argparse.ArgumentParser(
        prog="compass vault",
        description="Write the deployment's own secrets into the vault: one "
                    "consumer and one password per database service, before "
                    "any service holds a token.")
    sub = ap.add_subparsers(dest="subcmd", required=True)

    pv = sub.add_parser("provision",
                        help="Write each database service's password and consumer "
                             "key into the vault")
    pv.add_argument("--dry-run", action="store_true",
                    help="Print the document the vault would be handed, with "
                         "each value's length rather than the value")
    pv.add_argument("--preset", default=None,
                    help="CMake preset holding the vault binary (default: "
                         "ORES_PRESET from .env)")
    pv.add_argument("--keys-dir", default=None,
                    help=f"Where the key pairs live (default: {KEYS_DIRECTORY})")
    pv.add_argument("--secrets-dir", default=None,
                    help=f"Where the secrets only a person can issue are kept, one "
                         f"directory per placed folder (default: {PLACED_SECRETS_VARIABLE} "
                         f"from .env, else ~/.config/ores/secrets when it exists, "
                         f"else the keys directory)")

    args = ap.parse_args(argv)
    env = load_env(project_root, env_file)
    keys_dir = Path(args.keys_dir) if args.keys_dir else project_root / KEYS_DIRECTORY
    keys_dir.mkdir(parents=True, exist_ok=True)
    # The placed secrets are read, never written: a directory that is not there
    # is a deployment that has not been given them, which the run says.
    placed_dir = placed_directory(args.secrets_dir,
                                  env.get(PLACED_SECRETS_VARIABLE, ""),
                                  keys_dir)

    def announce(message):
        print(message)

    services = load_service_registry(project_root)
    document, roles = build_document(services, keys_dir, placed_dir, announce,
                                     env.get("ORES_ENV_TYPE", "development"))

    if not document["consumers"]:
        print("error: nothing to provision — the registry names no database "
              "service", file=sys.stderr)
        return 1

    if args.dry_run:
        shown = {
            "consumers": document["consumers"],
            "secrets": [{"name": s["name"], "owner": s["owner"],
                         "value": f"<{len(s['value'])} characters>",
                         "labels": s["labels"]}
                        for s in document["secrets"]],
            "roles": [{"user": r["user"], "value": f"<{len(r['value'])} characters>"}
                      for r in roles],
        }
        print(json.dumps(shown, indent=2))
        return 0

    preset = args.preset or env.get("ORES_PRESET", "")
    if not preset:
        print("error: no preset — pass --preset <preset> or set ORES_PRESET "
              "via compass env configure", file=sys.stderr)
        return 1
    binary = project_root / "build/output" / preset / "publish/bin/ores.vault.service"
    if not binary.is_file():
        print(f"error: no vault binary at {binary}", file=sys.stderr)
        print("       build it with: ./compass.sh build ores.vault.service",
              file=sys.stderr)
        return 1

    # The roles and the IAM credentials first, in one statement list, because a
    # vault that holds a value the role does not is a service that resolves a
    # password the database refuses.
    verifiers = apply_roles(env, roles) or {}
    apply_providers(env, load_provider_definitions(placed_dir, announce), announce)
    for role in roles:
        user = env.get(role["user"].strip("{}"), "")
        if role["psql_var"] in SELF_PROVISIONING:
            write_password_credential(keys_dir, role["psql_var"], role["value"])
        if user in verifiers:
            path = keys_dir / f"{role['psql_var']}.{VERIFIER_SUFFIX}"
            path.write_text(verifiers[user], encoding="utf-8")
            path.chmod(0o600)

    # The two placed passwords have just been rewritten, and the units for iam
    # and the vault read them from the environment file as well as from their
    # credential files. Leaving the file behind is a fleet that presents the
    # password the roles held before this run.
    _refresh_placed_in_env(env_file or (project_root / ".env"), keys_dir)

    print(f"  keys    {len(verifiers)} verifier(s) and the two placed passwords")
    print(f"  vault   {len(document['consumers'])} consumers, "
          f"{len(document['secrets'])} secrets")
    run_vault = subprocess.run(
        [str(binary), "--provision", "-", "--log-level", "warn"],
        input=json.dumps(document), text=True, capture_output=True,
        env=_child_environment(env, keys_dir))
    for line in run_vault.stdout.splitlines():
        print(f"  wrote   {line}")
    if run_vault.returncode != 0:
        for line in run_vault.stderr.splitlines():
            print(f"  failed  {line}", file=sys.stderr)
        if not run_vault.stdout.strip() and not run_vault.stderr.strip():
            # The verb reports through its log, and an invocation that writes
            # nothing has left the reason there rather than on a stream. Say so,
            # because a silent non-zero reads as "nothing happened".
            log = (project_root / "build/output" / preset / "publish/log" /
                   "ores.vault.service.log")
            print(f"  failed  the vault exited {run_vault.returncode} and wrote "
                  f"nothing", file=sys.stderr)
            if log.is_file():
                print(f"  failed  see {log}", file=sys.stderr)
                tail = log.read_text(encoding="utf-8", errors="replace").splitlines()[-5:]
                for line in tail:
                    print(f"  failed  {line}", file=sys.stderr)
        return run_vault.returncode

    restart_pooler(env)
    # Last, because it is the one step a run cannot do for the deployment: the
    # acceptances are a person's act, and a fleet that holds none refuses every
    # read of a cache with a message that names one licence at a time.
    report_missing_acceptances(env)
    return 0
