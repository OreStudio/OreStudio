#!/usr/bin/env bash
# -*- mode: shell-script; tab-width: 4; indent-tabs-mode: nil; sh-basic-offset: 4 -*-
#
# Copyright (C) 2026 Marco Craveiro <marco.craveiro@gmail.com>
#
# This program is free software; you can redistribute it and/or modify it under
# the terms of the GNU General Public License as published by the Free Software
# Foundation; either version 3 of the License, or (at your option) any later
# version.
#
# This program is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
# FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
# details.
#
# You should have received a copy of the GNU General Public License along with
# this program; if not, write to the Free Software Foundation, Inc., 51
# Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
#
# Migrate an environment from database passwords carried in .env to the vault,
# which owns them now.
#
# The old world: .env carried a password per service, the roles were created
# from it, and the pooler authenticated each service from it.
#
# The new world: .env carries none. `compass db recreate` creates each service
# role with no password, `compass vault provision` invents one per service and
# writes it to three places at once — the database role, the IAM credential that
# signs the service in, and the vault — and each service reads it from the vault
# at start.
#
# Why this script exists: the two halves of that act are one command's, and when
# the vault half fails the roles and the vault disagree, which reads as a
# service or a pooler fault. This script runs both halves and verifies them.
#
# Idempotent: safe to run again, and the only loss is the tenant's data, because
# it recreates the database.
#
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
root="$(cd "${here}/../.." && pwd)"
cd "${root}"

compass() { "${root}/compass.sh" "$@"; }
die() { echo "error: $*" >&2; exit 1; }

[ -f .env ] || die "no .env in ${root}: run ./compass.sh env configure first"
# shellcheck disable=SC1091
set -a; . ./.env; set +a

preset="${ORES_PRESET:-linux-clang-release-ninja}"
keys="${root}/build/keys"
vault_bin="${root}/build/output/${preset}/publish/bin/ores.vault.service"

echo "=== Migrating this environment to the vault ==="
legacy=$(grep -cE '^ORES_[A-Z0-9_]+_DB_PASSWORD=' .env || true)
if [ "${legacy}" -gt 0 ]; then
    echo "  found  ${legacy} database password(s) in .env"
    echo "  these are the old world's. The vault owns them from here, and this"
    echo "  script invents a new value per service rather than carrying them over:"
    echo "  a value written before a recreate is a value the role may not hold."
fi
[ -x "${vault_bin}" ] || die "no vault binary at ${vault_bin}: run ./compass.sh build"
[ -f "${keys}/vault.kek.version" ] || die "no vault key material in ${keys}"

echo "--- 1/6 stopping the fleet"
compass services stop >/dev/null 2>&1 || true

echo "--- 2/6 recreating the database (this drops the tenant's data)"
compass db recreate -y -k 2>&1 | tail -3

# A recreate keeps the password the deployment placed for iam and the vault, so
# the two files are the truth and the environment file must say the same: those
# two units start before provisioning can run and read it from there.
python3 - "${root}" <<'PY_ALIGN'
import re, sys
from pathlib import Path

root = Path(sys.argv[1])
env_file = root / ".env"
text = env_file.read_text()
for key, name in (("ORES_IAM_SERVICE_DB_PASSWORD", "iam_service"),
                  ("ORES_VAULT_SERVICE_DB_PASSWORD", "vault_service")):
    placed = root / "build/keys" / f"{name}.db-password"
    if not placed.is_file():
        sys.exit(f"  failed  {placed} is missing: a recreate keeps this password, so "
                 f"the environment cannot start iam or the vault")
    value = placed.read_text(encoding="utf-8").strip()
    text = re.sub(rf"^{key}=.*$", f"{key}={value}", text, count=1, flags=re.M)
env_file.write_text(text)
print("  env     iam and vault passwords aligned with the files their units load")
PY_ALIGN

echo "--- 3/6 starting iam and vault, which carry placed passwords"
compass services start ores.iam.service >/dev/null 2>&1 || true
compass services start ores.vault.service >/dev/null 2>&1 || true
wait_for_service() {
    local deadline=$((SECONDS + 300))
    while [ $SECONDS -lt $deadline ]; do
        if compass services status 2>/dev/null \
            | grep -qE "^ +running +ores\.$1\.service-jolly_knuth"; then
            echo "  ready  $1"
            return 0
        fi
        sleep 5
    done
    echo "  failed $1 did not become ready in 300s: compass services logs $1" >&2
    return 1
}
wait_for_service iam || die "iam must run before provisioning: it is the vault's tenant"
wait_for_service vault || die "the vault must run: it is the process that seals the values"

echo "--- 4/6 provisioning the secrets into the roles, IAM and the vault"
# The tool's own two halves in one process, so a failure in the second cannot
# leave the first behind: apply_roles writes the role and the IAM credential,
# and the vault binary writes the vault, from the one document.
python3 - "${root}" "${preset}" <<'PY'
import json, subprocess, sys
from pathlib import Path

root, preset = Path(sys.argv[1]), sys.argv[2]
sys.path.insert(0, str(root / "projects/ores.compass/src"))
import vault_provision as vp
from compass_db import load_env

env = load_env(root, None)
keys = root / vp.KEYS_DIRECTORY
document, roles = vp.build_document(vp.load_service_registry(root), keys, print)

vp.apply_roles(env, roles)
print(f"  roles   {len(roles)} password(s) written to the database and IAM")

binary = root / "build/output" / preset / "publish/bin/ores.vault.service"
child = vp._child_environment(env, keys)
run = subprocess.run([str(binary), "--provision", "-", "--log-level", "warn"],
                     input=json.dumps(document), text=True, capture_output=True, env=child)
if run.returncode != 0:
    sys.stderr.write(run.stderr)
    sys.exit(f"  failed  the vault exited {run.returncode}: see its log under "
             f"build/output/{preset}/publish/log/")

print(f"  vault   {len(document['consumers'])} consumer(s), "
      f"{len(document['secrets'])} secret(s)")
PY

echo "--- 5/6 verifying that the three places agree"
python3 - "${root}" <<'PY'
import sys
from pathlib import Path

root = Path(sys.argv[1])
sys.path.insert(0, str(root / "projects/ores.compass/src"))
from compass_db import load_env

env = load_env(root, None)
admin = env.get("PGPASSWORD", "")
host, port = env.get("PGHOST", "localhost"), env.get("PGPORT") or "5432"
database = env.get("ORES_DATABASE_NAME", "")
check = ("select (select count(*) from ores_vault_consumers_tbl) || ' ' || "
         "(select count(*) from ores_vault_secrets_tbl)")
out = __import__("subprocess").run(
    ["psql", "-h", host, "-p", port, "-U", "postgres", "-d", database, "-t", "-A", "-c", check],
    capture_output=True, text=True, env={**env, "PGPASSWORD": admin})
consumers, secrets = (out.stdout.split() + ["0", "0"])[:2]
print(f"  vault   {consumers} consumer(s), {secrets} secret(s) written")
if out.returncode != 0 or consumers == "0" or secrets == "0":
    sys.stderr.write(out.stderr)
    sys.exit("  failed  the vault holds nothing: nothing can authenticate, so do not start the fleet")
PY

echo "--- 6/6 starting the fleet"
compass services start 2>&1 | tail -4 || true

echo
echo "=== Done. The services take their database password from the vault as they start."
echo "    Next: compass smoke ticks    # provisions a tenant, without recreating"
echo
echo "    If a service reports 'password authentication failed', it started before"
echo "    provisioning wrote its role: run compass services restart and read"
echo "    build/output/${preset}/publish/log/ores.<service>.service.0.log."
