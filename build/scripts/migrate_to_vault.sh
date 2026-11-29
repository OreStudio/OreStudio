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
# writes it to three places at once -- the database role, the IAM credential
# that signs the service in, and the vault -- and each service reads it from the
# vault at start.
#
# This script is the order, and nothing else. The writing is the provisioner's,
# because the three places must move in one act: a script that wrote them
# itself would be a second statement of the rule, and the first time the two
# disagreed the roles would hold one password and the vault another.
#
# Re-running it recreates the database, so it loses the tenant's data. That is
# the price of the roles being recreated without passwords, and it is said here
# rather than discovered later.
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
    echo "  found  ${legacy} database password(s) in .env: the old world's. The vault"
    echo "         owns them from here, and the provisioner invents a new value per"
    echo "         service rather than carrying them over, because a value written"
    echo "         before a recreate is a value the role may not hold."
fi
[ -x "${vault_bin}" ] || die "no vault binary at ${vault_bin}: run ./compass.sh build"
[ -f "${keys}/vault.kek.version" ] || die "no vault key material in ${keys}"

# The status line names each unit and its state; the pattern is built from the
# environment's own label, so this works in any worktree.
wait_for_service() {
    local label="${ORES_ENV_NAME:-}"
    local deadline=$((SECONDS + 300))
    local status
    while [ $SECONDS -lt $deadline ]; do
        status="$(compass services status)"
        if printf '%s\n' "${status}" \
            | grep -qE "^ +running +ores\.$1\.service-${label}( |$)"; then
            echo "  ready  $1"
            return 0
        fi
        sleep 5
    done
    echo "  failed $1 did not become ready in 300s: compass services logs $1" >&2
    return 1
}

echo "--- 1/5 stopping the fleet"
compass services stop || true

echo "--- 2/5 recreating the database; this drops the tenant's data"
compass db recreate -y -k || die "the recreate failed: read the line above"

# The vault cannot answer its own request and IAM has to exist before the vault
# does, so those two start before anything can be provisioned.
echo "--- 3/5 starting iam and vault, which carry placed passwords"
compass services start ores.iam.service || true
compass services start ores.vault.service || true
wait_for_service iam || die "iam must run before provisioning: it is the vault's tenant"
wait_for_service vault || die "the vault must run: it is the process that seals the values"

# The writing is the provisioner's and not this script's: the role, the IAM
# credential, the vault, the two placed passwords and the pooler's user list all
# move in its one act. A script that wrote them itself would be a second
# statement of that rule, and the first disagreement between the two leaves the
# roles holding one password and the vault another.
echo "--- 4/5 provisioning the secrets into the roles, IAM and the vault"
compass vault provision || die "provisioning failed: read the reason above, then run it again"

# A fleet started on roles the provisioner did not write is a fleet of password
# failures, so the vault is asked what it holds before the fleet is.
python3 - "${root}" <<'CHECK_VAULT'
import subprocess
import sys
from pathlib import Path

root = Path(sys.argv[1])
sys.path.insert(0, str(root / "projects/ores.compass/src"))
from compass_db import load_env

env = load_env(root, None)
command = ("select (select count(*) from ores_vault_consumers_tbl) || ' ' || "
           "(select count(*) from ores_vault_secrets_tbl)")
done = subprocess.run(
    ["psql", "-h", env.get("PGHOST", "localhost"), "-p", env.get("PGPORT") or "5432",
     "-U", "postgres", "-d", env.get("ORES_DATABASE_NAME", ""), "-t", "-A", "-c", command],
    capture_output=True, text=True, env={**env, "PGPASSWORD": env.get("PGPASSWORD", "")})
consumers, secrets = (done.stdout.split() + ["0", "0"])[:2]
print(f"  vault   {consumers} consumer(s), {secrets} secret(s)")
if done.returncode != 0 or consumers == "0" or secrets == "0":
    sys.stderr.write(done.stderr)
    sys.exit("  failed  the vault holds nothing: nothing can authenticate, "
             "so the fleet was not started")
CHECK_VAULT

echo "--- 5/5 starting the fleet"
compass services start || true

echo
echo "=== Done. Each service reads its database password from the vault as it starts."
echo "    Next: compass smoke ticks    # provisions a tenant, without recreating"
echo
echo "    If a service reports 'password authentication failed', it started before"
echo "    provisioning wrote its role: run compass services restart and read"
echo "    build/output/${preset}/publish/log/ores.<service>.service.0.log."
