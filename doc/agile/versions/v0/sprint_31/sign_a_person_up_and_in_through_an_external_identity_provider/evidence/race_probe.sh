#!/bin/bash
# -*- mode: sh; tab-width: 4; indent-tabs-mode: nil -*-
#
# Two tenants provisioned at once, with the interleaving made deterministic.
#
# The race needs two provisions to pass the "does any tenant hold the
# registration mark" check before either commits its claim. Left to timing that
# needs the two to land inside a sub-millisecond window, which is why a night of
# CI with forty suites sees two or three lose and a pair run by hand usually
# does not. This script states the interleaving instead of hoping for it:
# session A provisions a tenant and holds its transaction open, and session B
# provisions another while A's claim is still uncommitted.
#
# A is the only artificial part, and it is what "at once" means: a provision
# that has not committed is invisible to the check, and A's commit is what makes
# B's insert collide. The statements each session runs are the ones the
# provisioner runs.
#
# Run it against a tree whose provisioner nominates, and a session fails with
# tenants_registration_default_tenant_uniq_idx. Run it against a provisioner
# that leaves the installation's choice alone, and both succeed.
#
# The database it measures is the shared test database, so it puts both back:
# the tenants it provisioned are purged and the mark it cleared is restored to
# the tenant that held it. A verifier that leaves its fixture changed makes the
# next suite read a state nobody created.

set -u

REPO_ROOT="$(cd "$(dirname "$0")" && while [ ! -e .git ] && [ "$(pwd)" != "/" ]; do cd ..; done; pwd)"
cd "$REPO_ROOT" || exit 1

set -a
# shellcheck disable=SC1091
source ./.env
set +a

export PGPASSWORD="${ORES_TEST_DB_PASSWORD}"
DB="${ORES_TEST_DB_DATABASE}"
USER_="${ORES_TEST_DB_USER}"
HOST_="${ORES_TEST_DB_HOST:-localhost}"
HOLD="${1:-3}"

psql_test() {
    psql -h "$HOST_" -U "$USER_" -d "$DB" -v ON_ERROR_STOP=1 -q "$@"
}

# The tenant that held the mark before the run, so the run can hand it back.
# MARKED_BEFORE is set once LOGDIR exists, below.

remember_mark() {
    psql_test -At -c "
        select coalesce(string_agg(id::text, ','), '')
        from ores_iam_tenants_tbl
        where is_registration_default
          and valid_to = ores_utility_infinity_timestamp_fn();
    " > "$MARKED_BEFORE"
}

restore_mark() {
    local holder
    holder="$(cat "$MARKED_BEFORE")"
    [ -n "$holder" ] || return 0
    psql_test -At -c "
        select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, false);
        select set_config('app.current_actor',
            coalesce((select username from ores_iam_accounts_tbl
                      where shared and valid_to = ores_utility_infinity_timestamp_fn()
                      order by username limit 1), ''), false);
        select ores_iam_tenants_nominate_registration_default_fn('$holder'::uuid);
    " >/dev/null
}

# Purge a tenant this run created, so the fixture holds what it held before.
#
# Two statements, not one: the purge disables a rule on the tenants table, and
# PostgreSQL refuses that while a statement is still reading it.
purge_tenant() {
    local code="$1" id
    id="$(psql_test -At -c "
        select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, false);
        select id::text
        from ores_iam_tenants_tbl
        where code = '$code'
          and valid_to = ores_utility_infinity_timestamp_fn();
    " | tail -1)"
    [ -n "$id" ] || return 0
    psql_test -At -c "
        select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, false);
        select ores_iam_purge_tenant_fn('$id'::uuid);
    " >/dev/null
    # The purge clears what the tenant holds; its own row belongs to the system
    # tenant, so a delete closes it.
    psql_test -At -c "
        select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, false);
        delete from ores_iam_tenants_tbl where id = '$id'::uuid;
    " >/dev/null
}

clear_mark() {
    psql_test -c "
        select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, false);
        select set_config('app.current_actor',
            coalesce((select username from ores_iam_accounts_tbl
                      where shared and valid_to = ores_utility_infinity_timestamp_fn()
                      order by username limit 1), ''), false);
        insert into ores_iam_tenants_tbl (
            id, tenant_id, version, code, name, type, description, hostname, status,
            is_registration_default, modified_by, performed_by, change_reason_code,
            change_commentary)
        select id, tenant_id, version, code, name, type, description, hostname, status,
               false, modified_by, performed_by, 'system.update',
               'Probe: clear the registration mark'
        from ores_iam_tenants_tbl
        where is_registration_default
          and valid_to = ores_utility_infinity_timestamp_fn();
    " >/dev/null
}

provision_held() {
    local code="$1"
    psql -h "$HOST_" -U "$USER_" -d "$DB" -v ON_ERROR_STOP=1 -q -At -c "
        begin;
        select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, false);
        select 'provisioned ' || tenant_id::text
        from ores_iam_provision_tenant_fn('production', '$code', '$code', '$code');
        select pg_sleep($HOLD);
        commit;
    "
}

provision() {
    local code="$1"
    psql -h "$HOST_" -U "$USER_" -d "$DB" -v ON_ERROR_STOP=1 -q -At -c "
        begin;
        select set_config('app.current_tenant_id', ores_utility_system_tenant_id_fn()::text, false);
        select 'provisioned ' || tenant_id::text
        from ores_iam_provision_tenant_fn('production', '$code', '$code', '$code');
        commit;
    "
}

STAMP="$(date +%s)"
LOGDIR="$(mktemp -d)"
MARKED_BEFORE="$LOGDIR/marked_before"

remember_mark
clear_mark

echo "Session A provisions race_probe_a_$STAMP and holds its transaction for ${HOLD}s"
provision_held "race_probe_a_$STAMP" >"$LOGDIR/a" 2>&1 &
pid_a=$!
sleep 1

echo "Session B provisions race_probe_b_$STAMP while A is still open"
provision "race_probe_b_$STAMP" >"$LOGDIR/b" 2>&1 &
pid_b=$!

wait "$pid_a"; rc_a=$?
wait "$pid_b"; rc_b=$?

echo "--- session A: exit $rc_a"
grep -v '^NOTICE:' "$LOGDIR/a"
echo "--- session B: exit $rc_b"
grep -v '^NOTICE:' "$LOGDIR/b"

purge_tenant "race_probe_a_$STAMP"
purge_tenant "race_probe_b_$STAMP"
restore_mark

if [ "$rc_a" -eq 0 ] && [ "$rc_b" -eq 0 ]; then
    echo "RESULT: both provisions succeeded."
    exit 0
else
    echo "RESULT: a provision failed."
    exit 1
fi
