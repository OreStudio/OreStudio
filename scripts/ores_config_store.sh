#!/usr/bin/env bash
#
# Package, install or deploy the host's ORE Studio config store.
#
# The store is ~/.config/ores. It holds the values only a person can issue: a
# provider's client secret, a publisher's API key or user name. Every
# environment on the host reads it when it provisions its vault, so a new host
# needs the directory and nothing else from the checkout that made it.
#
# The store holds live credentials. The archive this script writes is mode 0600,
# the deploy verb streams it over SSH so that no copy is left on either disk, and
# no verb prints a value.
#
# Usage:
#   ./scripts/ores_config_store.sh package [--store DIR] [--out DIR]
#   ./scripts/ores_config_store.sh install ARCHIVE [--store DIR] [--force]
#   ./scripts/ores_config_store.sh deploy HOST [OPTIONS]
#
# Options:
#   --store DIR         the store to package or the directory to install into
#                       (default: $HOME/.config/ores)
#   --out DIR           where package writes the archive (default: $HOME)
#   --remote-store PATH the store on the remote host (default: ~/.config/ores)
#   --force             replace a store that is not empty, keeping the old one
#                       beside it as <path>.bak-<UTC timestamp>
#
# Examples:
#   ./scripts/ores_config_store.sh package
#   ./scripts/ores_config_store.sh install ~/ores-config-newton-20261201T120000Z.tar.gz
#   ./scripts/ores_config_store.sh deploy newton
#
# After a deploy, provision the vault on that host: the files are the input, and
# the vault's own sealing key, consumer pairs and service passwords are made
# there. The rows that consume a placed secret - an identity provider's client
# id and redirect URIs, for example - are database data, so a deploy does not
# create them.
#
set -euo pipefail

readonly DEFAULT_STORE="${HOME}/.config/ores"
readonly DEFAULT_REMOTE_STORE="~/.config/ores"

die() {
    printf 'error: %s\n' "$*" >&2
    exit 1
}

usage() {
    awk 'NR > 2 && /^set -euo/ { exit } NR > 2 { sub(/^# ?/, ""); print }' \
        "${BASH_SOURCE[0]}"
}

require_cmd() {
    command -v "$1" >/dev/null 2>&1 || die "'$1' is not installed."
}

file_count() {
    find "$1" -type f | wc -l | tr -d ' '
}

# Every entry of an archive this script accepts is a relative path below the
# store. Anything else is refused before it is extracted.
check_archive_entries() {
    local archive="$1" names types entry line
    names="$(tar -tzf "$archive")" || die "the archive cannot be read."
    while IFS= read -r entry; do
        case "$entry" in
            ./*) ;;
            *) die "the archive names '$entry', which is not below the store." ;;
        esac
        case "$entry" in
            *'/..'*|*'/../'*) die "the archive names '$entry', which leaves the store." ;;
        esac
    done <<< "$names"

    # A store of placed files holds files and directories. A link, a device or a
    # pipe in the archive would put something in the store that no verb here made
    # and that the mode pass does not touch.
    types="$(tar -tvzf "$archive")" || die "the archive cannot be read."
    while IFS= read -r line; do
        case "${line:0:1}" in
            -|d) ;;
            *) die "the archive holds an entry that is not a file or a directory: $line" ;;
        esac
    done <<< "$types"
}

normalise_modes() {
    local dir="$1"
    find "$dir" -type d -exec chmod 700 {} +
    find "$dir" -type f -exec chmod 600 {} +
}

list_files() {
    local dir="$1"
    find "$dir" -type f -printf '  %P\n' | sort
}

check_store() {
    local store="$1"
    [[ -d "$store" ]] || die "no store at '$store'. The path is stated by --store."
    [[ "$(file_count "$store")" -gt 0 ]] || die "the store at '$store' holds no file."
}

# Moves an existing store aside, so that a forced install replaces the tree
# rather than merging into it and leaving a value nobody is reading.
rotate_existing() {
    local target="$1" kept
    kept="${target}.bak-$(date -u +%Y%m%dT%H%M%SZ)"
    mv "$target" "$kept"
    printf 'kept the previous store as %s\n' "$kept"
}

verify_checksum() {
    local archive="$1" sums recorded expected
    sums="${archive}.sha256"
    if [[ ! -f "$sums" ]]; then
        printf 'warning: no %s; the archive is not verified.\n' "$(basename "$sums")" >&2
        return
    fi
    expected="$(basename "$archive")"
    recorded="$(awk '{print $2}' "$sums" | sed 's/^\*//')"
    [[ "$recorded" == "$expected" ]] \
        || die "the checksum names '$recorded', not '$expected'."
    ( cd "$(dirname "$archive")" && sha256sum -c --quiet "$(basename "$sums")" ) \
        || die "the archive does not match its checksum."
}

cmd_package() {
    local store="$DEFAULT_STORE" out="$HOME" archive size
    while [[ $# -gt 0 ]]; do
        case "$1" in
            --store) store="$2"; shift 2 ;;
            --out) out="$2"; shift 2 ;;
            -h|--help) usage; exit 0 ;;
            *) die "unknown option '$1' for package." ;;
        esac
    done
    require_cmd tar
    require_cmd sha256sum
    check_store "$store"
    mkdir -p "$out"
    archive="${out%/}/$(basename "$store")-config-$(hostname -s)-$(date -u +%Y%m%dT%H%M%SZ).tar.gz"
    [[ -e "$archive" ]] && die "'$archive' already exists."
    umask 077
    tar -C "$store" -cpzf "$archive" .
    chmod 600 "$archive"
    ( cd "$out" && sha256sum "$(basename "$archive")" > "$(basename "$archive").sha256" )
    chmod 600 "${archive}.sha256"
    size="$(du -h "$archive" | cut -f1)"
    printf 'packaged %s file(s) from %s\n' "$(file_count "$store")" "$store"
    printf '  archive  %s (%s)\n' "$archive" "$size"
    printf '  checksum %s\n' "${archive}.sha256"
    printf 'The archive holds live credentials. Move it over a trusted channel,\n'
    printf 'and delete it once the host it was made for holds the store.\n'
    list_files "$store"
}

cmd_install() {
    local store="$DEFAULT_STORE" force=0 archive=""
    while [[ $# -gt 0 ]]; do
        case "$1" in
            --store) store="$2"; shift 2 ;;
            --force) force=1; shift ;;
            -h|--help) usage; exit 0 ;;
            -*) die "unknown option '$1' for install." ;;
            *) [[ -z "$archive" ]] || die "install takes one archive."; archive="$1"; shift ;;
        esac
    done
    [[ -n "$archive" ]] || die "install needs an archive. See --help."
    require_cmd tar
    [[ -f "$archive" ]] || die "no archive at '$archive'."
    check_archive_entries "$archive"
    verify_checksum "$archive"
    if [[ -d "$store" ]] && [[ "$(file_count "$store")" -gt 0 ]]; then
        [[ "$force" -eq 1 ]] || die "'$store' is not empty. Move it aside, or pass --force."
        rotate_existing "$store"
    fi
    umask 077
    mkdir -p "$store"
    tar -C "$store" -xpzf "$archive"
    normalise_modes "$store"
    printf 'installed %s file(s) into %s\n' "$(file_count "$store")" "$store"
    printf 'Next: provision the vault, which reads this store and seals it:\n'
    printf '  ./compass.sh vault provision\n'
    list_files "$store"
}

# The remote half of a deploy: the guards and the extraction, sent as one
# command so that the archive arrives on standard input and touches no disk.
remote_command() {
    local target="$1" force="$2" kept
    kept="${target}.bak-$(date -u +%Y%m%dT%H%M%SZ)"
    cat <<REMOTE
set -eu
t=$target
if [ -d "\$t" ] && [ -n "\$(ls -A "\$t" 2>/dev/null)" ]; then
    if [ "$force" != "1" ]; then
        printf 'refusing: %s is not empty (pass --force)\n' "\$t" >&2
        exit 3
    fi
    mv "\$t" "$kept"
    printf 'kept the previous store as %s\n' "$kept"
fi
mkdir -p "\$t"
tar -C "\$t" -xpzf -
find "\$t" -type d -exec chmod 700 {} +
find "\$t" -type f -exec chmod 600 {} +
printf 'installed %s file(s) into %s\n' "\$(find "\$t" -type f | wc -l | tr -d ' ')" "\$t"
find "\$t" -type f -printf '  %P\n' | sort
REMOTE
}

cmd_deploy() {
    local store="$DEFAULT_STORE" remote="$DEFAULT_REMOTE_STORE" force=0 host=""
    while [[ $# -gt 0 ]]; do
        case "$1" in
            --store) store="$2"; shift 2 ;;
            --remote-store) remote="$2"; shift 2 ;;
            --force) force=1; shift ;;
            -h|--help) usage; exit 0 ;;
            -*) die "unknown option '$1' for deploy." ;;
            *) [[ -z "$host" ]] || die "deploy takes one host."; host="$1"; shift ;;
        esac
    done
    [[ -n "$host" ]] || die "deploy needs a host. See --help."
    require_cmd ssh
    require_cmd tar
    check_store "$store"
    [[ "$host" =~ ^[A-Za-z0-9._@-]+$ ]] || die "'$host' is not a host name."
    [[ "$remote" =~ ^[A-Za-z0-9._/~-]+$ ]] || die "'$remote' is not a path."
    [[ "$remote" != "/" && "$remote" != *..* ]] || die "'$remote' is not a store path."
    printf 'deploying %s file(s) from %s to %s:%s\n' \
        "$(file_count "$store")" "$store" "$host" "$remote"
    tar -C "$store" -cpzf - . | ssh "$host" "$(remote_command "$remote" "$force")"
    printf 'Next, on %s: provision the vault, which reads this store and seals it.\n' "$host"
}

case "${1:-}" in
    package) shift; cmd_package "$@" ;;
    install) shift; cmd_install "$@" ;;
    deploy)  shift; cmd_deploy "$@" ;;
    -h|--help|"") usage ;;
    *) die "unknown verb '${1}'. Try --help." ;;
esac
