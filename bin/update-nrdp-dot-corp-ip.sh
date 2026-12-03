#!/usr/bin/env bash
# Point nrdp.corp.netflix.com at the current IP of its Spinnaker cluster in
# /etc/hosts.
#
# nrdp.corp.netflix.com is a CNAME that only exists in the VPN resolver's
# view (e.g. 10.63.0.5). The office resolvers return no A record for it, so
# when not on VPN it needs a hosts entry. The underlying cluster name
# resolves everywhere, but its IP changes whenever the instance is replaced,
# which is why this script exists.
#
# Usage:
#   update-nrdp-dot-corp-ip.sh [--dry-run|-n] [--force|-f] [--hosts FILE]
#
set -eo pipefail

HOST=nrdp.corp.netflix.com
CLUSTER=sct_nrdp_dev-server.cluster.us-west-2.prod.cloud.netflix.net
HOSTS=/etc/hosts
DRY_RUN=
FORCE=

usage() {
    echo "update-nrdp-dot-corp-ip.sh [--help|-h] [--dry-run|-n] [--force|-f] [--hosts FILE]"
    echo "  --dry-run  Show what would change without writing"
    echo "  --force    Write even if the new IP does not serve $HOST over HTTPS"
    echo "  --hosts    Hosts file to update (default $HOSTS)"
}

while [ -n "$1" ]; do
    case "$1" in
        --help|-h)
            usage
            exit 0
            ;;
        --dry-run|-n)
            DRY_RUN=1
            ;;
        --force|-f)
            FORCE=1
            ;;
        --hosts)
            shift
            HOSTS="$1"
            ;;
        *)
            usage >&2
            echo "Unknown argument $1" >&2
            exit 1
            ;;
    esac
    shift
done

if [ ! -r "$HOSTS" ]; then
    echo "Can't read $HOSTS" >&2
    exit 1
fi

# Resolve the cluster name. dig +short prints any CNAME chain first, so keep
# only IPv4 addresses and take the first one.
IP=$(dig +short +time=3 +tries=2 A "$CLUSTER" | grep -E '^[0-9]+(\.[0-9]+){3}$' | head -n1)
if [ -z "$IP" ]; then
    echo "Failed to resolve $CLUSTER" >&2
    exit 1
fi

# Make sure the IP actually serves the site before pointing at it.
if ! curl -sS -o /dev/null -m 10 --fail \
        --resolve "$HOST:443:$IP" "https://$HOST/linux-commands.txt"; then
    if [ -z "$FORCE" ]; then
        echo "$IP does not serve https://$HOST/, not updating (use --force to override)" >&2
        exit 1
    fi
    echo "Warning: $IP does not serve https://$HOST/, updating anyway" >&2
fi

# Current active (uncommented) entries for HOST.
CURRENT=$(awk -v h="$HOST" '
    /^[ \t]*#/ { next }
    {
        for (i = 2; i <= NF; ++i) {
            if ($i ~ /^#/) { break }
            if ($i == h) { print $1; break }
        }
    }
' "$HOSTS")

if [ "$CURRENT" = "$IP" ]; then
    echo "$HOST already points at $IP in $HOSTS"
    exit 0
fi

TMP=$(mktemp)
trap 'rm -f "$TMP"' EXIT

# Drop every active line mapping HOST (it may share a line with other names,
# in which case only HOST is removed from it), then append the new entry.
awk -v h="$HOST" '
    /^[ \t]*#/ { print; next }
    {
        found = 0
        for (i = 2; i <= NF; ++i) {
            if ($i ~ /^#/) { break }
            if ($i == h) { found = 1 }
        }
        if (!found) { print; next }
        line = $1
        n = 0
        comment = 0
        for (i = 2; i <= NF; ++i) {
            if ($i ~ /^#/) { comment = 1 }
            if (!comment && $i == h) { continue }
            line = line " " $i
            if (!comment) { ++n }
        }
        if (n > 0) { print line }
    }
' "$HOSTS" > "$TMP"
echo "$IP $HOST" >> "$TMP"

if [ -n "$CURRENT" ]; then
    echo "Updating $HOST in $HOSTS: $(echo $CURRENT) -> $IP"
else
    echo "Adding $HOST -> $IP to $HOSTS"
fi

if [ -n "$DRY_RUN" ]; then
    diff -u "$HOSTS" "$TMP" || true
    exit 0
fi

# Write in place (rather than mv) to keep the file's owner and permissions.
if [ -w "$HOSTS" ]; then
    cat "$TMP" > "$HOSTS"
else
    sudo tee "$HOSTS" < "$TMP" > /dev/null
fi

# Drop any cached answer so the new entry takes effect immediately.
if command -v resolvectl > /dev/null 2>&1; then
    resolvectl flush-caches > /dev/null 2>&1 || true
fi
