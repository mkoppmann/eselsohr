#!/usr/bin/env bash
# Installs EXECUTABLE with the files for systemd, or ARCHIVE of scripts/pack-release.sh, by the commands of docs/installing.md and docs/operating.md, and tries the result.
# It needs root and removes nothing afterward, so run it only on a machine that you throw away, such as a runner of CI.
set -euo pipefail

die() {
    echo "$*" >&2
    exit 1
}

[ $# -eq 1 ] || die "usage: scripts/test-systemd.sh EXECUTABLE|ARCHIVE"
source=$(realpath "$1")
cd "$(dirname "$0")/.."
if id eselsohr >/dev/null 2>&1; then die "This machine already has a user eselsohr."; fi

origin=https://bookmarks.example.org
backups=/var/lib/eselsohr-backup

# Print the first commands of docs/installing.md or FILE whose first line begins with START.
commands() { # START [FILE]
    awk -v start="$1" '
        /^```/ { if (found) exit; fence = NR; next }
        NR == fence + 1 && index($0, start) == 1 { found = 1 }
        found' "${2:-docs/installing.md}" | grep .
}

request() { # PATH [ARGUMENT...]
    curl --silent --show-error --fail --max-time 10 --unix-socket /run/eselsohr/socket "http://localhost$1" "${@:2}"
}

# Print the status of curl, which is 7 if the connection is refused.
connect_as() { # GROUP
    local status=0
    setpriv --reuid nobody --regid "$1" --clear-groups \
        curl --silent --output /dev/null --max-time 10 --unix-socket /run/eselsohr/socket http://localhost/ || status=$?
    echo "$status"
}

echo "The commands of docs/installing.md install Eselsohr"
work=$(mktemp -d)
installation=$(commands 'useradd ')
if [[ $source == *.tar.gz ]]; then
    cp "$source" "$work/"
    installation=$(commands 'tar ')$'\n'$installation
else
    cp -r contrib "$work/"
    cp "$source" "$work/eselsohr"
fi
(cd "$work" && sh -ec "$installation")
# This command also checks the units on which these depend, and only prints a line for an unknown setting.
if systemd-analyze verify /etc/systemd/system/eselsohr* 2>&1 | grep eselsohr; then die "systemd found a mistake."; fi
[ "$(systemctl is-enabled eselsohr.service)" = enabled ] || die "The service doesn’t start with the system."

echo "The service opens a new collection for the members of its group"
eval "$(commands 'as_service() {')"
owner=$(as_service eselsohr create-collection | grep "^$origin")
owner=${owner#"$origin"}
request "$owner/add" --data-urlencode url=https://example.org/birds --data-urlencode title='Migratory birds'
[[ $(request "$owner") == *'Migratory birds'* ]] || die "The article is missing."
[ "$(connect_as eselsohr)" = 0 ] || die "A member of the group can’t connect."
[ "$(connect_as nogroup)" = 7 ] || die "Another user isn’t rejected."

echo "The daily backup stores the collection, and root restores another one"
systemctl enable --now eselsohr-backup.timer
systemctl start eselsohr-backup.service
[ "$(stat --format '%U %a' "$backups")" = 'eselsohr 700' ] || die "Other users can read the backups."
collection=$(basename "$backups"/*.sqlite | cut -d . -f 1)
as_service eselsohr backup "$collection" >"$work/backup.sqlite"
request "$owner/add" --data-urlencode url=https://example.org/fish --data-urlencode title='Freshwater fish'
systemctl stop eselsohr
[ "$(connect_as eselsohr)" = 7 ] || die "The stopped service doesn’t refuse a connection."
as_service eselsohr restore --replace "$collection" <"$work/backup.sqlite"
systemctl start eselsohr
page=$(request "$owner")
[[ $page == *'Migratory birds'* && $page != *'Freshwater fish'* ]] || die "The page contains: $page"

echo "The commands of docs/operating.md update the service, which then checks and opens the collection"
update=$(commands 'install -m 755' docs/operating.md)
directory=$(dirname "$(find "$work" -name eselsohr -type f)")
invocation=$(systemctl show --property=InvocationID --value eselsohr)
rm /usr/local/bin/eselsohr
echo 'Environment=PREVIOUS=yes' >>/etc/systemd/system/eselsohr-backup.service
systemctl daemon-reload
(cd "$directory" && sh -ec "$update")
[ "$(systemctl show --property=InvocationID --value eselsohr)" != "$invocation" ] || die "The previous version still runs."
[[ $(systemctl show --property=Environment eselsohr-backup) != *PREVIOUS* ]] || die "systemd still uses the previous files."
[[ $(request "$owner") == *'Migratory birds'* ]] || die "The article is missing."
# Two backups of a collection can’t begin in the same second.
sleep 1
systemctl start eselsohr-backup.service

echo "Neither the owner URL nor the backup reaches the journal"
journalctl --sync
log=$(journalctl --boot --output=export | tr -d '\0')
[[ $log == *'Eselsohr command'* ]] || die "The journal doesn’t mention the commands."
# Somebody could pass a link instead of the name.
[[ $log != *"backup $collection"* ]] || die "The journal contains the arguments of a command."
[[ $log != *"${owner##*.}"* ]] || die "The journal contains the owner URL."
[[ $log != *'Migratory birds'* ]] || die "The journal contains the backup."

echo "The service only writes to its data directory, and neither it nor a command can change the backups"
# This program takes the place of Eselsohr, and leaves out the files of its own process.
systemctl stop eselsohr
cat >/usr/local/bin/eselsohr <<'EOF'
#!/bin/sh
find / -path /proc -prune -o '(' -type d -o -type f ')' -writable -print 2>/dev/null
true
EOF
systemctl start eselsohr
timeout 300 sh -c 'while systemctl is-active --quiet eselsohr; do sleep 0.1; done' || die "The search doesn’t end."
expected=$(find /var/lib/eselsohr | sort)
journalctl --sync
invocation=$(systemctl show --property=InvocationID --value eselsohr)
# Without the messages of systemd itself, which have another field for the unit.
found=$(journalctl --output=cat _SYSTEMD_INVOCATION_ID="$invocation" | sort)
[ "$found" = "$expected" ] || die "The service finds: $found"
found=$(as_service eselsohr)
[[ $found == */var/lib/eselsohr/collections* && $found != *"$backups"* ]] || die "A command finds: $found"

echo "Without systemd, the other commands of docs/installing.md run Eselsohr as its user"
# The user exists already.
installation=$(commands 'install -m 755' | grep -v '^useradd ')
(cd "$directory" && sh -ec "$installation")
eval "$(commands 'as_service() {' <(sed '1,/^On Linux without systemd/d' docs/installing.md))"
[[ $(declare -f as_service) != *systemd-run* ]] || die "docs/installing.md contains no function for servers without systemd."
owner=$(as_service eselsohr create-collection | grep "^$origin") || die "There is no owner URL."
[ "$(stat --format '%U %a' /srv/eselsohr/collections/*.sqlite)" = 'eselsohr 600' ] || die "The collection doesn’t belong to the user."
[ "$(as_service prlimit --core --raw --noheadings --output SOFT,HARD)" = '1 1' ] || die "Core dumps are possible."
