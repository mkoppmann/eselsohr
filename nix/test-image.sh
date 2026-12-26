#!/usr/bin/env bash
# Builds the container image and runs it with Docker, with commands of the README and OPERATING.md.
set -euo pipefail
cd "$(dirname "$0")/.."

origin=https://bookmarks.example.org
name=eselsohr-test-$$

die() {
    echo "$*" >&2
    exit 1
}

backup=$(mktemp)
output=$(mktemp)
pages=$(mktemp -d)
backups=$(mktemp -d)
sockets=$(mktemp -d)
# Only root could give them to the user of the image.
chmod 777 "$backups"
chmod 2777 "$sockets"
clean() {
    docker rm --force --volumes "$name" "$name-previous" "$name-website" || true
    docker volume rm --force "$name" || true
    docker network rm --force "$name" || true
} >/dev/null 2>&1
trap 'clean; rm -rf "$backup" "$output" "$pages" "$backups" "$sockets"' EXIT

start() { # [VOLUMES]
    docker run --detach --name "$name" --read-only --ulimit core=1 \
        --network "$name" --network-alias "${origin#https://}" --publish 127.0.0.1::6979 "${1:---volume=$name:/data}" \
        --env ESELSOHR_PUBLIC_ORIGIN="$origin" eselsohr-v2 >/dev/null
    find_address
}

find_address() {
    # Any answer will do, but Docker already accepts connections before Eselsohr listens.
    address=http://$(docker port "$name" 6979/tcp) &&
        curl --silent --output /dev/null --retry 20 --retry-delay 1 --retry-all-errors --max-time 5 "$address" ||
        die "The container doesn’t answer: $(docker logs "$name" 2>&1)"
}

request() { # PATH [ARGUMENT...]
    curl --silent --show-error --fail --max-time 10 "$address$1" "${@:2}"
}

# The commands of OPERATING.md for a second container, with the names of this test.
documented=$(sed -e "s|--volumes-from eselsohr |--volumes-from $name |" -e "s|/var/backups/eselsohr|$backups|" v2/OPERATING.md)
definition=$(sed -n '/^offline() {$/,/^}$/p' <<<"$documented")
daily=$(sed -n '/^ *docker run/{:a;/\\$/{N;ba};/ backup-all /p}' <<<"$documented")
for command in "$definition" "$daily"; do
    [[ $command == *"$name "*"$backups"* ]] || die "OPERATING.md contains: $command"
done

# Those for an update, whose first line begins with START.
update() { # START
    local commands
    commands=$(sed -n "/^$1/,/^\`\`\`/p" v2/OPERATING.md | sed '$d' |
        sed -e "s/eselsohr-previous/$name-previous/g" -e "s/ eselsohr\([ )]\|\$\)/ $name\1/g")
    [[ $commands == *"$name-previous"* ]] || die "OPERATING.md contains no update that begins with: $1"
    bash -ec "$commands" >/dev/null
}

# Runs a command in a second container with the volume of the first one, which can be stopped, and read access to the backups.
offline() { # COMMAND [ARGUMENT...]
    timeout --signal KILL 20 bash -c "$definition"$'\n''offline "$@"' bash "$@"
}

back_up_all() {
    timeout --signal KILL 20 bash -c "$daily"
}

docker load --input "$(nix build --no-link --print-out-paths .#image)"

echo "The image names a missing public origin"
if message=$(timeout --signal KILL 20 docker run --name "$name" eselsohr-v2 2>&1); then die "It ended without a failure."; fi
[[ $message == *ESELSOHR_PUBLIC_ORIGIN* ]] || die "It says: $message"
clean

echo "The container opens a new collection and stores an article"
# Eselsohr fetches nothing from the private addresses that Docker chooses by itself.
docker network create --subnet 1.2.3.0/24 "$name" >/dev/null
start
owner=$(docker exec "$name" eselsohr-v2 create-collection | grep "^$origin")
owner=${owner#"$origin"}
request "$owner/add" --data-urlencode url=https://example.org/birds --data-urlencode title='Migratory birds'
[[ $(request "$owner") == *'Migratory birds'* ]] || die "The article is missing."

echo "The container writes a backup and an export, or a message and a failing status"
collection=$(docker cp "$name:/data/collections" - | tar --list | sed -n 's|.*/\(.*\)\.sqlite$|\1|p')
docker exec "$name" eselsohr-v2 backup "$collection" >"$backup"
titles=$(nix run --inputs-from . nixpkgs#sqlite -- "$backup" 'SELECT title FROM article')
[ "$titles" = 'Migratory birds' ] || die "The backup contains: $titles"
articles=$(docker exec "$name" eselsohr-v2 export "$collection")
[[ $articles == *'>Migratory birds</A>'* ]] || die "The export contains: $articles"
for command in backup export; do
    if message=$(docker exec "$name" eselsohr-v2 "$command" 00000000-0000-4000-8000-000000000000 2>&1 >"$output"); then die "The $command ended without a failure."; fi
    [[ $message == *'There is no collection with this identifier.'* ]] || die "The $command says: $message"
    [ ! -s "$output" ] || die "The $command wrote something."
done

echo "A second container stores a backup of the collection beside the running one"
message=$(back_up_all 2>&1) || die "It says: $message"
stored=$(ls "$backups")
[[ $stored =~ ^$collection\.[0-9TZ-]+\.sqlite$ ]] || die "The directory contains: $stored"

echo "A restore beside the running container changes nothing"
request "$owner/add" --data-urlencode url=https://example.org/fish --data-urlencode title='Freshwater fish'
if message=$(offline restore --replace "$collection" 2>&1 <"$backup"); then die "It ended without a failure."; fi
[[ $message == *'Eselsohr or one of its commands is using the collections.'* ]] || die "It says: $message"
[[ $(request "$owner") == *'Freshwater fish'* ]] || die "The article is missing."

echo "Neither the owner URL nor the backup or the export reaches the log"
log=$(docker logs "$name" 2>&1 | tr -d '\0')
[[ $log == *"$origin"* ]] || die "The log is empty."
[[ $log != *"${owner##*.}"* ]] || die "The log contains the owner URL."
[[ $log != *'Migratory birds'* ]] || die "The log contains the backup or the export."

echo "The container ends successfully, and another one opens the collection"
for signal in INT TERM; do
    if [ "$signal" = INT ]; then docker stop --timeout 5 "$name"; else docker kill --signal "$signal" "$name"; fi >/dev/null
    code=$(timeout 10 docker wait "$name") || die "It doesn’t end after SIG$signal."
    [ "$code" = 0 ] || die "It ends with the status $code after SIG$signal."
    docker rm "$name" >/dev/null
    start
    [[ $(request "$owner") == *'Freshwater fish'* ]] || die "The article is missing."
done

echo "An update keeps the previous container, and the way back uses it and its image again"
image=$(docker inspect --format '{{.Image}}' "$name")
newer=$(docker commit "$name" eselsohr-v2)
update 'docker rename eselsohr eselsohr-previous'
[ "$(docker inspect --format '{{.State.Running}}' "$name-previous")" = false ] || die "Both containers would run."
start "--volumes-from=$name-previous"
[ "$(docker inspect --format '{{.Image}}' "$name")" = "$newer" ] || die "The container uses the previous image."
request "$owner/add" --data-urlencode url=https://example.org/owls --data-urlencode title='Snowy owls'
update 'docker inspect eselsohr-previous'
find_address
[ "$(docker inspect --format '{{.Image}}' "$name")" = "$image" ] || die "The container uses the new image."
[ "$(docker image inspect --format '{{.Id}}' eselsohr-v2)" = "$image" ] || die "The other commands use the new image."
[[ $(request "$owner") == *'Snowy owls'* ]] || die "The article is missing."
docker image rm "$newer" >/dev/null

echo "The running container replaces the owner link, and the new one doesn’t reach the log"
renewed=$(docker exec "$name" eselsohr-v2 reset-owner "$collection" | grep "^$origin")
[[ $(request "${renewed#"$origin"}") == *'Freshwater fish'* ]] || die "The article is missing."
status=$(curl --silent --output /dev/null --write-out '%{http_code}' --max-time 10 "$address$owner")
[ "$status" = 404 ] || die "The previous owner link gives $status."
log=$(docker logs "$name" 2>&1 | tr -d '\0')
[[ $log == *"$origin"* ]] || die "The log is empty."
[[ $log != *"${renewed##*.}"* ]] || die "The log contains the new owner URL."

echo "A second container replaces the collection by its backup while the first one is stopped"
docker stop --timeout 5 "$name" >/dev/null
message=$(offline restore --replace "$collection" <"$backup")
[[ $message == *"$collection"* ]] || die "It says: $message"
docker rm "$name" >/dev/null
start
page=$(request "$owner")
[[ $page == *'Migratory birds'* ]] || die "The article of the backup is missing."
[[ $page != *'Freshwater fish'* ]] || die "The article added after the backup is still there."

echo "A second container removes the file of a deleted collection once its backups are gone"
doomed=$(docker exec "$name" eselsohr-v2 create-collection | grep "^$origin")
deleted=$(docker cp "$name:/data/collections" - | tar --list | sed -n 's|.*/\(.*\)\.sqlite$|\1|p' | grep -vx "$collection")
back_up_all
request "${doomed#"$origin"}/delete-collection" --data confirm=yes >/dev/null
docker stop --timeout 5 "$name" >/dev/null
if message=$(definition=${definition/"$backups"/"$backups/missing"} offline cleanup --backups /backups 2>&1); then
    die "It ended without the directory of the backups: $message"
fi
message=$(offline cleanup --backups /backups)
[[ $message == *"Kept the file of the deleted collection $deleted"* ]] || die "It says: $message"
rm -f "$backups/$deleted".*
message=$(offline cleanup --backups /backups)
[[ $message == *"Removed the file of the deleted collection $deleted"* ]] || die "It says: $message"
# Two backups of a collection can’t begin in the same second.
sleep 1
back_up_all
docker start "$name" >/dev/null

echo "A backup of the stopped container moves the collection to a new volume"
docker stop --timeout 5 "$name" >/dev/null
offline backup "$collection" >"$backup"
docker rm "$name" >/dev/null
docker volume rm "$name" >/dev/null
docker create --name "$name" --volume "$name:/data" eselsohr-v2 >/dev/null
offline restore <"$backup" >/dev/null
docker rm "$name" >/dev/null
start
[[ $(request "$owner") == *'Migratory birds'* ]] || die "The article is missing."

echo "The container fetches the title of a page"
chmod 755 "$pages"
echo '<!doctype html><title>Sleeping birds</title>' >"$pages/index.html"
# The image contains no web server. This one uses the C library of the image.
busybox=$(nix build --no-link --print-out-paths --inputs-from . nixpkgs#busybox)
docker run --detach --name "$name-website" --network "$name" --network-alias website.test \
    --volume "$busybox:$busybox:ro" --volume "$pages:/pages:ro" --entrypoint "$busybox/bin/httpd" \
    eselsohr-v2 -f -p 80 -h /pages >/dev/null
docker exec "$name-website" "$busybox/bin/timeout" 20 "$busybox/bin/sh" -c "until $busybox/bin/nc -z 127.0.0.1 80; do $busybox/bin/sleep 0.1; done"
request "$owner/add" --data-urlencode url=http://website.test/ --data title=
[[ $(request "$owner") == *'Sleeping birds'* ]] || die "The title is missing."

echo "The container listens on a Unix socket with the group of its directory"
docker rm --force "$name" >/dev/null
docker run --detach --name "$name" --read-only --ulimit core=1 --network "$name" --volume "$name:/data" \
    --volume "$sockets:/run/eselsohr" --env ESELSOHR_LISTEN=/run/eselsohr/socket \
    --env ESELSOHR_PUBLIC_ORIGIN="$origin" eselsohr-v2 >/dev/null
page=$(curl --silent --show-error --fail --retry 20 --retry-delay 1 --retry-all-errors --max-time 10 \
    --unix-socket "$sockets/socket" "http://localhost$owner")
[[ $page == *'Migratory birds'* ]] || die "The article is missing."
[ "$(stat --format '%g %a' "$sockets/socket")" = "$(id -g) 660" ] || die "Its group or mode is wrong."

echo "The user can only write to the volume, the shared memory, and the message queues, and finds no shell or setuid program"
# The image contains no program that could look for this. This one uses the C library of the image, and leaves out the files of its own process.
findutils=$(nix build --no-link --print-out-paths --inputs-from . nixpkgs#findutils)
writable=$(docker run --rm --volume "$name:/data" --volume "$findutils:$findutils:ro" --entrypoint "$findutils/bin/find" \
    eselsohr-v2 / -path /proc -prune -o '(' -path '*/bin/*sh' -o '(' -type d -o -type f ')' '(' -writable -o -perm /6000 ')' ')' -print)
grep -qx /data/collections <<<"$writable" || die "It can’t even write to the volume: $writable"
if grep -vx -e '/data\(/.*\)\?' -e /dev/shm -e /dev/mqueue <<<"$writable"; then die "It found more."; fi
