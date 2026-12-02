#!/bin/sh
# Usage: supervise.sh STATE_DIR NAME SCRIPT [ARG...]
#
# Runs "rex do SCRIPT ARG..." for as long as both of these are true:
#   - The Rex server that started this process is still its parent.
#   - STATE_DIR/NAME.token still holds the token this process wrote. Each
#     config load starts a new supervisor with a new token, so a reload stops
#     the supervisor of the previous load.
# If the script exits, it starts again. A lock directory makes sure that only
# one script runs at a time, so a new supervisor waits until the old one exits.
#
# init.lua starts this process with rex.exec.start and detach = true.
# "rex config check" also runs init.lua, in the rex CLI. A supervisor whose
# parent is not the running server exits before it changes anything.

set -u

if [ $# -lt 3 ]; then
  echo "usage: supervise.sh STATE_DIR NAME SCRIPT [ARG...]" >&2
  exit 2
fi

state_dir=$1
name=$2
shift 2

token_file="$state_dir/$name.token"
lock="$state_dir/$name.lock"
log="$state_dir/$name.log"

server=$PPID
# The server's PATH does not hold rex, so use the binary of the parent.
rex=$(lsof -a -p "$server" -d txt -Fn 2>/dev/null | sed -n 's/^n//p' | head -n 1)
[ -n "$rex" ] || exit 0
[ "$("$rex" --autostart=false server status --json 2>/dev/null | plutil -extract pid raw -o - - 2>/dev/null)" = "$server" ] || exit 0

token=$(od -An -tx1 -N16 /dev/urandom | tr -d ' \n')
printf '%s' "$token" >"$token_file"

child=

current() {
  [ "$(ps -o ppid= -p $$ | tr -d ' ')" = "$server" ] &&
    [ "$(cat "$token_file" 2>/dev/null)" = "$token" ]
}

cleanup() {
  if [ -n "$child" ]; then
    kill "$child" 2>/dev/null
    wait "$child" 2>/dev/null
  fi
  rm -rf "$lock"
}

acquire() {
  while ! mkdir "$lock" 2>/dev/null; do
    owner=$(cat "$lock/pid" 2>/dev/null)
    if [ -n "$owner" ] && ! kill -0 "$owner" 2>/dev/null; then
      rm -rf "$lock"
      continue
    fi
    current || exit 0
    sleep 1
  done
  echo $$ >"$lock/pid"
  trap cleanup EXIT
  trap 'exit 0' INT TERM HUP
}

acquire
while current; do
  if [ -z "$child" ] || ! kill -0 "$child" 2>/dev/null; then
    "$rex" --autostart=false do "$@" >>"$log" 2>&1 &
    child=$!
  fi
  sleep 2
done
