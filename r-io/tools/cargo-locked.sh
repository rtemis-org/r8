#!/bin/sh
# cargo-locked.sh
# ::R8.io::
# 2026- EDG rtemis.org

# Usage: sh tools/cargo-locked.sh <dir> <command> [<argument>...]
#
# Runs <command> while holding the lock directory <dir>/.cargo-lock.d, with
# <dir>/Cargo.lock saved before the command and restored after it. A build
# against local crates (R8_CRATES_PATH set) rewrites the lock's entries of those
# crates; the lock directory makes such builds take turns, so each one restores
# the committed lock before the next one saves it. Callers: the Makevars that
# tools/config.R writes when R8_CRATES_PATH is set, `just rust-check`, and
# `just msrv-bindings` at the repository root.
#
# The lock directory holds the PID of its holder in `pid` and the saved lock in
# `Cargo.lock`. `mkdir` creates it atomically on macOS, Linux, and Rtools. A
# waiting build checks the holder once a second; it takes over a directory whose
# holder has exited (or that has had no `pid` for 10 seconds), restoring the
# lock saved there, and stops after 30 minutes. The holder restores the lock and
# removes the directory when it exits, on failure and on interruption as well.

set -u

if [ "$#" -lt 2 ]; then
  echo "Usage: sh tools/cargo-locked.sh <dir> <command> [<argument>...]" >&2
  exit 2
fi

dir=$1
shift
lock="$dir/.cargo-lock.d"
wait_max=1800
waited=0
no_pid=0
announced=""
held=""

# Restores the lock saved in the lock directory, then removes the directory.
release() {
  if [ -n "$held" ]; then
    if [ -f "$lock/Cargo.lock" ]; then
      cp "$lock/Cargo.lock" "$dir/Cargo.lock"
    fi
    rm -rf "$lock"
    held=""
  fi
}

# Takes over a lock directory left by a build that has exited: restores the
# lock it saved and removes it. `$1` is the PID it records, or empty; the
# directory is removed only while it still records the same PID.
take_over() {
  if [ "$(cat "$lock/pid" 2>/dev/null)" = "$1" ]; then
    echo "Taking over $lock, left by a build that has exited${1:+ (process $1)}." >&2
    if [ -f "$lock/Cargo.lock" ]; then
      cp "$lock/Cargo.lock" "$dir/Cargo.lock"
    fi
    rm -rf "$lock"
  fi
}

trap release EXIT
trap 'exit 129' HUP
trap 'exit 130' INT
trap 'exit 143' TERM

while ! mkdir "$lock" 2>/dev/null; do
  holder=$(cat "$lock/pid" 2>/dev/null)
  if [ -n "$holder" ]; then
    no_pid=0
    if ! kill -0 "$holder" 2>/dev/null; then
      take_over "$holder"
      continue
    fi
  else
    no_pid=$((no_pid + 1))
    if [ "$no_pid" -ge 10 ]; then
      take_over ""
      no_pid=0
      continue
    fi
  fi
  if [ "$waited" -ge "$wait_max" ]; then
    echo "Stopped after waiting 30 minutes for $lock, held by process ${holder:-unknown}." >&2
    echo "If no build is running, remove $lock and run the build again." >&2
    exit 1
  fi
  if [ -z "$announced" ]; then
    echo "Waiting for $lock, held by process ${holder:-unknown}." >&2
    announced=yes
  fi
  sleep 1
  waited=$((waited + 1))
done

held=yes
echo "$$" >"$lock/pid"
# The copy is renamed into place, so that a saved lock is always complete.
cp "$dir/Cargo.lock" "$lock/Cargo.lock.tmp" &&
  mv "$lock/Cargo.lock.tmp" "$lock/Cargo.lock" || exit 1

"$@"
status=$?
release
exit "$status"
