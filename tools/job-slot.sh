#!/bin/sh
# tools/job-slot.sh KIND COMMAND [ARG...]: runs COMMAND when the machine has room for one more job of KIND
# tools/job-slot.sh -n KIND: how many jobs of KIND may run at once
#
# Each build and each run of the tests has its own number of jobs, which knows nothing of the others: several at once
# (worktrees, agents) took more memory than the machine has.  So the jobs themselves wait for a slot, one of a number of
# locks (flock) that all of a user's jobs share.  The kinds, in the order in which a job may start one of another kind (so
# that no two wait for each other): test, compile (Clysm's compiler, 1 to 2 GB) and cc (the C compiler, up to 1 GB).
# A job inside one of its own kind takes no other slot.  When little memory is left, whatever took it, one job of each
# kind goes on.
# CLYSM_SLOTS: the number of slots of each kind, or "off".  Without flock (macOS) nothing waits.
# A shell script can also read this file (with JOB_SLOT_LIBRARY=1) and call take_slot: it has the slot until it ends.

meminfo() { awk -v name="$1:" '$1 == name { print int($2 / 1024) }' /proc/meminfo 2> /dev/null; }

slot_count() {
  case "${CLYSM_SLOTS:-}" in ''|off) ;; *) echo "$CLYSM_SLOTS"; return ;; esac
  processors=$(nproc 2> /dev/null || echo 4)
  total=$(meminfo MemTotal)
  [ -n "$total" ] || { echo "$processors"; return; }
  case "$1" in compile) each=8000 ;; *) each=4000 ;; esac
  count=$((total / each))
  [ "$count" -ge 1 ] || count=1
  [ "$count" -le "$processors" ] || count=$processors
  echo "$count"
}

# (4 GB of a machine of 64)
enough_memory() { [ "$(meminfo MemAvailable)" -ge $((total_memory / 16)) ]; }

take_slot() {
  [ "${CLYSM_SLOTS:-}" != off ] && command -v flock > /dev/null 2>&1 || return 0
  case " ${CLYSM_SLOTS_HELD:-} " in *" $1 "*) return 0 ;; esac
  slots=/tmp/clysm-slots-$(id -u)
  # (not a directory that somebody else made)
  mkdir -m 700 "$slots" 2> /dev/null || [ -O "$slots" ] || return 0
  slot_limit=$(slot_count "$1"); total_memory=$(meminfo MemTotal)
  while :; do
    slot=0
    while [ "$slot" -lt "$slot_limit" ]; do
      exec 9> "$slots/$1-$slot"
      if flock -n 9 && { [ "$slot" = 0 ] || enough_memory; }; then
        export CLYSM_SLOTS_HELD="${CLYSM_SLOTS_HELD:-} $1"
        return 0
      fi
      slot=$((slot + 1))
    done
    exec 9>&-
    sleep 0.2
  done
}

if [ -z "${JOB_SLOT_LIBRARY:-}" ]; then
  if [ "$1" = -n ]; then slot_count "$2"; exit; fi
  take_slot "$1"
  shift
  exec "$@"
fi
