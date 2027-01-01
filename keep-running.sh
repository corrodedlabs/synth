#!/bin/bash
# Runs the game server, and starts it again when it has frozen: still running,
# and answering nobody. That happened on 1 January 2027, for two hours. It can't
# be noticed from inside, where the same fault may hold up whoever looks.
#
# Every CHECK-SECONDS it asks /health, which makes a table and takes it down.
# After CHECK-FAILURES in a row it writes down what the server was doing, for
# the log, and replaces it. Interrupted matches come back, as after a deploy.
#
# A server that ends by itself is left to fly.io: this ends too, with the same
# exit code, and the machine starts again.
#
#   bash keep-running.sh racket server.rkt --port 8080
#
# Only with bash: Debian's sh is dash, which drops every setting with a dash in
# its name, and the server would never hear of GAME-DB. Neither can read such a
# name, so the script's own are set in underscores.
[ -n "$BASH_VERSION" ] || { echo "keep-running: run this with bash, not sh" >&2; exit 1; }
every=${CHECK_SECONDS:-30}
allowed=${CHECK_FAILURES:-5}
starting=${CHECK_START:-180} # seconds a new server has for its first good answer; before that, silence is no failure
patience=${CHECK_PATIENCE:-10} # seconds for one answer; /health itself gives up after 5
url=${CHECK_URL:-http://127.0.0.1:8080/health}

say() { echo "keep-running: $*"; }

server=
stopping=
# fly.io stops a machine with INT. A program started in the background ignores that one, so it is told with TERM.
trap 'stopping=yes; [ -z "$server" ] || kill -TERM "$server" 2>/dev/null' INT TERM
frozen=$(mktemp)
rm -f "$frozen" # there again once the server was replaced for having frozen

# How the program stands, without asking it. Never who is connected.
evidence() {
  [ -d "/proc/$server" ] || return 0
  grep -E '^(State|VmRSS|Threads)' "/proc/$server/status" | tr -s '\t\n' '  '; echo
  for task in "/proc/$server/task"/*; do
    echo "thread ${task##*/}: $(cat "$task/wchan" 2>/dev/null) syscall $(cut -d' ' -f1-4 "$task/syscall" 2>/dev/null)"
  done
  echo "open files: $(ls "/proc/$server/fd" | wc -l), cpu ticks: $(cut -d' ' -f14,15 "/proc/$server/stat")"
  # 0A listening (the queue is who waits at the door), 01 connected, 08 the other side has gone
  echo "sockets by state: $(cat /proc/net/tcp /proc/net/tcp6 | awk '$4 ~ /^[0-9A-F][0-9A-F]$/ { n[$4]++; if ($4 == "0A") q = q " " $5 } END { for (s in n) printf "%s=%d ", s, n[s]; print "queues:" q }')"
  grep -E '^Mem(Total|Available)' /proc/meminfo | tr -s ' \n' ' '; echo
}

# Beside the server, until it has frozen.
watch() {
  trap - INT TERM
  failures=0
  ready_by=$(($(date +%s) + starting)) # 0 once it has answered
  while sleep "$every"; do
    answer=$(curl -s --max-time "$patience" "$url")
    case "$?:$answer" in
      0:ok) failures=0; ready_by=0; continue ;;
      0:"making a table takes too long" | [1-9]*) ;;
      # it answers, and a new start wouldn't help: the database, or matches on their way back
      *) say "health: $answer"; failures=0; continue ;;
    esac
    [ "$(date +%s)" -ge "$ready_by" ] || continue
    failures=$((failures + 1))
    say "no good answer, $failures of $allowed: ${answer:-nothing}"
    [ "$failures" -ge "$allowed" ] || continue
    say "the server has frozen"
    evidence 2>/dev/null | while read -r line; do say "$line"; done
    : > "$frozen"
    kill -KILL "$server"
    return
  done
}

while :; do
  "$@" &
  server=$!
  [ -z "$stopping" ] || kill -TERM "$server" # told to stop just before it started
  watch &
  watcher=$!
  wait "$server"
  code=$?
  # a signal to this script ends the wait, but not yet the server
  while kill -0 "$server" 2>/dev/null; do wait "$server"; code=$?; done
  kill "$watcher" 2>/dev/null
  if [ -n "$stopping" ] || [ ! -e "$frozen" ]; then rm -f "$frozen"; exit "$code"; fi
  rm -f "$frozen"
  say "starting it again"
done
