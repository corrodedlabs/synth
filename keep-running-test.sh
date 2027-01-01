#!/bin/bash
# Tests keep-running.sh with the real server: bash keep-running-test.sh
# It freezes it with STOP, as no program can refuse that.
cd "$(dirname "$0")" || exit 1
port=${TEST_PORT:-18099}
folder=$(mktemp -d)
log=$folder/log
export GAME_TEST_DB="$folder/game.db" CHECK_SECONDS=1 CHECK_FAILURES=3 CHECK_PATIENCE=2 CHECK_START=60 CHECK_URL="http://127.0.0.1:$port/health"
failed=0
check() { if [ "$2" = "$3" ]; then echo "ok - $1"; else echo "FAIL - $1: $2, not $3"; failed=1; fi; }
healthy() { for _ in $(seq 60); do [ "$(curl -s --max-time 2 "$CHECK_URL")" = ok ] && { echo yes; return; }; sleep 0.5; done; echo no; }
server() { pgrep -P "$keeper" racket | head -1; }
start() { env "GAME-DB=$GAME_TEST_DB" bash keep-running.sh racket server.rkt --port "$port" > "$log" 2>&1 & keeper=$!; }

start
check "the server starts" "$(healthy)" yes
first=$(server)
check "it has the settings with a dash in their name" "$([ -s "$GAME_TEST_DB" ] && echo yes)" yes
sleep 4
check "a healthy one is left alone" "$(server)" "$first"
kill -STOP "$first"
for _ in $(seq 40); do grep -q "starting it again" "$log" && break; sleep 0.5; done
check "a frozen one is replaced" "$(healthy)" yes
second=$(server)
check "by a new one" "$([ -n "$second" ] && [ "$second" != "$first" ] && echo yes)" yes
check "the log says so" "$(grep -c "the server has frozen" "$log")" 1

kill -INT "$keeper" 2>/dev/null; kill -TERM "$keeper" # a shell's own background jobs ignore INT
began=$(date +%s)
wait "$keeper"
check "told to stop, it stops at once" "$([ $(($(date +%s) - began)) -le 3 ] && echo yes)" yes
check "and so does the server" "$(kill -0 "$second" 2>/dev/null && echo running || echo gone)" gone

CHECK_START=2 CHECK_URL="http://127.0.0.1:1/health" bash keep-running.sh sleep 60 > "$log" 2>&1 & keeper=$!
sleep 1
check "a slow start is no freeze" "$(grep -c "no good answer" "$log")" 0
for _ in $(seq 24); do grep -q "starting it again" "$log" && break; sleep 0.5; done
check "one that never answers is" "$(grep -c "starting it again" "$log")" 1
kill -TERM "$keeper"
wait "$keeper"

start
check "it starts again" "$(healthy)" yes
kill -KILL "$(server)"
wait "$keeper"
check "a server that dies ends it, with the same code" "$?" 137
[ "$failed" = 0 ] || cat "$log"
rm -rf "$folder"
exit "$failed"
