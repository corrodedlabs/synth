#!/bin/sh
# Prints rows of the live database. The server's machine has little memory to
# spare, so nothing but sqlite3 runs there, read-only; the summaries are made on
# your own computer:
#
#   fly ssh console -a twenty-eight-game -C "sh /app/rows.sh reports 20"
#   fly ssh console -a twenty-eight-game -C "sh /app/rows.sh searches 7" | racket searches.rkt
#   fly ssh console -a twenty-eight-game -C "sh /app/rows.sh abandonments 7" | racket abandonments.rkt
#   fly ssh console -a twenty-eight-game -C "sh /app/rows.sh invites 7"
#
# reports: the newest so many, as id, time (UTC) and JSON. The others: the last
# so many days. A third argument names another database.
usage() { echo "usage: rows.sh reports|searches|abandonments|invites <number> [database]" >&2; exit 2; }

case "$2" in '' | *[!0-9]*) usage ;; esac
case "$1" in
  reports)
    sql="SELECT id, strftime('%Y-%m-%dT%H:%M:%SZ', received_at, 'unixepoch'),
                replace(replace(body, char(13), ' '), char(10), ' ')
         FROM reports ORDER BY id DESC LIMIT $2" ;;
  searches)
    sql="SELECT started_at, waited_ms, humans_found, outcome, ifnull(found_ms_left, '-')
         FROM searches WHERE started_at >= strftime('%s', 'now') - $2 * 86400" ;;
  abandonments)
    sql="SELECT at, hand_number, stage, reason, duration_s
         FROM match_abandonments WHERE at >= strftime('%s', 'now') - $2 * 86400" ;;
  invites)
    sql="SELECT day, what, n FROM invites_daily WHERE day >= date('now', '-$2 days') ORDER BY day, what" ;;
  *) usage ;;
esac
# waits up to 2 s for a database that is busy, instead of printing nothing
exec sqlite3 -batch -readonly -cmd '.timeout 2000' -separator ' ' "${3:-/data/game.db}" "$sql"
