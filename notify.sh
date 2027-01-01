#!/bin/sh
# Sends a reminder to many players, through fly's private network: it needs fly,
# curl and jq, and a fly login that can reach the app. Without --send it only
# counts. Who is left alone, and when: docs/reminders-plan.md, "Limits".
#
#   ./notify.sh --to all --title "Game night, 9 pm" --body "Players are gathering for 28."
#   ./notify.sh --to all --title "Game night, 9 pm" --body "Players are gathering for 28." --send
#   ./notify.sh --to "name:Asha" ... --send     one player, whatever the limits: try it on yourself first
#   ./notify.sh --weekend on | off              the one that goes by itself on Sunday at 18:00, their time
#   ./notify.sh --stop                          that one off, and whatever hasn't gone yet
#   ./notify.sh --results                       sent, and opened the game within a day
#
# Groups: all, active-7, lapsed-7-30, not-this-weekend.
# REMINDERS_URL names another server, such as one on this computer.
usage() { sed -n '2,16s/^# \{0,1\}//p' "$0" >&2; exit 2; }

what=count to= title= body=
[ $# -gt 0 ] || usage
while [ $# -gt 0 ]; do
  case "$1" in
    --to | --title | --body | --weekend) [ $# -ge 2 ] || usage ;;
  esac
  case "$1" in
    --to) to=$2; shift ;;
    --title) title=$2; shift ;;
    --body) body=$2; shift ;;
    --weekend) case "$2" in on | off) what=weekend-$2 ;; *) usage ;; esac; shift ;;
    --send) what=send ;;
    --stop) what=stop ;;
    --results) what=results ;;
    *) usage ;;
  esac
  shift
done

url=$REMINDERS_URL
if [ -z "$url" ]; then
  port=18081
  ! nc -z 127.0.0.1 $port 2>/dev/null || { echo "something else uses port $port on this computer" >&2; exit 1; }
  fly proxy $port:8081 -a twenty-eight-game >/dev/null &
  proxy=$!
  trap 'kill $proxy 2>/dev/null' EXIT
  for _ in 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15; do nc -z 127.0.0.1 $port 2>/dev/null && break; sleep 1; done
  url=http://127.0.0.1:$port/
fi
# never asked twice: an answer that got lost doesn't mean that nothing was sent
jq -n --arg do "$what" --arg to "$to" --arg title "$title" --arg body "$body" '$ARGS.named' |
  curl -sS --fail-with-body --max-time 30 -H 'Content-Type: application/json' --data-binary @- "$url" | jq .
