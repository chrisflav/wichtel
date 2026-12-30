#!/usr/bin/env bash
# End to end against the built binary: a round is created, filled, checked and drawn over HTTP,
# the organiser is refused the draw, and every participant reads a receiver of their own.
#
#   lake build wichtel && scripts/e2e.sh
set -euo pipefail

bin="${WICHTEL_BIN:-.lake/build/bin/wichtel}"
port="${WICHTEL_PORT:-18765}"
dir="$(mktemp -d)"
trap 'kill "$pid" 2>/dev/null || true; rm -rf "$dir"' EXIT

cat > "$dir/config.json" <<JSON
{ "port": $port, "dbPath": "$dir/w.db", "staticDir": "static",
  "publicOrigin": "http://127.0.0.1:$port", "printLinks": true }
JSON
"$bin" serve --config "$dir/config.json" > "$dir/out.log" 2> "$dir/err.log" &
pid=$!
base="http://127.0.0.1:$port"
for _ in $(seq 50); do curl -sf "$base/api/health" > /dev/null && break; sleep 0.2; done

json() { python3 -c "import json,sys; d=json.load(sys.stdin); print($1)"; }
call() { # METHOD PATH TOKEN [BODY] -> body; status in $dir/status
  local args=(-s -o "$dir/body" -w "%{http_code}" -X "$1" "$base/api/$2" -H "Content-Type: application/json")
  [ -n "$3" ] && args+=(-H "Authorization: Bearer $3")
  [ $# -ge 4 ] && args+=(--data "$4")
  curl "${args[@]}" > "$dir/status"
  cat "$dir/body"
}
expect() { # STATUS WHAT
  local got; got="$(cat "$dir/status")"
  if [ "$got" != "$1" ]; then echo "FAIL $2: status $got, expected $1: $(cat "$dir/body")"; exit 1; fi
  echo "ok   $2"
}

check() { # WHAT COMMAND...
  local what="$1"; shift
  if "$@"; then echo "ok   $what"; else echo "FAIL $what"; exit 1; fi
}

check "the page is served" grep -q '<main id="main">' <(curl -sf "$base/")
check "with a content security policy" grep -qi "content-security-policy" <(curl -sfI "$base/app.js")

org="$(call POST rounds "" '{"name":"E2E","locale":"en","rules":"forbid(G, R) :- household(G, H), household(R, H).\nsingle_cycle."}' | json 'd["organiserToken"]')"
expect 201 "a round is created"
for p in '{"name":"Anna","household":"a"}' '{"name":"Ben","household":"a"}' '{"name":"Clara","household":"b"}' \
         '{"name":"Dirk","household":"b"}' '{"name":"Emil"}'; do
  call POST round/participants "$org" "$p" > /dev/null
done
expect 201 "participants are added"
feasible="$(call GET round/check "$org" | json 'd["feasible"]')"
expect 200 "the round is checked"
check "and found feasible" [ "$feasible" = "True" ]
call POST round/draw "$org" > "$dir/draw.json"
expect 200 "the round is drawn"
call GET round/draw "$org" > /dev/null
expect 403 "the organiser cannot read the draw"

receivers=""
for link in $(json '" ".join(l["link"] for l in d["links"])' < "$dir/draw.json"); do
  tok="${link#*#}"
  me="$(call GET me "$tok" | json 'd["me"]["name"]')"
  rc="$(call POST me/reveal "$tok" | json 'd["receiver"]["name"]')"
  expect 200 "$me sees whom they give to"
  [ "$me" != "$rc" ] || { echo "FAIL $me gives to themselves"; exit 1; }
  receivers="$receivers$rc"$'\n'
done
check "five different receivers" [ "$(printf '%s' "$receivers" | sort -u | grep -c .)" = 5 ]
check "the links are printed" grep -q -- "--- to Anna" "$dir/out.log"
echo "all passed"
