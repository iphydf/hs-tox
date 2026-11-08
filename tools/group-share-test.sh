#!/usr/bin/env bash
# Test group-peer against tox-share-peer (a c-toxcore client hosting local DHT
# nodes and a TCP relay). Start a private group on group-peer and invite the C
# client. Both peers exchange a message, then the C client shares a file for
# group-peer to download and requests group history to verify the C message
# appears.
set -eu

C_PEER="$1"
PEER="$2"
OWN_WORK=
if [ -n "${TEST_TMPDIR:-}" ]; then
  WORK="$TEST_TMPDIR"
else
  WORK=$(mktemp -d)
  OWN_WORK=1
fi

C_PID=
PEER_PID=
cleanup() {
  kill $C_PID $PEER_PID 2>/dev/null || true
  wait 2>/dev/null || true
  if [ -n "$OWN_WORK" ]; then
    rm -r "$WORK"
  fi
}
trap cleanup EXIT

# wait_for FILE PATTERN SECONDS
wait_for() {
  for _ in $(seq $(($3 * 10))); do
    if grep -q "$2" "$1"; then
      return 0
    fi
    sleep 0.1
  done
  return 1
}

fail() {
  echo "FAIL: $1"
  for log in "$WORK"/*.log; do
    echo "=== $log"
    grep -v '^LOG ' "$log" | tail -n 50
  done
  exit 1
}

head -c 300000 /dev/urandom >"$WORK/payload.bin"
mkdir -p "$WORK/received"

"$C_PEER" --dht-nodes 8 --tcp-relay-port $((20000 + RANDOM % 40000)) --share "$WORK/payload.bin" --say "hello from c" \
  >"$WORK/c-peer.log" 2>&1 &
C_PID=$!
wait_for "$WORK/c-peer.log" '^TOX_ID ' 10 || fail "C client did not start"

# Combine the TCP relay with a DHT UDP port because group-peer requires TCP
# relays.
RELAY=$(sed -n 's/^TCP_RELAY //p' "$WORK/c-peer.log")
NODE_PORT=$(sed -n 's/^DHT_NODE [^:]*:\([0-9]*\):.*/\1/p' "$WORK/c-peer.log" | head -n 1)
NODE="${RELAY%%:*}:$NODE_PORT:${RELAY#*:}"

"$PEER" --node "$NODE" --add "$(sed -n 's/^TOX_ID //p' "$WORK/c-peer.log")" --received "$WORK/received" --say "hello from group-peer" \
  >"$WORK/peer.log" 2>&1 &
PEER_PID=$!

wait_for "$WORK/peer.log" '^FRIEND_ONLINE$' 30 || fail "group-peer did not see the C client online"
wait_for "$WORK/peer.log" '^MEMBER_JOINED ' 20 || fail "C client did not join the group-peer group"
wait_for "$WORK/c-peer.log" '^MESSAGE hello from group-peer$' 10 || fail "C client did not receive the group-peer message"
wait_for "$WORK/peer.log" '^MESSAGE .* hello from c$' 10 || fail "group-peer did not receive the C client message"
wait_for "$WORK/peer.log" '^DOWNLOADED ' 30 || fail "group-peer did not download the shared file"
[ "$(sed -n 's/^DOWNLOADED [^ ]* 300000 //p' "$WORK/peer.log")" = "$(sha1sum "$WORK/payload.bin" | cut -d' ' -f1)" ] ||
  fail "group-peer downloaded a different file"
wait_for "$WORK/c-peer.log" '^HISTORY_TEXT hello from c$' 20 || fail "group-peer did not answer the history request"

echo "PASS"
