#!/usr/bin/env bash
# SIQS / ECM のベンチマーク。最適化の前後で同じ条件を比較するために使う。
#
#   bench/run.sh            # 既定セット (62/70 桁)
#   bench/run.sh full       # 80 桁も含む
#   bench/run.sh ecm        # ECM 単体
#
# 環境変数:
#   PF        使用するバイナリ (既定: cabal list-bin pf)
#   REPEAT    繰り返し回数 (既定: 1)
#   BUDGET    予算秒 (既定: 3000)
set -eu

PF="${PF:-$(cabal list-bin pf)}"
REPEAT="${REPEAT:-1}"
BUDGET="${BUDGET:-3000}"
MODE="${1:-default}"

# バランス型半素数（両因数がほぼ同じ大きさ = SIQS の想定敵）
N62=10000000000000000000000000082809000000000000000000000026535033
N70=1000000000000000000000000000001788090000000000000000000000000678034917
N80=10000000000000000000000000000000000178369000000000000000000000000000000674384403
N90=100000000000000000000000000000000000000017800100000000000000000000000000000000000673156339

# ECM 用（小さめの因数を持つ合成数）
E39=340282366920938463463374607431768211457
E50=10000000000000000000191689000000000000000841079631

run_one() {
  local label="$1" n="$2" extra="${3:-}"
  local best="" t
  for _ in $(seq 1 "$REPEAT"); do
    local start end
    start=$(date +%s.%N)
    # shellcheck disable=SC2086
    "$PF" $extra "$n" --time "$BUDGET" -q > /dev/null
    end=$(date +%s.%N)
    t=$(echo "$end - $start" | bc)
    if [ -z "$best" ] || [ "$(echo "$t < $best" | bc)" = "1" ]; then best="$t"; fi
  done
  printf "  %-14s %8.2f 秒\n" "$label" "$best"
}

echo "=== ベンチマーク ($(date '+%F %T')) ==="
echo "  binary : $PF"
echo "  repeat : $REPEAT"
nproc 2>/dev/null | sed 's/^/  cores  : /' || true
echo

case "$MODE" in
  ecm)
    echo "[ECM (エンジン経由)]"
    run_one "39桁" "$E39"
    run_one "50桁" "$E50"
    ;;
  full)
    echo "[SIQS 単体]"
    run_one "62桁" "$N62" --siqs
    run_one "70桁" "$N70" --siqs
    run_one "80桁" "$N80" --siqs
    run_one "90桁" "$N90" --siqs
    ;;
  *)
    echo "[SIQS 単体]"
    run_one "62桁" "$N62" --siqs
    run_one "70桁" "$N70" --siqs
    ;;
esac
