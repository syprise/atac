#!/bin/sh
# OCaml'sız test koşusu: tests/*.ata dosyalarını yerel `atac` ile (A=...; yoksa tohumdan kurulur) çalıştırıp .expected ile karşılaştırır.
# Kullanım (depo kökünden): sh tests/run_native.sh   (MODE=build: her dosya gcc ile yerel koda derlenip öyle çalıştırılır)
cd "$(dirname "$0")/.." || exit 1
A=${A:-_native/atac}
[ -x "$A" ] || { SEED=1 NO_STAGE2=1 sh bootstrap/build_native.sh "$(dirname "$A")" >/dev/null || exit 1; }
T=$(mktemp -d "${TMPDIR:-/tmp}/atac_rn.XXXXXX"); trap 'rm -rf "$T"' EXIT
fail=0; n=0
for f in tests/*.ata; do
  exp="${f%.ata}.expected"; n=$((n+1))
  if [ "$MODE" = build ]; then
    "$A" --build "$T/p" "$f" >/dev/null 2>&1 && out=$("$T/p" 2>&1) || out="derleme hatası"
  else
    out=$("$A" "$f" 2>&1)
  fi
  if [ "$out" = "$(cat "$exp")" ]; then :; else echo "FAIL  $f"; echo "$out" | head -5; fail=1; fi
done
out=$("$A" tests/multi/main.ata 2>&1)
[ "$out" = "$(cat tests/multi/main.expected)" ] || { echo "FAIL  tests/multi/main.ata"; echo "$out" | head -5; fail=1; }
[ $fail = 0 ] && echo "yerel atac: $n test dosyası beklenen çıktıyla özdeş"
exit $fail
