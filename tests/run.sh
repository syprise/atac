#!/bin/sh
# Tüm tests/*.ata dosyalarını hem bayt kodu VM'inde hem de yorumlayıcıda çalıştırıp
# .expected ile karşılaştırır. `vm_*.ata` yalnızca VM'de çalışır (derin özyineleme).
cd "$(dirname "$0")/.." || exit 1
dune build 2>/dev/null || { dune build; exit 1; }
BIN=_build/default/bin/main.exe
fail=0
for f in tests/*.ata; do
  exp="${f%.ata}.expected"
  case "$f" in tests/vm_*) modes="--vm" ;; *) modes="--vm --interp" ;; esac
  for m in $modes; do
    out=$($BIN $m "$f" 2>&1)
    if [ "$out" = "$(cat "$exp")" ]; then echo "ok    $m $f"; else echo "FAIL  $m $f"; echo "$out" | head -5; fail=1; fi
  done
done
# çok dosyalı program (ad.ata + ad.mli): tests/multi/main.ata
out=$($BIN --vm tests/multi/main.ata 2>&1)
if [ "$out" = "$(cat tests/multi/main.expected)" ]; then echo "ok    --vm tests/multi/main.ata"; else echo "FAIL  tests/multi/main.ata"; echo "$out" | head -5; fail=1; fi
exit $fail
