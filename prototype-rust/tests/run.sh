#!/bin/sh
# Tüm tests/*.ata dosyalarını çalıştırıp .expected ile karşılaştırır.
cd "$(dirname "$0")/.." || exit 1
fail=0
for f in tests/*.ata; do
  exp="${f%.ata}.expected"
  out=$(./target/release/atac "$f" 2>&1)
  if [ "$out" = "$(cat "$exp")" ]; then echo "ok    $f"; else echo "FAIL  $f"; echo "$out" | head -5; fail=1; fi
done
exit $fail
