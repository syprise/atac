#!/bin/sh
# Atac'ı bağımsız yerel çalıştırılabilir dosya olarak kurar:  sh bootstrap/build_native.sh [çıktı_dizini]
#  aşama 0: OCaml main.exe atac_tam.ata'yı C'ye çevirir; OCaml yoksa (ya da SEED=1) depodaki tohum C kullanılır
#  aşama 1: gcc ile ./atac; artık OCaml'sız:  atac dosya.ata | atac --emit-c d.ata | atac --build prog d.ata | atac --bcdump d.ata
#  aşama 2: atac kendini yeniden derler (atac --build atac2 atac_tam.ata); iki C dosyası özdeş olmalı (sabit nokta)
set -e
OUT=${1:-_native}; mkdir -p "$OUT"
M=${M:-_build/default/bin/main.exe}
sh bootstrap/build_atac.sh "$OUT/atac_tam.ata" >/dev/null
if [ -n "$SEED" ] || [ ! -x "$M" ]; then
  # OCaml'sız kurulum: depodaki tohum C dosyası (bootstrap/seed/atac_stage0.c.gz) kullanılır
  gunzip -c bootstrap/seed/atac_stage0.c.gz > "$OUT/atac_stage0.c"
  echo "aşama 0: tohum C (OCaml kullanılmadı)"
else
  $M --emit-c "$OUT/atac_tam.ata" > "$OUT/atac_stage0.c"
fi
gcc -O2 -w "$OUT/atac_stage0.c" -o "$OUT/atac" -pthread -lm
echo "aşama 1: $OUT/atac"
if [ -z "$NO_STAGE2" ]; then
  "$OUT/atac" --build "$OUT/atac2" "$OUT/atac_tam.ata"
  cmp "$OUT/atac_stage0.c" "$OUT/atac2.c" && echo "aşama 2: atac2.c == atac_stage0.c (sabit nokta)"
fi
