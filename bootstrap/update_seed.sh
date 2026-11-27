#!/bin/sh
# Tohum C dosyasını yeniler: bootstrap/seed/atac_stage0.c.gz = atac_tam.ata'nın C'si.
# OCaml main.exe varsa onunla, yoksa (ya da NO_OCAML=1) mevcut tohumdan kurulan yerel `atac` ile üretilir (OCaml'sız).
# Bootstrap kaynakları (bootstrap/*.ata) ya da C çalışma zamanı değiştiğinde çalıştırın; check_seed.sh bayatlığı yakalar.
set -e
M=${M:-_build/default/bin/main.exe}; T=${TMPDIR:-/tmp}
sh bootstrap/build_atac.sh $T/atac_tam_seed.ata >/dev/null
if [ -x "$M" ] && [ -z "$NO_OCAML" ]; then
  # birleşik program tip denetiminden geçmeli (hatalıysa OCaml yine de kısmi C üretir)
  $M $T/atac_tam_seed.ata | grep -q '^kullan' || { echo "atac_tam.ata geçersiz: $M $T/atac_tam_seed.ata"; exit 1; }
  $M --emit-c $T/atac_tam_seed.ata > $T/atac_stage0.c
else
  if [ -z "$A" ]; then A=$T/atac_seed_native/atac; rm -rf "$(dirname "$A")"; fi  # önbellek yok: her seferinde mevcut tohumdan kur
  [ -x "$A" ] || SEED=1 NO_STAGE2=1 sh bootstrap/build_native.sh "$(dirname "$A")" >/dev/null
  "$A" $T/atac_tam_seed.ata | grep -q '^kullan' || { echo "atac_tam.ata geçersiz"; exit 1; }
  "$A" --emit-c $T/atac_tam_seed.ata > $T/atac_stage0.c
fi
gzip -9 -n < $T/atac_stage0.c > $T/atac_stage0.c.gz
mv $T/atac_stage0.c.gz bootstrap/seed/atac_stage0.c.gz
ls -l bootstrap/seed/atac_stage0.c.gz
