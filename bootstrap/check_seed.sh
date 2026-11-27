#!/bin/sh
# Tohum C dosyası güncel mi? (atac_tam.ata'nın C'si ile bayt bayt aynı olmalı.) OCaml yoksa (ya da NO_OCAML=1) tohumdan kurulan yerel atac kullanılır.
M=${M:-_build/default/bin/main.exe}; T=${TMPDIR:-/tmp}
sh bootstrap/build_atac.sh $T/atac_tam_seed.ata >/dev/null
if [ -x "$M" ] && [ -z "$NO_OCAML" ]; then
  $M --emit-c $T/atac_tam_seed.ata > $T/seed_now.c
else
  if [ -z "$A" ]; then A=$T/atac_seed_native/atac; rm -rf "$(dirname "$A")"; fi  # önbellek yok: her seferinde mevcut tohumdan kur
  [ -x "$A" ] || SEED=1 NO_STAGE2=1 sh bootstrap/build_native.sh "$(dirname "$A")" >/dev/null
  "$A" --emit-c $T/atac_tam_seed.ata > $T/seed_now.c
fi
gunzip -c bootstrap/seed/atac_stage0.c.gz > $T/seed_old.c
if cmp -s $T/seed_now.c $T/seed_old.c; then echo "tohum C güncel ($(wc -c < $T/seed_old.c) bayt)"; else echo "TOHUM BAYAT: sh bootstrap/update_seed.sh çalıştırın"; exit 1; fi
