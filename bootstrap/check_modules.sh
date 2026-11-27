#!/bin/sh
# Atac'taki modül elaborasyonunun OCaml sürümüyle (--elab) aynı dökümü verdiğini doğrular.
# Kullanım (depo kökünden): sh bootstrap/check_modules.sh   (FLAGS=--interp ile yorumlayıcıda)
M=${M:-_build/default/bin/main.exe}
T=${TMPDIR:-/tmp}
sh bootstrap/check_fresh.sh || exit 1
cat bootstrap/lexer.ata bootstrap/ast.ata bootstrap/parser.ata bootstrap/astdump.ata bootstrap/modules.ata bootstrap/prelude_str.ata bootstrap/modules_main.ata > $T/atac_mod_full.ata
bad=0; n=0
for f in tests/*.ata src/prelude.ata examples/*.ata bootstrap/*.ata bootstrap/errors/*.ata bootstrap/perrors/*.ata bootstrap/modules_cases/*.ata; do
  [ -f "$f" ] || continue
  n=$((n+1))
  $M --elab "$f" > $T/mod_ocaml.txt 2>&1
  $M ${FLAGS} $T/atac_mod_full.ata "$f" > $T/mod_atac.txt 2>&1
  if ! cmp -s $T/mod_ocaml.txt $T/mod_atac.txt; then
    echo "FARK (elab) $f"; diff $T/mod_ocaml.txt $T/mod_atac.txt | cut -c1-300 | head -6; bad=1
  fi
done
[ $bad = 0 ] && echo "bootstrap modül elaborasyonu: $n dosyada özdeş"
exit $bad
