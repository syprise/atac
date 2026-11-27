#!/bin/sh
# Atac ile yazılmış tip denetleyicisinin (modül elaborasyonu dahil) OCaml sürümüyle (`--types`) aynı dökümü verdiğini doğrular.
# Kullanım (depo kökünden): sh bootstrap/check_types.sh      (FLAGS=--interp ile yorumlayıcıda da)
M=${M:-_build/default/bin/main.exe}
T=${TMPDIR:-/tmp}
sh bootstrap/check_fresh.sh || exit 1
cat bootstrap/lexer.ata bootstrap/ast.ata bootstrap/parser.ata bootstrap/modules.ata bootstrap/prims.ata bootstrap/prelude_str.ata bootstrap/types_builtins.ata bootstrap/types.ata bootstrap/types_init.ata bootstrap/types_main.ata > $T/atac_types_full.ata
bad=0; n=0
for f in tests/*.ata examples/*.ata src/prelude.ata bootstrap/*.ata bootstrap/errors/*.ata bootstrap/perrors/*.ata bootstrap/modules_cases/*.ata bootstrap/types_cases/*.ata; do
  [ -f "$f" ] || continue
  n=$((n+1))
  $M --types "$f" > $T/types_ocaml.txt 2>&1
  $M ${FLAGS} $T/atac_types_full.ata "$f" > $T/types_atac.txt 2>&1
  if ! cmp -s $T/types_ocaml.txt $T/types_atac.txt; then
    echo "FARK (types) $f"; diff $T/types_ocaml.txt $T/types_atac.txt | cut -c1-300 | head -6; bad=1
  fi
done
[ $bad = 0 ] && echo "bootstrap tip denetleyicisi: $n dosyada özdeş"
exit $bad
