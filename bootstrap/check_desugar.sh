#!/bin/sh
# Atac'taki desugar'ın OCaml sürümüyle (`--desugar`) aynı Kernel dökümünü verdiğini doğrular.
# Kullanım (depo kökünden): sh bootstrap/check_desugar.sh   (FLAGS=--interp ile yorumlayıcıda; FILES="a.ata b.ata" ile alt küme)
# Modül içeren dosyalar da kapsamdadır (elaborasyon bootstrap/modules.ata ile yapılır).
M=${M:-_build/default/bin/main.exe}
T=${TMPDIR:-/tmp}
sh bootstrap/check_fresh.sh || exit 1
cat bootstrap/lexer.ata bootstrap/ast.ata bootstrap/parser.ata bootstrap/astdump.ata bootstrap/modules.ata \
    bootstrap/prims.ata bootstrap/prelude_str.ata bootstrap/types_builtins.ata ${TYPES:-bootstrap/types.ata} bootstrap/types_init.ata bootstrap/kernel.ata bootstrap/desugar_prims.ata \
    bootstrap/desugar.ata bootstrap/desugar_main.ata > $T/atac_desugar_full.ata
bad=0; n=0
for f in ${FILES:-tests/*.ata examples/*.ata src/prelude.ata bootstrap/*.ata bootstrap/errors/*.ata bootstrap/perrors/*.ata bootstrap/desugar_cases/*.ata bootstrap/types_cases/*.ata bootstrap/modules_cases/*.ata bootstrap/exhaust_cases/*.ata}; do
  [ -f "$f" ] || continue
  n=$((n+1))
  $M --desugar "$f" > $T/ds_ocaml.txt 2>&1
  $M ${FLAGS} $T/atac_desugar_full.ata "$f" > $T/ds_atac.txt 2>&1
  if ! cmp -s $T/ds_ocaml.txt $T/ds_atac.txt; then
    echo "FARK (desugar) $f"; diff $T/ds_ocaml.txt $T/ds_atac.txt | cut -c1-300 | head -6; bad=1
  fi
done
[ $bad = 0 ] && echo "bootstrap desugar: $n dosyada özdeş"
exit $bad
