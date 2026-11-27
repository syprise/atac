#!/bin/sh
# Atac'taki bayt kodu derleyicisinin OCaml sürümüyle (`--bcdump`) aynı dökümü verdiğini doğrular.
# Kullanım (depo kökünden): sh bootstrap/check_bytecode.sh   (FLAGS=--interp; FILES="a.ata b.ata" ile alt küme)
M=${M:-_build/default/bin/main.exe}
T=${TMPDIR:-/tmp}
sh bootstrap/check_fresh.sh || exit 1
cat bootstrap/lexer.ata bootstrap/ast.ata bootstrap/parser.ata bootstrap/astdump.ata bootstrap/modules.ata \
    bootstrap/prims.ata bootstrap/prelude_str.ata bootstrap/types_builtins.ata ${TYPES:-bootstrap/types.ata} bootstrap/types_init.ata bootstrap/kernel.ata bootstrap/desugar_prims.ata \
    bootstrap/desugar.ata bootstrap/bcode.ata bootstrap/bytecode.ata bootstrap/bytecode_main.ata > $T/atac_bytecode_full.ata
bad=0; n=0
for f in ${FILES:-tests/*.ata examples/*.ata src/prelude.ata bootstrap/*.ata bootstrap/errors/*.ata bootstrap/perrors/*.ata bootstrap/desugar_cases/*.ata bootstrap/types_cases/*.ata bootstrap/modules_cases/*.ata bootstrap/exhaust_cases/*.ata bootstrap/bytecode_cases/*.ata}; do
  [ -f "$f" ] || continue
  n=$((n+1))
  $M --bcdump "$f" > $T/bc_ocaml.txt 2>&1
  $M ${FLAGS} $T/atac_bytecode_full.ata "$f" > $T/bc_atac.txt 2>&1
  if ! cmp -s $T/bc_ocaml.txt $T/bc_atac.txt; then
    echo "FARK (bytecode) $f"; diff $T/bc_ocaml.txt $T/bc_atac.txt | cut -c1-300 | head -6; bad=1
  fi
done
[ $bad = 0 ] && echo "bootstrap bytecode: $n dosyada özdeş"
exit $bad
