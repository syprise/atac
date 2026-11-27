#!/bin/sh
# Atac ile yazılmış kapsamlılık denetiminin (modules.ata ile elabore + tablolar mangled öğelerden) OCaml sürümüyle
# (--exhaust) aynı dökümü verdiğini doğrular. Kullanım (depo kökünden): sh bootstrap/check_exhaust.sh
# OCaml dökümü ERROR içeriyorsa ve Atac çıktısı aynı değilse (tip denetimi hatası: Atac tarafında tip
# denetleyici akışa dahil değil) dosya ATLANDI diye listelenir; ERROR çıktısı da özdeşse sayılır.
M=${M:-_build/default/bin/main.exe}
T=${TMPDIR:-/tmp}
sh bootstrap/check_fresh.sh || exit 1
B=bootstrap
cat $B/lexer.ata $B/ast.ata $B/parser.ata $B/modules.ata $B/prelude_str.ata $B/exhaust.ata $B/exhaust_main.ata > $T/atac_exh_full.ata
# birleşik (tek başına tip denetiminden geçen) bootstrap programları
cat $B/lexer.ata $B/ast.ata $B/parser.ata $B/astdump.ata $B/ast_main.ata > $T/atac_exh_c1.ata
cat $B/lexer.ata $B/ast.ata $B/parser.ata $B/astdump.ata $B/modules.ata $B/prelude_str.ata $B/modules_main.ata > $T/atac_exh_c2.ata
cat $B/lexer.ata $B/ast.ata $B/parser.ata $B/modules.ata $B/prims.ata $B/prelude_str.ata $B/types_builtins.ata $B/types.ata $B/types_init.ata $B/types_main.ata > $T/atac_exh_c3.ata
bad=0; n=0; skip=0
for f in tests/*.ata src/prelude.ata examples/*.ata $B/*.ata $B/exhaust_cases/*.ata $B/modules_cases/*.ata $B/types_cases/*.ata \
         $B/errors/*.ata $B/perrors/*.ata $T/atac_exh_full.ata $T/atac_exh_c1.ata $T/atac_exh_c2.ata $T/atac_exh_c3.ata; do
  [ -f "$f" ] || continue
  $M --exhaust "$f" > $T/exh_ocaml.txt 2>&1
  $M ${FLAGS} $T/atac_exh_full.ata "$f" > $T/exh_atac.txt 2>&1
  if cmp -s $T/exh_ocaml.txt $T/exh_atac.txt; then n=$((n+1)); continue; fi
  if grep -q '^ERROR' $T/exh_ocaml.txt && ! grep -q '^ERROR' $T/exh_atac.txt; then
    skip=$((skip+1)); echo "ATLANDI $f :: $(grep '^ERROR' $T/exh_ocaml.txt | head -1 | cut -c1-110)"; continue
  fi
  echo "FARK $f"; diff $T/exh_ocaml.txt $T/exh_atac.txt | cut -c1-300 | head -6; bad=1
done
[ $bad = 0 ] && echo "bootstrap exhaust: $n dosyada özdeş ($skip atlandı)"
exit $bad
