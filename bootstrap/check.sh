#!/bin/sh
# Atac ile yazılmış lexer ve ayrıştırıcının OCaml sürümleriyle aynı dökümü verdiğini doğrular.
# Kullanım: sh bootstrap/check.sh            (lexer + ayrıştırıcı)
# FLAGS=--interp ile yorumlayıcıda da çalıştırılabilir.
M=${M:-_build/default/bin/main.exe}
T=${TMPDIR:-/tmp}
cat bootstrap/lexer.ata bootstrap/lex_main.ata > $T/atac_lex_full.ata
cat bootstrap/lexer.ata bootstrap/ast.ata bootstrap/parser.ata bootstrap/astdump.ata bootstrap/ast_main.ata > $T/atac_ast_full.ata
bad=0; n=0
for f in tests/*.ata src/prelude.ata examples/*.ata bootstrap/*.ata bootstrap/errors/*.ata bootstrap/perrors/*.ata; do
  [ -f "$f" ] || continue
  n=$((n+1))
  $M --tokens "$f" > $T/tok_ocaml.txt 2>&1
  $M ${FLAGS} $T/atac_lex_full.ata "$f" > $T/tok_atac.txt 2>&1
  if ! cmp -s $T/tok_ocaml.txt $T/tok_atac.txt; then
    echo "FARK (lexer) $f"; diff $T/tok_ocaml.txt $T/tok_atac.txt | head -5; bad=1
  fi
  $M --ast "$f" > $T/ast_ocaml.txt 2>&1
  $M ${FLAGS} $T/atac_ast_full.ata "$f" > $T/ast_atac.txt 2>&1
  if ! cmp -s $T/ast_ocaml.txt $T/ast_atac.txt; then
    echo "FARK (ast) $f"; diff $T/ast_ocaml.txt $T/ast_atac.txt | cut -c1-300 | head -6; bad=1
  fi
done
[ $bad = 0 ] && echo "bootstrap lexer + ayrıştırıcı: $n dosyada özdeş"
exit $bad
