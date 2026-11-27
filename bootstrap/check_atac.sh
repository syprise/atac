#!/bin/sh
# Uctan uca Atac hatti (atac_tam.ata) ile OCaml `main.exe FILE` ciktisinin ayni oldugunu dogrular.
M=${M:-_build/default/bin/main.exe}; T=${TMPDIR:-/tmp}; TMO=${TMO:-300}
sh bootstrap/check_fresh.sh || exit 1
sh bootstrap/build_atac.sh $T/atac_tam.ata >/dev/null
bad=0; n=0
for f in ${FILES:-tests/*.ata examples/*.ata bootstrap/vm_cases/*.ata}; do
  [ -f "$f" ] || continue; n=$((n+1))
  timeout $TMO $M "$f" > $T/a_ocaml.txt 2>&1
  timeout $TMO $M ${FLAGS} $T/atac_tam.ata "$f" > $T/a_atac.txt 2>&1
  cmp -s $T/a_ocaml.txt $T/a_atac.txt || { echo "FARK (atac) $f"; diff $T/a_ocaml.txt $T/a_atac.txt | cut -c1-300 | head -6; bad=1; }
done
[ $bad = 0 ] && echo "bootstrap atac (uçtan uca): $n dosyada özdeş"
exit $bad
