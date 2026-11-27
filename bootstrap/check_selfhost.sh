#!/bin/sh
# Bağımsız yerel `atac` (OCaml'sız; bootstrap/build_native.sh ile kurulur) çıktıları OCaml main.exe ile aynı mı?
A=${A:-_native/atac}; M=${M:-_build/default/bin/main.exe}; T=${TMPDIR:-/tmp}; TMO=${TMO:-300}
A=$(cd "$(dirname "$A")" && pwd)/$(basename "$A"); ROOT=$(pwd)
[ -x "$A" ] || { echo "$A yok: önce sh bootstrap/build_native.sh"; exit 1; }
bad=0; n=0
for f in ${FILES:-tests/*.ata examples/*.ata bootstrap/vm_cases/*.ata}; do
  [ -f "$f" ] || continue; n=$((n+1))
  timeout $TMO $M --vm "$f" 2>&1 | awk 'skip>0{skip--;next} /^Uyarı \(satır/{skip=2;next} {print}' > $T/s_ocaml.txt
  (cd / && timeout $TMO "$A" "$ROOT/$f") > $T/s_atac.txt 2>&1
  cmp -s $T/s_ocaml.txt $T/s_atac.txt || { echo "FARK (selfhost) $f"; diff $T/s_ocaml.txt $T/s_atac.txt | cut -c1-200 | head -4; bad=1; }
done
[ $bad = 0 ] && echo "bootstrap selfhost (bağımsız atac, başka dizinden): $n dosyada özdeş"
exit $bad
