#!/bin/sh
# Atac'taki bayt kodu VM'inin OCaml `main.exe FILE` ile ayni ciktiyi verdigini dogrular (stdout+stderr birlestirilmis).
# Kullanim (depo kokunden): sh bootstrap/check_vm.sh   (FILES="a.ata b.ata" ile alt kume; TMO=saniye zaman asimi)
# Karsilastirilan: `main.exe FILE 2>&1` (Uyari bloklari suzulur: dokumde yok) ile
#   `main.exe vm_birlesik.ata dokum.txt FILE 2>&1`. VM'de stderr ilkeli olmadigindan hata iletileri stdout'a yazilir.
M=${M:-_build/default/bin/main.exe}
T=${TMPDIR:-/tmp}
TMO=${TMO:-120}
cat bootstrap/bcode.ata bootstrap/vm.ata bootstrap/vm_prims.ata bootstrap/vm_main.ata > $T/atac_vm_full.ata
bad=0; n=0
for f in ${FILES:-tests/*.ata examples/*.ata bootstrap/vm_cases/*.ata}; do
  [ -f "$f" ] || continue
  n=$((n+1))
  timeout $TMO $M "$f" 2>&1 | awk 'skip>0{skip--;next} /^Uyarı \(satır/{skip=2;next} {print}' > $T/vm_ocaml.txt
  $M --bcdump "$f" > $T/vm_dump.bc 2>&1
  timeout $TMO $M ${FLAGS} $T/atac_vm_full.ata $T/vm_dump.bc "$f" > $T/vm_atac.txt 2>&1
  if ! cmp -s $T/vm_ocaml.txt $T/vm_atac.txt; then
    echo "FARK (vm) $f"; diff $T/vm_ocaml.txt $T/vm_atac.txt | cut -c1-300 | head -6; bad=1
  fi
done
[ $bad = 0 ] && echo "bootstrap vm: $n dosyada özdeş"
exit $bad
