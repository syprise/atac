#!/bin/sh
# Yerel kod (C arka ucu): `main.exe --emit-c F > out.c; gcc -O2 out.c` ile derlenen programın çıktısı (stdout+stderr birleşik)
# ve çıkış kodu, `main.exe --vm F` ile BİREBİR aynı olmalı. Uyarı blokları (derleme zamanı çıktısı, yerel kodda yok) süzülür.
# Kullanım (depo kökünden): sh tests/check_native.sh    (FILES="a.ata b.ata" alt küme; TMO=saniye; CC, CFLAGS; M=main.exe yolu; OCaml yoksa ya da NO_OCAML=1 ise A=yerel atac)
cd "$(dirname "$0")/.." || exit 1
M=${M:-_build/default/bin/main.exe}
if [ -x "$M" ] && [ -z "$NO_OCAML" ]; then RUNVM="$M --vm"; EMITC="$M --emit-c"
else # OCaml'sız: referans VM = yerel atac
  A=${A:-_native/atac}; [ -x "$A" ] || { SEED=1 NO_STAGE2=1 sh bootstrap/build_native.sh "$(dirname "$A")" >/dev/null || exit 1; }
  RUNVM="$A"; EMITC="$A --emit-c"
fi
CC=${CC:-gcc}
CFLAGS=${CFLAGS:--O2 -w}
TMO=${TMO:-120}
T=$(mktemp -d "${TMPDIR:-/tmp}/atac_native.XXXXXX")
trap 'rm -rf "$T"' EXIT
filt() { awk 'skip>0{skip--;next} /^Uyarı \(satır/{skip=2;next} {print}'; }
bad=0; n=0
for f in ${FILES:-tests/*.ata examples/*.ata}; do
  [ -f "$f" ] || continue
  grep -q 'native-skip' "$f" && continue
  n=$((n+1))
  timeout $TMO $RUNVM "$f" > $T/vm.raw 2>&1; vrc=$?
  filt < $T/vm.raw > $T/vm.txt
  if ! $EMITC "$f" > $T/p.c 2> $T/emit.err; then
    echo "FARK (emit-c başarısız) $f"; head -3 $T/emit.err; bad=1; continue
  fi
  if ! $CC $CFLAGS $T/p.c -o $T/prog -lm 2> $T/cc.err; then
    echo "FARK (gcc derleyemedi) $f"; head -5 $T/cc.err; bad=1; continue
  fi
  timeout $TMO $T/prog > $T/nat.raw 2>&1; nrc=$?
  filt < $T/nat.raw > $T/nat.txt
  if ! cmp -s $T/vm.txt $T/nat.txt || [ "$vrc" != "$nrc" ]; then
    echo "FARK $f (çıkış kodu vm=$vrc yerel=$nrc)"; diff $T/vm.txt $T/nat.txt | cut -c1-300 | head -6; bad=1
  fi
done
[ $bad = 0 ] && echo "yerel kod: $n dosyada özdeş (stdout+stderr+çıkış kodu)"
exit $bad
