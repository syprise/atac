#!/bin/sh
# Atac'taki C arka ucu (bootstrap/emit_c.ata, atac_tam.ata --emit-c) ile OCaml `main.exe --emit-c` çıktısının BAYT BAYT aynı olduğunu
# `cmp` ile doğrular (depo kökünden çalıştırın). Ek olarak birkaç dosyada Atac'ın ürettiği C gcc ile derlenip çalıştırılır ve
# çıktısı (stdout+stderr, çıkış kodu) `main.exe --vm` ile karşılaştırılır.
# Ortam: FILES="a.ata b.ata" (alt küme), NATIVE="a.ata ..." (gcc ile denenecekler; NATIVE= boş: atla), TMO (sn), M, CC, CFLAGS.
# Not: OCaml tarafında ATAC_NO_PRUNE=1, Atac tarafında `--emit-c --no-prune` ile eşdeğer ayıklamasız çıktı da (ilk dosyada) denenir.
M=${M:-_build/default/bin/main.exe}; T=${TMPDIR:-/tmp}; TMO=${TMO:-600}; CC=${CC:-gcc}; CFLAGS=${CFLAGS:--O1 -w}
sh bootstrap/check_fresh.sh || exit 1
NATIVE=${NATIVE-tests/expr.ata examples/basic.ata bootstrap/vm_cases/args.ata bootstrap/vm_cases/exn_nested.ata bootstrap/vm_cases/tyerr.ata bootstrap/vm_cases/synerr.ata}
sh bootstrap/build_atac.sh $T/atac_tam.ata >/dev/null
bad=0; n=0; first=1
filt() { awk 'skip>0{skip--;next} /^Uyarı \(satır/{skip=2;next} {print}'; }
for f in ${FILES:-tests/*.ata examples/*.ata bootstrap/vm_cases/*.ata}; do
  [ -f "$f" ] || continue; n=$((n+1))
  timeout $TMO $M --emit-c "$f" > $T/ec_ocaml.c 2>&1
  timeout $TMO $M $T/atac_tam.ata --emit-c "$f" > $T/ec_atac.c 2>&1
  cmp -s $T/ec_ocaml.c $T/ec_atac.c || { echo "FARK (emit-c) $f"; cmp $T/ec_ocaml.c $T/ec_atac.c | head -2; bad=1; }
  if [ $first = 1 ]; then
    first=0
    ATAC_NO_PRUNE=1 timeout $TMO $M --emit-c "$f" > $T/ec_ocaml_np.c 2>&1
    timeout $TMO $M $T/atac_tam.ata --emit-c --no-prune "$f" > $T/ec_atac_np.c 2>&1
    cmp -s $T/ec_ocaml_np.c $T/ec_atac_np.c || { echo "FARK (emit-c, budamasız) $f"; bad=1; }
  fi
done
[ $bad = 0 ] && echo "bootstrap emit-c: $n dosyada özdeş C metni"
g=0
for f in $NATIVE; do
  [ -f "$f" ] || continue; g=$((g+1))
  timeout $TMO $M --vm "$f" > $T/ec_vm.raw 2>&1; vrc=$?; filt < $T/ec_vm.raw > $T/ec_vm.txt
  timeout $TMO $M $T/atac_tam.ata --emit-c "$f" > $T/ec_p.c 2>/dev/null
  if ! $CC $CFLAGS $T/ec_p.c -o $T/ec_prog -pthread -lm 2> $T/ec_cc.err; then echo "FARK (gcc derleyemedi) $f"; head -3 $T/ec_cc.err; bad=1; continue; fi
  timeout $TMO $T/ec_prog > $T/ec_nat.raw 2>&1; nrc=$?; filt < $T/ec_nat.raw > $T/ec_nat.txt
  if ! cmp -s $T/ec_vm.txt $T/ec_nat.txt || [ "$vrc" != "$nrc" ]; then
    echo "FARK (yerel) $f (çıkış kodu vm=$vrc yerel=$nrc)"; diff $T/ec_vm.txt $T/ec_nat.txt | cut -c1-200 | head -4; bad=1
  fi
done
[ $g -gt 0 ] && [ $bad = 0 ] && echo "bootstrap emit-c: $g dosyada Atac'ın C'si gcc ile derlenip VM ile aynı çıktıyı verdi"
# Kendi kendini derleme: atac_tam.ata'nın C'si OCaml'dan ve Atac'tan (VM üzerinde) aynı çıkmalı; SELF=1 ise ayrıca bu C gcc ile
# derlenip yerel `atac_tam` ile üretilen C de aynı olmalı (gcc ≈ 40-60 sn).
timeout $TMO $M --emit-c $T/atac_tam.ata > $T/ec_self_o.c 2>&1
timeout $TMO $M $T/atac_tam.ata --emit-c $T/atac_tam.ata > $T/ec_self_a.c 2>&1
if cmp -s $T/ec_self_o.c $T/ec_self_a.c; then echo "bootstrap emit-c: atac_tam kendi C'sini üretti (VM üzerinde), OCaml ile özdeş"; else echo "FARK (kendi kendini derleme, VM)"; bad=1; fi
if [ "${SELF:-0}" = 1 ]; then
  if $CC $CFLAGS $T/ec_self_a.c -o $T/ec_atac_native -pthread -lm 2> $T/ec_cc.err; then
    $T/ec_atac_native --emit-c $T/atac_tam.ata > $T/ec_self_n.c 2>&1
    if cmp -s $T/ec_self_o.c $T/ec_self_n.c; then echo "bootstrap emit-c: yerel (gcc) atac_tam de aynı C'yi üretti (sabit nokta)"; else echo "FARK (kendi kendini derleme, yerel)"; bad=1; fi
  else echo "FARK (gcc atac_tam'ı derleyemedi)"; head -3 $T/ec_cc.err; bad=1; fi
fi
exit $bad
