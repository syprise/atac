#!/bin/sh
# Yerleşik tablo tutarlılığı (depo kökünden): kanonik bootstrap/prims.ata (ad, tip imzası, arite; sıra anlamlı) şunlarla uyuşmalı:
#  - OCaml `main.exe --prims` (Eval.prim_defs): ad + tip + arite + sıra
#  - src/runtime_a.c PRIMS X-tablosu: ad + arite + sıra
#  - bootstrap/vm_prims.ata vm_prim_table: ad + sıra
#  - bootstrap/emit_c.ata ec_prim_ids: ad kümesi ve C kimliği (X-tablosundaki kimlikle)
#  - exhaust.ata ex_prim_names / modules_main.ata prim_names: nitelikli (Modül.ad) adların kümesi
# types_builtins.ata ve desugar_prims.ata prims.ata'dan Atac içinde türetildiğinden ayrıca üretim gerekmez.
M=${M:-_build/default/bin/main.exe}
T=${TMPDIR:-/tmp}/chkprims.$$
mkdir -p $T
bad=0
fail() { echo "FARK ($1)"; bad=1; }
TAB=$(printf '\t')
# prims.ata -> ad<TAB>imza<TAB>arite
cat bootstrap/prims.ata - > $T/drv.ata <<'A'
let () = List.iter (fun (n, s, a) -> print_endline (String.concat (Char.to_string (Char.chr 9)) [n; s; string_of_int a])) prims
A
if [ -x "$M" ] && [ -z "$NO_OCAML" ]; then
  $M $T/drv.ata > $T/atac.tsv || fail "prims.ata çalıştırılamadı"
  $M --prims > $T/ocaml.tsv
  cmp -s $T/atac.tsv $T/ocaml.tsv || { fail "prims.ata <> OCaml Eval.prim_defs (ad/tip/arite/sıra)"; diff $T/atac.tsv $T/ocaml.tsv | head -8; }
else
  # OCaml'sız: prims.ata'yı yerel atac çalıştırır; OCaml tablosu karşılaştırması atlanır
  A=${A:-_native/atac}
  [ -x "$A" ] || SEED=1 NO_STAGE2=1 sh bootstrap/build_native.sh "$(dirname "$A")" >/dev/null
  "$A" $T/drv.ata > $T/atac.tsv || fail "prims.ata çalıştırılamadı"
fi
cut -f1,3 $T/atac.tsv > $T/name_ar.tsv
cut -f1 $T/atac.tsv > $T/names.txt
# C X-tablosu: X(id, "ad", arite)
grep -o 'X([a-z_0-9]*, "[^"]*", [0-9]*)' src/runtime_a.c | sed 's/^X(\([a-z_0-9]*\), "\(.*\)", \([0-9]*\))$/\2\t\3\t\1/' > $T/c.tsv
cut -f1,2 $T/c.tsv | cmp -s - $T/name_ar.tsv || { fail "src/runtime_a.c X-tablosu <> prims.ata (ad/arite/sıra)"; cut -f1,2 $T/c.tsv | diff - $T/name_ar.tsv | head -8; }
# vm_prims.ata
awk '/^let vm_prim_table/{f=1;next} f&&/^\]/{f=0} f' bootstrap/vm_prims.ata | grep -o '^  vm_[a-z0-9]* "[^"]*"' | sed 's/^[^"]*"\(.*\)"$/\1/' > $T/vm.txt
cmp -s $T/vm.txt $T/names.txt || { fail "vm_prims.ata vm_prim_table adları/sırası <> prims.ata"; diff $T/vm.txt $T/names.txt | head -8; }
# emit_c.ata ec_prim_ids: (ad, c_kimlik) çiftleri
awk '/^let ec_prim_ids/{f=1;next} f&&/^let /{f=0} f' bootstrap/emit_c.ata | grep -o '("[^"]*", "[a-z_0-9]*")' | sed 's/^("\(.*\)", "\(.*\)")$/\1\t\2/' | sort > $T/ec.tsv
cut -f1,3 $T/c.tsv | sort | cmp -s - $T/ec.tsv || { fail "emit_c.ata ec_prim_ids <> C X-tablosu/prims.ata (ad ve C kimliği)"; cut -f1,3 $T/c.tsv | sort | diff - $T/ec.tsv | head -8; }
# nitelikli adlar
grep '^[A-Z][A-Za-z_]*\.' $T/names.txt | sort > $T/dotted.txt
for spec in "bootstrap/exhaust.ata:ex_prim_names" "bootstrap/modules_main.ata:prim_names"; do
  f=${spec%%:*}; v=${spec##*:}
  awk -v v="let $v" 'index($0,v)==1{f=1} f{print} f&&/\]/{exit}' $f | grep -o '"[^"]*"' | tr -d '"' | sort > $T/q.txt
  cmp -s $T/q.txt $T/dotted.txt || { fail "$f $v <> prims.ata nitelikli adlar"; diff $T/q.txt $T/dotted.txt | head -6; }
done
n=$(wc -l < $T/atac.tsv)
rm -rf $T
[ $bad = 0 ] && echo "yerleşik tablolar: $n giriş, prims.ata = C = vm_prims = emit_c${NO_OCAML:+ (OCaml karşılaştırması atlandı)}"
exit $bad
