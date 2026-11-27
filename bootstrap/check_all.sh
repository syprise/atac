#!/bin/sh
# Tüm kontroller tek komutta, sırayla, her biri kendi geçici dizininde (paylaşılan /tmp çakışması olmaz).
#   sh bootstrap/check_all.sh            hepsi (uzun sürer)
#   QUICK=1 sh bootstrap/check_all.sh    yalnızca hızlı olanlar (dune, tests, prims, ayrıştırıcı, modüller, tipler)
#   NO_OCAML=1 sh bootstrap/check_all.sh OCaml'sız (OCaml yoksa kendiliğinden): gcc ile tohumdan yerel atac kurulur (sabit nokta),
#                                        testler yerel atac ile ve yerel koda derlenerek, tohum güncelliği, yerleşik tablolar
# Depo kökünden çalıştırın. Çıkış kodu: hepsi geçtiyse 0.
cd "$(dirname "$0")/.." || exit 1
ROOT=$(pwd); BASE=${TMPDIR:-/tmp}/atac_check_$$; mkdir -p "$BASE"
fail=0; summary=""
run() {  # ad komut...
  name=$1; shift
  mkdir -p "$BASE/$name"
  start=$(date +%s)
  out=$(TMPDIR="$BASE/$name" TMO=${TMO:-400} "$@" 2>&1); rc=$?
  secs=$(( $(date +%s) - start ))
  last=$(printf '%s\n' "$out" | tail -1)
  if [ $rc -eq 0 ]; then st=OK; else st=HATA; fail=1; printf '%s\n' "$out" | tail -15; fi
  summary="$summary
$st  $name (${secs}s)  $last"
  echo "$st  $name (${secs}s)"
}
if [ -n "$NO_OCAML" ] || [ ! -x "${M:-_build/default/bin/main.exe}" ]; then
  export NO_OCAML=1 A="$BASE/native/atac"
  run native-build sh -c "SEED=1 sh bootstrap/build_native.sh $BASE/native"
  run tests-native sh tests/run_native.sh
  run native-code  sh tests/check_native.sh
  run prims        sh bootstrap/check_prims.sh
  run seed         sh bootstrap/check_seed.sh
  rm -rf "$BASE"
  echo; echo "=== ÖZET (OCaml'sız) ==="; echo "$summary" | sed '/^$/d'
  [ $fail = 0 ] && echo "HEPSİ GEÇTİ" || echo "BAZI KONTROLLER BAŞARISIZ"
  exit $fail
fi
run dune        sh -c 'dune build 2>&1 | head -20; test -z "$(dune build 2>&1)"'
run tests       sh -c 'out=$(sh tests/run.sh 2>&1); echo "$out" | grep -v "^ok"; ! echo "$out" | grep -q "^FAIL"'
run prims       sh bootstrap/check_prims.sh
run seed        sh bootstrap/check_seed.sh
run lexer       sh bootstrap/check.sh
run modules     sh bootstrap/check_modules.sh
run types       sh bootstrap/check_types.sh
if [ -z "$QUICK" ]; then
  run native      sh tests/check_native.sh
  run exhaust     sh bootstrap/check_exhaust.sh
  run desugar     sh bootstrap/check_desugar.sh
  run bytecode    sh bootstrap/check_bytecode.sh
  run vm          sh bootstrap/check_vm.sh        # check_atac ile aynı anda değil, sırayla
  run atac        sh bootstrap/check_atac.sh
  run emitc       sh bootstrap/check_emitc.sh
fi
rm -rf "$BASE"
echo; echo "=== ÖZET ==="; echo "$summary" | sed '/^$/d'
[ $fail = 0 ] && echo "HEPSİ GEÇTİ" || echo "BAZI KONTROLLER BAŞARISIZ"
exit $fail
