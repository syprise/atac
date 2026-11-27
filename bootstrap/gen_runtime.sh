#!/bin/sh
# src/runtime_{a,b,c}.c metinlerini Atac dizgisi olarak gömer: bootstrap/runtime_c_str.ata (depo kökünden çalıştırın).
# ec_rt_a = runtime_a.c; ec_rt_b = runtime_b.c ^ runtime_c.c (src/dune'daki Cruntime.a / Cruntime.b ile aynı).
O=${1:-bootstrap/runtime_c_str.ata}
emit() { # ad dosyalar...
  n=$1; shift
  printf 'let %s = String.concat "" [\n' "$n"
  cat "$@" | awk '{ s=$0; gsub(/\\/, "\\\\", s); gsub(/"/, "\\\"", s); gsub(/\t/, "\\t", s); gsub(/\r/, "\\r", s); printf "  \"%s\\n\";\n", s }'
  printf '  ]\n\n'
}
{
  printf '(* ÜRETİLMİŞTİR: sh bootstrap/gen_runtime.sh -- src/runtime_{a,b,c}.c C çalışma zamanı metinleri (emit_c.ata kullanır). *)\n'
  emit ec_rt_a src/runtime_a.c
  emit ec_rt_b src/runtime_b.c src/runtime_c.c
} > "$O"
echo "$O"
