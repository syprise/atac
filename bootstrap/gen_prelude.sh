#!/bin/sh
# src/prelude.ata metnini Atac dizgisi olarak gömer: bootstrap/prelude_str.ata (depo kökünden çalıştırın).
# Atac'ta yazılmış hat (atac_tam.ata ve bootstrap/*_main.ata) prelude'u diskten değil buradan okur; böylece her dizinden çalışır.
# prelude.ata değişince yeniden üretin (check_*.sh eski olup olmadığını denetler).
O=${1:-bootstrap/prelude_str.ata}
{
  printf '(* ÜRETİLMİŞTİR: sh bootstrap/gen_prelude.sh -- src/prelude.ata metni (prelude_src). Elle düzenlemeyin. *)\n'
  printf 'let prelude_src = String.concat "" [\n'
  awk '{ s=$0; gsub(/\\/, "\\\\", s); gsub(/"/, "\\\"", s); gsub(/\t/, "\\t", s); gsub(/\r/, "\\r", s); printf "  \"%s\\n\";\n", s }' src/prelude.ata
  printf '  ]\n'
} > "$O"
echo "$O"
