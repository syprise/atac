#!/bin/sh
# Üretilmiş bootstrap/prelude_str.ata, src/prelude.ata ile güncel mi? (depo kökünden; check_*.sh çağırır)
T=${TMPDIR:-/tmp}
sh bootstrap/gen_prelude.sh $T/prelude_str_gen.ata > /dev/null
cmp -s $T/prelude_str_gen.ata bootstrap/prelude_str.ata || { echo "prelude_str.ata ESKİ: sh bootstrap/gen_prelude.sh ile yeniden üretin"; exit 1; }
