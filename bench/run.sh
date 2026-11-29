#!/bin/sh
# Yerel kod hız ölçümü (depo kökünden): sh bench/run.sh   (M=main.exe yolu, CC, CFLAGS, N=tekrar; en iyi süre yazılır)
cd "$(dirname "$0")/.." || exit 1
M=${M:-_build/default/bin/main.exe}; CC=${CC:-gcc}; CFLAGS=${CFLAGS:--O2 -w}; N=${N:-3}
T=$(mktemp -d "${TMPDIR:-/tmp}/atac_bench.XXXXXX"); trap 'rm -rf "$T"' EXIT
for f in bench/fib35.ata bench/loop100m.ata bench/listsort.ata bench/match_bench.ata tests/vm_deep.ata; do
  $M --emit-c $f > $T/p.c && $CC $CFLAGS $T/p.c -o $T/prog -pthread -lm || { echo "derleme hatası $f"; continue; }
  best=999999
  i=0; while [ $i -lt $N ]; do
    s=$(date +%s.%N); $T/prog > $T/out.txt 2>&1; e=$(date +%s.%N)
    t=$(echo "$e - $s" | bc -l); if [ $(echo "$t < $best" | bc -l) = 1 ]; then best=$t; fi
    i=$((i+1))
  done
  printf '%-22s %6.3f sn   %s\n' $f $best "$(tr '\n' ' ' < $T/out.txt | cut -c1-60)"
done
