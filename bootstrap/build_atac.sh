#!/bin/sh
# Tam hat tek dosyada: bootstrap/atac_tam.ata (depo kokunden calistirin)
O=${1:-/tmp/atac_tam.ata}
trim() { awk '/^let \(\) =/{exit} {print}' "$1"; }
{ cat bootstrap/lexer.ata bootstrap/ast.ata bootstrap/parser.ata bootstrap/astdump.ata bootstrap/modules.ata \
      bootstrap/prims.ata bootstrap/prelude_str.ata bootstrap/types_builtins.ata bootstrap/types.ata bootstrap/types_init.ata bootstrap/exhaust.ata bootstrap/kernel.ata bootstrap/desugar_prims.ata \
      bootstrap/desugar.ata bootstrap/bcode.ata bootstrap/bytecode.ata
  trim bootstrap/bytecode_main.ata
  cat bootstrap/vm.ata bootstrap/vm_prims.ata
  trim bootstrap/vm_main.ata
  cat bootstrap/runtime_c_str.ata bootstrap/emit_c.ata
  cat bootstrap/repl.ata bootstrap/atac_main.ata; } > $O
echo $O
