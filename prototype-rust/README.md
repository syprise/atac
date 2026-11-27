# Atac

OCaml'dan esinlenmiş, küçük bir fonksiyonel dil. Rust ile yazılmıştır, bağımlılığı yoktur.

```
cargo build --release
./target/release/atac            # REPL (girdiyi ;; ile bitirin)
./target/release/atac dosya.ata # dosya çalıştır
./target/release/atac -v dosya.ata  # her tanım için `val x : tip = değer` yaz
./tests/run.sh                   # uçtan uca testler
```

## Var olanlar
- Hindley-Milner tip çıkarımı, let-polimorfizmi, value restriction (`'_a` zayıf tipler)
- Cebirsel veri tipleri (parametrik, özyinelemeli), tip takma adları
- Pattern matching: iç içe desenler, or-desenler (`A | B`), `when` korumaları, liste ve tuple desenleri
- Kapsamlılık analizi: eksik durum örneği ve gereksiz kol uyarıları (Maranget)
- Kuyruk çağrısı optimizasyonu, closure'lar, currying, `ref`, `;` dizilimi
- Özyinelemeli ve karşılıklı özyinelemeli `let rec ... and ...`
- Standart kütüphane `src/prelude.ata` içinde, Atac'nin kendisiyle yazılmıştır (`List.*`, `Option.*`)

## Henüz olmayanlar (sıradaki adımlar)
`try/with` ve istisnalar, record tipleri, modül sistemi ve functor'lar, `char`, GADT'ler,
bytecode/native derleme, ve en sonunda derleyiciyi Atac'nin kendisiyle yeniden yazmak (bootstrap).

## Yapı
`lexer.rs` → `parser.rs` → `types.rs` (HM çıkarımı) → `exhaust.rs` (uyarılar) → `eval.rs` (yorumlayıcı)
