# Atac (OCaml)

OCaml'dan esinlenmiş küçük bir fonksiyonel dil; **OCaml ile yazılmıştır** (saf OCaml + dune, `unix` dışında bağımlılık yok).
`prototype-rust/` altındaki Rust prototipinin portudur; iki gerçekleme 38 vakalık bir karşılaştırma testinde birebir aynı çıktıyı verir.

```sh
dune build
dune exec atac -- dosya.ata        # dosya çalıştır
dune exec atac -- -v dosya.ata     # her tanım için `val x : tip = değer` yaz
dune exec atac -- -k dosya.ata     # her tanımın çekirdek (kernel) karşılığını da yazdır
dune exec atac -- -b dosya.ata     # her tanımın bayt kodunu da yazdır (disassembly)
dune exec atac -- --interp dosya.ata  # bayt kodu VM'i yerine ağaç yorumlayıcıyı kullan
dune exec atac                      # REPL: uçbirimde utop benzeri (aşağıya bakın); boru ile girdide `;;` ile biten girdiler
sh tests/run.sh                     # uçtan uca testler
dune utop src                       # kütüphaneyi utop içinde yükle (Atac.Parser, Atac.Types, ...)
```

OCaml 4.14 ile de derlenir. Varsayılan yürütücü bayt kodu VM'idir; Atac çağrıları OCaml yığınını kullanmadığından milyonlarca derinlikte özyineleme çalışır (sınır: 16M yığın yuvası, aşılırsa `Stack_overflow` hatası). `--interp` ağaç yorumlayıcıyı seçer (derin özyinelemede OCaml yığınına bağlıdır).
OCaml 5.x'te yığın dinamiktir (varsayılan 1 GB sınır).

## Yapı
| Dosya | Görevi |
|---|---|
| `src/syntax.ml` | AST, konum, sembol internleme, hata istisnaları |
| `src/lexer.ml` | sözcük çözümleyici (iç içe yorumlar, `List.map` gibi niteli isimler) |
| `src/parser.ml` | elle yazılmış özyinelemeli iniş ayrıştırıcısı, işleç öncelikleri |
| `src/types.ml` | Hindley-Milner çıkarımı: seviye tabanlı genelleme, value restriction, `'_a` zayıf tipler |
| `src/exhaust.ml` | kapsamlılık ve gereksiz-kol analizi (Maranget) |
| `src/modules.ml` | **modül sistemi**: `module`/`struct`/`sig`/`open`/functor'ları tip denetiminden önce düz, nitelikli isimlere (`M.f`) açar |
| `src/kernel.ml` | **çekirdek dil**: değerler + çözümlenmiş IR (de Bruijn yerelleri, global yuvalar, `KPrim1/2`), yazdırıcı |
| `src/desugar.ml` | yüzey AST → çekirdek: isim çözümü, desen yuvaları, `let`/`fun` desenlerinin indirgenmesi |
| `src/eval.ml` | yerleşikler ve çekirdek yorumlayıcısı; kuyruk çağrıları OCaml'ın kendi TCO'suna dayanır |
| `src/prelude.ata` | standart kütüphane, Atac ile yazılmış; derlemede `Prelude_src` olarak gömülür |
| `bin/main.ml` | CLI, REPL, hata raporlama |

## Çekirdek (kernel)
Boru hattı: `parse → modüllerin açılması → tip çıkarımı → kapsamlılık → desugar → eval`.
Çekirdekte bağlayıcılar yalnızca `KFun`, `KLet`, `KLetRec` ve `KMatch` kollarıdır; değişkenler isim değil
indekstir (`#0` en içteki yerel, `@f` global). Desen değişkenleri yuvalara yazılır, or-desenleri aynı yuvaları paylaşır.
`let rec` sağ tarafı fonksiyon olmak zorundadır (aksi halde "Derleme hatası"). `-k` bayrağı çekirdeği gösterir.
Bu katman bayt kodu/yerel kod üretimi için hedef temsildir.

## Modül sistemi — nasıl çalışıyor, sınırları
Modüller yürütme sırasında yoktur: `modules.ml` her tanımı mutlak ada (`Shape.Util.double`) çevirir, `open`, `include` ve takma adları
isim çözümü sırasında uygular. Functor uygulaması, gövdeyi parametre yerine argüman modülle yeni bir adın altında yeniden
açar (üretken functor). İmzalı modül (`module M : S = ...`) **mühürlenir**: gövde gizli `M%impl` altına açılır; dışarıya
yalnızca imzadakiler çıkar:
- `type t` (soyut) dışarıda yeni, opak bir tiptir: gerçekleştirme (`type t = int list`) tip denetiminde de görünmez, iki farklı modülün `t`'si birbirine karışmaz.
- `val f : T` için `M.f`, imza tipiyle bağlanır; imzadaki tip değişkenleri katıdır — modül imzadan *daha özel* bir tip veriyorsa (`id : int -> int` ama imza `'a -> 'a`) hata verir.
- `S with type t = ...` desteklenir (soyut tipi somutlaştırır); `include` hem modülde hem imzada çalışır.
Bilinen sınırlar:
- Functor gövdesi **uygulandığında** tip denetiminden geçer, tanımlandığında değil.
- Functor argümanı bir modül yolu ya da satır içi modül ifadesi olabilir: `F(M)`, `F(struct type t = int let compare = ... end)`,
  `F((struct ... end : S))`. Satır içi argüman `Uygulama%argN` adı altında önce elabore edilir, parametre imzasına karşı denetlenir.
- **Birinci sınıf modüller** (yalnızca elaborasyonda, tip denetleyici/VM'e yeni düğüm yok; tip denetleyicide yalnızca aşağıdaki kaçış denetimi ve çok biçimli `val` genelleştirmesi var):
  `(module M : S)` paketler, `(module S)` paket tipidir, `let module X = (val e : S) in ...` açar; üst düzeyde `module X = (val e : S)` yalnızca imzada soyut tip yoksa çalışır.
  Paket, imzanın `val`larını tutan tek yapıcılı bir GADT'dir (`%Pkg.S`); soyut tipler **varoluşsal** olur ve her açılışta yeni bir
  katı tip (`varoluşsal#N`) alır, yani iki paketin `t`'si karışmaz.
  - `with type`: `(module S with type t = int)` hem paket tipinde hem paketlemede (`(module M : S with type t = int)`) hem açmada (`(val e : S with type ...)`) çalışır;
    `with type 'a t = 'a list` ve `and type` de olur. Kısıtlı/kısıtsız paket tipleri **farklı** tiplerdir; kısıtlanan tip somut kalır (soyut değil), bu yüzden
    üst düzeyde `module X = (val e : S with type t = int)` de açılabilir. Paketlenen modülün tipi kısıta uymuyorsa paketleme konumunda net bir tip hatası verilir.
  - Çok biçimli `val`: `val map : ('a -> 'b) -> 'a list -> 'b list` imzada olabilir. Paketleme sırasında modülün `val`ının imzadan *daha özel* olmadığı denetlenir;
    açıldığında paket yapıcısındaki bu değişkenler `poli#N` katı tipleri olur ve desen değişkenlerinde şemaya genelleştirilir (her kullanımda yeniden örneklenir).
    Üst düzey `module X = (val ...)` için de şemalı kalır (paketten değer çıkarma saf izdüşüm sayılır).
  - Parametreli **takma ad** tipleri (`type 'a t = 'a list`, `with type 'a t = ...`) olur. Parametreli **soyut** tip (`type 'a t`) `%app` kodlamasıyla desteklenir (aşağıya bakın).
  - İmzasız `(val e)`: paket tipi yalnızca *yazımdan* çıkarılır (tip denetimi elaborasyondan sonra gelir): `e` bir `(module M : S)`, bir `(e : (module S))` ya da paket tipi yazılmış
    bir değişken (`fun (m : (module S)) ->`, `let m = (module M : S) in`, `let p : (module S) = ...` üst düzeyi) ise. Gölgelenen değişkenin tipi artık bilinmez; bilinmiyorsa
    "paket tipi bilinmiyor; `(val e : S)` yazın" hatası verilir (örn. `match` kolundan gelen değişken, işlev sonucu).
  - Paket deseni: `fun (module M : S) -> ...`, `let f (module M : S) n = ...`, `let (module M : S) = e in ...` (çok parametreli de olur; `with type` de yazılabilir).
    Ayrıştırıcı bunları `fun $m -> let module M = (val $m : S) in ...` olarak açar; `match`/demet içi gibi başka desen konumlarında "yalnızca parametre ya da let deseni" hatası verir.
  - Yerel modül takma adı: `let module X = M in ...` (`M` bir modül yolu, `M.N` de olabilir; kapsamı `in` gövdesidir). Functor uygulaması/`struct` burada yok.
  - Aynı adlı imzalar karışmaz: paket tipi önbelleği imza *bildirimine* (sıra numarası) ve çözümlenmiş `with type` kısıtlarına göre anahtarlanır; ikinci bir farklı `S`
    `(module S%N)` adıyla ayrı bir tip olur.
  - **Kaçış denetimi:** açılan bir varoluşsal tip (paketin soyut tipi, genel GADT varoluşsalları da) açıldığı kapsamın (kol, işlev, `let` gövdesi) sonuç tipinde ya da
    çevredeki değişkenlerin tipinde geçerse "Varoluşsal tip ... açıldığı kapsamdan kaçıyor" hatası verilir. Bilinen sınır: üst düzey desen bağlamasında
    (`let (Any (x, _)) = ...`) denetlenmez.
  - **İstisnalar:** imzada `exception E of int` / `exception Z` olabilir. İstisna kimliği (üretken) paketlenen modülde kalır; pakete her istisna için bir
    yapıcı-işlev (`E%mk : int -> exn`, argümansızsa `E%mk0 : exn`) ve eşleştirici (`E%mt : exn -> int %opt`) çifti konur (`%opt`/`%Some`/`%None`, `%unit`/`%U` kullanıcıca
    yazılamayan, gölgelenemeyen `option`/`unit` benzerleridir). Açılan modülde `X.E 3` ifade olarak `E%mk` değişkenine çevrilir.
    **Desen olarak** `try ... with`, `match` ve `function` kollarında *her yerde* olabilir: `match ev with X.E n -> ... | _ -> ...` (exn tipli değer üzerinde),
    iç içe (`Some (X.E n)`, `(X.E a, Y.E b)`, `X.P (n, _) as e`), `|` içinde (`X.E _ | Y.E _`, `Failure s | X.E _ as ...`) ve `when` korumalarıyla.
    Açılım: kol desenindeki her paket istisnası taze bir değişkenle (`%exN`) değiştirilir; kolun koruması `match E%mt %exN with %Some alt_desen -> <kullanıcı koruması> | _ -> false`,
    gövdesi `match E%mt %exN with %Some alt_desen -> <gövde> | _ -> <hiç çalışmaz>` olur (iç içe paket istisnaları iç içe `match`lerle). Koruma başarısızsa sonraki kola düşülür; alt desen
    bağlamaları korumada ve gövdede görünür. Paket istisnası içeren `|` desenleri alternatiflerine açılır (her biri ayrı kol, gövde kopyalanır; sıra korunur, bu yüzden çok sayıda
    iç içe `|` kol sayısını çarpar). `try` kolunda eşleşmeyen istisna yeniden fırlatılır; `match`te joker yoksa olağan kapsamlılık uyarısı (paket kolları korumalı sayılır) ve `Match_failure` olur.
    `fun`/`let` *ifadelerinde* de olur (`fun (X.E n) -> ...`, `let (X.E n) = e in ...`): tek kollu `match`e açılır (`fun %fa -> match %fa with ...`), eşleşmezse `Match_failure` ve olağan kapsamlılık uyarısı (`tests/firstclass_exn_fun.ata`);
    yalnızca üst düzey `let` deseninde olamaz ("üst düzey `let` deseninde olamaz" hatası);
    argüman sayısı uyuşmazsa net hata verilir. Aynı paketin iki açılışı aynı kimliği paylaşır; farklı modüllerin aynı adlı istisnaları karışmaz. Üst düzey `module X = (val ...)` ile de olur.
    **Yük tipi denetimi:** yükü soyut tip içeren (ya da parametreli soyut tipli pakette) istisnalarda, paketlenirken modülün istisnasının yükü, imzadaki yük tipinin modülün kendi
    tipleriyle yazılmışına eşit olmalıdır (`exception Wrong of t` için `M.Wrong : M.t -> exn`); mühürlü modülde (`M : S`) istisna yükü gerçekleştirme tipiyle sızdığından denetim gerçekleştirme
    tipine karşı yapılır. Yanlış yük tipi paketleme konumunda tip hatası verir. Değerlerin kendisi tipe `Obj.magic` ile sokulur (`%magic`; soyut tip varoluşsal olduğundan), denetim bu yüzden ayrı yapılır.
    **Gölgeleme:** üretilen kod `Some`/`None`/`option`/`unit`/`raise` adlarını kullanmaz (yukarıdaki `%` adları ve sonsuz-döngü ifadesi); `Obj.magic` ilk (prelude) programda `%magic`e bağlanır.
    Kullanıcı `Some`/`None`/`option`/`unit`/`raise`/`Obj`u gölgelese de paketler bozulmaz (`tests/firstclass_shadow.ata`). Yerleşik `exn` tip adı gölgelense de (`type exn = int`)
    paketli istisnalar çalışır: üretilen kod kullanıcıca yazılamayan `%exn` tip adını kullanır, tip denetleyici bunu doğrudan yerleşik `exn`e çözer (`tests/firstclass_shadow_exn.ata`).
  - **Alt modüller:** imzada `module Sub : sig ... end` ya da `module Sub : S2` (iç içe de) olabilir. Alt modülün `val`ları, istisnaları, soyut ve takma ad tipleri düzleştirilerek paketin
    parçası olur (`Sub.f`), açılışta `X.Sub.f` / `X.Sub.Inner.g` ile erişilir; alt modüldeki soyut tipler varoluşsaldır (iki paketin `Sub.t`'si karışmaz) ve alt modülün yalın `t` adı yalnızca
    kendi kapsamında geçerlidir. Paketlenen modülde alt modül yoksa ya da `val` tipi uymuyorsa paketleme konumunda hata verilir. Alt modülde soyut tip varsa üst düzey `module X = (val ...)` açılamaz
    (`let module` ile açılır). `with type Sub.t = ...` (iç içe de: `with type Sub.Deep.d = ...`, `and type` ile karışık) paket tipinde, paketlemede ve açmada çalışır:
    kısıt alt modülün imzasına uygulanır ve alt modül `%wN` adlı yeni bir modül tipine bağlanır (tanım ortamı korunur); kısıtlanan `Sub.t` somut kalır (üst düzey `module X = (val ...)` açılabilir),
    adlandırılmış alt imzalar (`module Sub : SUB`) ve kullanım yerinde tanımlı tipler olur; imzada `Sub` ya da soyut `t` yoksa net hata verilir. Sınır: alt modül imzasında functor yok.
  Kalan sınırlar: soyut parametreli tip yalnızca yukarıdaki `%app` biçimiyle; paketlenen modül bir yol olmalıdır;
  `X.t` yalnızca takma ad tipleri için kullanılabilir; modül tipleri `N.S` gibi yolla adreslenemez.
- `-v` çıktısında soyut tipli değerler gerçek değerleriyle (`= []`) yazılır; çalışma zamanında tip bilgisi yoktur.

## Var olanlar
- Tip çıkarımı, let-polimorfizmi, parametrik/özyinelemeli veri tipleri, tip takma adları
- Pattern matching: iç içe, or-desenleri (`A | B`), `when` korumaları, liste/tuple desenleri
- Kapsamlılık uyarıları (eksik durum örneğiyle) ve gereksiz kol uyarıları
- İstisnalar: `exception E of t`, `raise`, `try ... with` (desenli, `when` korumalı); `Failure`, `Not_found`, `Invalid_argument`, `Division_by_zero` hazır; `failwith`/bölme hataları da yakalanabilir
- Kayıtlar: `type p = { x : int; mutable y : int }` (parametrik de olur), `{ x = 1; y = 2 }`, `p.x`, `{ p with y = 3 }`, `p.y <- 5`, desenlerde `{ x; y = 0; _ }`, alan kısaltması (`{ x; y }`)
- Modüller: `module M = struct ... end` (iç içe), `open M`, `let open M in e`, takma ad (`module L = List`),
  modül tipleri (`module type S = sig val ... type t exception E end`) ve imza kısıtlaması (`module M : S = ...`),
  functor'lar (`module F (X : S) = struct ... end`, `module N = F(M)`). `List` ve `Option` artık gerçek modüllerdir.
- `char` (Unicode kod noktası): `'a'`, `'\n'`, `'ğ'`, desenlerde de; `Char.code`, `Char.chr`, `Char.to_string`, `String.get`, `String.make`, `print_char`
- `char` aralık desenleri: `'a'..'z'`
- Float üstel gösterim: `1e3`, `2.5E-4`
- `let rec ... and ...` ve düz `let a = e1 and b = e2` (paralel: sağ yanlar önce hesaplanır), closure'lar, currying, `ref`, `;` dizilimi, `|>`, `@`
- Döngüler: `while c do e done`, `for i = a to b do e done` (`downto` da); ayrıştırıcıda kuyruk özyinelemeli `let rec %loop`a açılır (yığın büyümez, yeni AST düğümü yok). `incr`/`decr`. Önek `!` uygulamadan ve `.`dan sıkı bağlanır (`f !x`, `!r.a` = `(!r).a`).
- Standart kütüphane (prelude, Atac ile yazılmış; `String`/`Char` yerleşik modüllerinin üzerine eklenir, bkz. `prim_mods`): 
  `List` (`rev_append rev_map find find_opt find_map assoc_opt mem_assoc remove_assoc combine split partition iteri map2 iter2 fold_left2 concat_map flatten nth_opt filteri sort_uniq stable_sort`),
  `Option` (`get bind is_none iter fold to_list join`), `Result` (`map bind is_ok is_error get_ok value`), `String` (`split_on_char trim uppercase_ascii lowercase_ascii capitalize_ascii index index_opt rindex_opt contains starts_with ends_with map mapi init iter fold_left exists for_all is_empty equal compare`;
  `starts_with`/`ends_with` OCaml'ın etiketli argümanları yerine konumsal: önek/sonek önce), `Char` (`lowercase_ascii uppercase_ascii escaped equal compare`), `Float`, `Int`;
  üst düzey `string_of_bool bool_of_string int_of_string_opt float_of_string_opt float truncate abs_float infinity nan lnot max_int min_int read_line` (`End_of_file` istisnası).
- Yeni yerleşikler: `floor ceil sin cos tan atan atan2 exp log **` (float, `**` sağa birleşir ve `*`dan sıkıdır), `land lor lxor` (`*` düzeyi), `lsl lsr asr` (`**` düzeyi); kayma sayısı 0..62 dışındaysa `lsl`/`lsr` 0, `asr` işaret verir
  (her gerçeklemede aynı); `input_line_raw` (`read_line`ın dayanağı).
- **Dizi, Hashtbl, Buffer:** `'a array` yerleşik tiptir; sözdizimi `a.(i)`, `a.(i) <- v`, `[| e1; e2 |]`, `[||]` (ayrıştırıcıda `Array.get`/`Array.set`/`Array.of_list`e açılır). Yerleşikler `Array.make/length/get/set`
  (sınır dışı: `Invalid_argument "index out of bounds"`); gerisi (`init make_matrix of_list to_list sub copy append concat fill blit iter iteri map mapi fold_left fold_right exists for_all mem sort stable_sort`) prelude'dadır.
  Çalışma zamanında dizi, yerinde değiştirilebilen bir nesnedir (C'de `K_TUPLE` aux = 1; boş dizi tek bir statik nesne), karşılaştırma önce uzunluğa bakar.
  `Hashtbl` (`create add replace find find_opt find_all mem remove length iter fold clear reset copy`; `Hashtbl.hash` yerleşik yapısal özet, en çok 64 düğüm) kova dizisiyle prelude'da yazılmıştır, yineleme sırası belirsizdir.
  `Buffer` (`create add_string add_char contents length clear reset add_buffer sub`) ters dizgi listesidir. Bootstrap'taki Atac VM'i dizileri `VArr of vv array` ile tutar.
- `assert e` (`Assert_failure "(satır L, sütun C)"` fırlatır), `lazy e` / `Lazy.force` (`Lazy.from_fun from_val is_val map`, `'a lazy_t`; ayrıştırıcıda `Lazy.from_fun (fun _ -> e)`e açılır),
  `Map.Make(Ord)` ve `Set.Make(Ord)` (AVL ağacı; `module type OrderedType`; `Int`/`String`/`Char` modüllerinde `type t` ve `compare` vardır). Modül içinde tanımlı functor'lar (`Map.Make`) mutlak adla da kaydedilir.
- **`Printf`:** `Printf.sprintf`/`Printf.printf` (ve `open Printf` ile `sprintf`/`printf`) yalnızca *sabit* biçim dizgisiyle uygulanabilir; modül elaborasyonunda tip denetiminden önce
  `fun %pf1 %pf2 -> ...` lambdasına açılır, argüman tiplerini Hindley-Milner çıkarır (`Printf.sprintf "%d %s" 1 "a"`, kısmi uygulama ve `List.iter (Printf.printf "%d\n")` çalışır).
  Desteklenen dönüşümler: `%d %i %u %x %X %o` (bayrak/genişlik/duyarlık: `%-5d %05d %+d %#x`), `%f %e %E %g %G` (`%8.3f`), `%s %c %b` (genişlik ve `-`), `%%`, `%!` (etkisiz); `%x`/`%o`/`%u` negatiflerde 63 bitlik desen basar (OCaml gibi).
  Sayı biçimleme `Printf.format_int`/`format_float` yerleşiklerine (C `snprintf`) iner. Sabit olmayan biçim dizgisi, `%S %a %t %*d` ve `Printf.fprintf/bprintf` yoktur; `Printf.eprintf` stderr'e yazar.
- **Sayı sabitleri:** `0xFF`, `0b1010`, `0o17`, `1_000_000`. **Sistem:** `prerr_string`/`prerr_endline` (stderr), `Sys.time`, `Sys.getenv`/`Sys.getenv_opt`, `Random.init/self_init/int/float/bool` (belirleyici doğrusal eşlenik üreteç; OCaml'ın dizisiyle aynı değildir).
- **Dizgi hızı:** ASCII dizgilerde karakter indeksi bayt indeksine eşittir; C çalışma zamanı bunu dizgi başlığında önbellekler (`str_is_ascii`), OCaml gerçeklemesi tek girişli önbellek kullanır. `String.get/length/sub` ASCII dizgide O(1) olur (2 milyon karakterlik dizgide dolaşım 18 dk → 0,4 sn); ASCII olmayan dizgide önceki gibi O(n).
- **Standart kütüphane genişlemesi (prelude, yerleşik gerektirmez):** `Seq` (`empty return cons append map mapi filter filter_map flat_map fold_left iter iteri length exists for_all find_opt unfold init repeat forever iterate take drop take_while drop_while zip map2 scan equal compare`; `Seq.Nil`/`Seq.Cons`), `Queue`, `Stack` (`Queue.Empty`/`Stack.Empty`), `Fun` (`id const flip negate compose`), `Either`, `@@` işleci (`@` düzeyinde, sağa birleşir);
  `List` (`is_empty compare_lengths compare_length_with equal compare rev_map2 fold_left_map fold_right2 for_all2 exists2 find_index find_mapi find_all partition_map take drop take_while drop_while fast_sort to_seq of_seq`), `Array` (`map2 iter2 for_all2 exists2 find_opt find_index find_map find_mapi split combine fold_left_map to_seq of_seq fast_sort equal compare`),
  `String` (`fold_right to_seq of_seq index_from(_opt) rindex rindex_from(_opt) contains_from rcontains_from cat`), `Option`/`Result` (`equal compare to_result to_seq ok error map_error join iter fold to_option …`), `Hashtbl` (`to_seq to_seq_keys to_seq_values add_seq replace_seq of_seq filter_map_inplace`), `Buffer` (`add_substring nth truncate to_seq add_seq`), `Int`/`Float` (aritmetik sarmalayıcılar, `Float.is_nan is_integer min max pi …`). Etiketli argüman gerektirenler (`Fun.protect ~finally`) yoktur.
- **`Bytes`** (prelude, `int array` üstünde; yeni yerleşik gerekmez): bayt indeksli, değiştirilebilir bayt dizisi. `create make init empty length get set unsafe_get/set get/set_uint8 get/set_int8 get/set_uint16_le/be get/set_int16_le/be`, `of_string`/`to_string` (UTF-8 kodlar/çözer, geçersiz diziler U+FFFD olur),
  `sub sub_string copy fill blit blit_string extend cat concat iter iteri map mapi fold_left fold_right for_all exists index(_opt) rindex(_opt) index_from(_opt) contains trim uppercase/lowercase/capitalize/uncapitalize_ascii equal compare starts_with ends_with to_seq to_seqi of_seq`; `Buffer.add_bytes/add_subbytes/to_bytes`.
  `char` kod noktası olduğundan `Bytes.get` 0..255 kodlu karakter verir, `Bytes.set` 255'ten büyük kodu `Invalid_argument` ile reddeder. Bellek bayt başına bir dizi yuvasıdır (8 bayt), dönüşümler O(n)'dir; `String.to_bytes/of_bytes`, `escaped`, 32/64 bit okuma-yazma yoktur.
- **`Printf` genişlemesi** (aynı sabit-biçim açılımı; çıktı gerçek OCaml 5.5 ile karşılaştırılmıştır: `tests/printf_full`): yeni dönüşümler `%S %C %B %F %a %t`, yıldızlı genişlik/duyarlık (`%*d %-*d %.*f %*.*f %*s`; negatif `*` genişlik sola yaslar), `%ld %Ld %lx %Lx %lX %Lu %Lo %li` ve bayrak/genişlik/duyarlık (`%05ld %+Ld %#Lx %.4Ld`), `%@`, `%,`.
  Yeni işlevler (hepsi yalnızca sabit biçim dizgisiyle): `Printf.fprintf oc`, `bprintf buf`, `ifprintf oc`, `ksprintf k`, `kprintf k`, `kfprintf k oc`, `kbprintf k buf`. `%a`/`%t` yazıcı tipi OCaml'daki gibi hedefe bağlıdır (`sprintf`/`ksprintf`: `unit -> 'a -> string`, `printf`/`fprintf`/`kfprintf`: `out_channel -> 'a -> unit`, `bprintf`/`kbprintf`: `Buffer.t -> 'a -> unit`).
  Çıktı kanalları: `out_channel`, `stdout`, `stderr`, `output_string output_char output_bytes output_substring output flush flush_all open_out open_out_bin close_out close_out_noerr set_binary_mode_out print_bytes prerr_bytes`; `open_out` kanalları bellekte toplanır, `flush`/`close_out`'ta dosyaya yazılır (kapatılmayan kanal çıkışta yazılmaz), kapalı kanala yazmak `Sys_error "Bad file descriptor"` fırlatır. `String.escaped` (UTF-8 baytları `\ddd`), `Char.escaped` `\b`.
  Girdi kanalları: `in_channel`, `stdin`, `open_in open_in_bin close_in input_char input_line input_byte input really_input really_input_string in_channel_length pos_in seek_in read_int read_float` (+ `_opt`) ve `In_channel` modülü (`with_open_text input_all input_line input_lines fold_lines` …; dosya sonunda `option` döner). `open_in` dosyayı baştan okur, konumlar karakter indeksidir; `stdin` satır satır, istek üzerine okunur.
  Scanf: `Scanf.sscanf s fmt k`, `Scanf.scanf fmt k`, `Scanf.bscanf ic fmt k` (+ `Scanning.from_string/from_channel`), `Scan_failure`; Printf gibi yalnızca sabit biçim dizgisiyle ve derleme sırasında açılır. Dönüşümler: `%d %i %u %x %X %o` (+ `%ld %Ld`), `%f %F %e %g`, `%s` (+ `%s@c` sonlandırıcı), `%c %b %B %S %C`, `%[a-z]`/`%[^,]`, `%n`, `%!`, `%%`, `%_d` (değeri at), genişlik (`%3d`); biçimdeki boşluk, boşlukları atlar. Davranış (boşluk atlamama, `%u`/`%x` işaretsizliği, hata türleri) gerçek OCaml 5.5 ile karşılaştırılarak sınanmıştır. Yok: `%h`, `%{ %}`, `%(`, `sscanf_opt`, `format_from_string`.
  Filename ve dosya sistemi: `Filename` (`basename dirname concat extension remove_extension chop_extension check_suffix chop_suffix is_relative is_implicit quote temp_file temp_dir`), `Sys` (`file_exists is_directory is_regular_file remove rename mkdir rmdir readdir getcwd argv os_type word_size …`) ve en küçük `Unix` (`time gettimeofday sleep sleepf system getcwd getenv`); biçimler gerçek OCaml 5.5 ile karşılaştırılmıştır. Dosya sistemi işlemleri kabuk komutlarıyla yapılır (yeni C ilkeli yok), bu yüzden hızlı değildir; `Unix.gettimeofday` için `perl` gerekir (yoksa saniye çözünürlüğü). `Sys.chdir`, `getpid`, `Unix.stat`, soketler yok.
  Format: OCaml 5.5 `Format` çekirdeğinin (kuyruk, tarama/biçim yığınları, kutu türleri hbox/vbox/hvbox/hovbox/box) sadık bir uyarlaması; çıktı, gerçek OCaml ile karşılaştırılarak sınanmıştır. `Format.printf/eprintf/fprintf/sprintf/asprintf/ksprintf/kasprintf/kfprintf` sabit biçim dizgisiyle derleme sırasında açılır; `@[<hov 2>`, `@]`, `@ `, `@,`, `@;<n o>`, `@.`, `@\n`, `@?`, `@@`, `@%`, `%a`, `%t` desteklenir (`@{ @}` etiketleri yok sayılır). `pp_open_*`, `pp_print_*`, `std_formatter`, `err_formatter`, `str_formatter`, `formatter_of_buffer/out_channel`, `set_margin`. Etiketli argüman olmadığından `pp_print_list` varsayılan ayraçlıdır; ayraç için `pp_print_list_sep sep pp ppf l`. Yok: tablolama kutuları, etiketler, `set_max_boxes`; çıkışta (at_exit yok) açık kutu/çözülmemiş mola içeren kuyruk yazılmaz, `@.`/`print_newline`/`pp_print_flush` kullanın.
  Etiketli ve isteğe bağlı argümanlar: `let f ~x ?(y = 1) z = …`, `f ~x:3 ~y:2 4`, `f ~x` (adla geçirme), `?y:(Some 2)`; etiketler komütatiftir, atlanan `?y` `None`/varsayılan olur. Etiketler **tip denetleyicisinde** çözülür: etiketli parametre ok tipine yazılır (`val f : x:int -> ?y:int -> int -> int`), etiketli tip ek açıklamaları (`(f : x:int -> y:int -> int)`, `val f : a:int -> int` imzaları, kayıt alanları) tipe yansır ve etiketli işlevler değer olarak geçirilebilir (kapanışlar, listeden gelen işlevler, kayıt alanları, bir işlevin döndürdüğü işlev, `fun f -> f ~x:1 2` gibi tipi bilinmeyen başlar). Uygulama OCaml'daki kurala göre çözülür: işlev tipi biliniyorsa etiketler komütatiftir, atlanan `?x` sonraki bir konumsal argüman varsa `None`/varsayılan olur, atlanan etiketli ya da konumsal parametreler kısmi uygulama verir (`f3 ~y:2` ya da `f3 7` → kalan etiketlerle işlev), tüm argümanlar etiketsizse ve sayıları işlevin zorunlu parametre sayısına eşitse etiketler atlanabilir (`f 1 2`); işlev tipi henüz bilinmiyorsa (tip değişkeni) etiketler yazılış sırasıyla bir ok zinciri kurar (OCaml gibi, sıra uyuşmazlığı tip hatasıdır; `let rec` gövdesinde ise tanımın etiket sırası ön tip olarak bilinir). Çevrim çalışma zamanında konumsal sıraya tip denetiminden sonra yapılır (AST'de `LFun`/`LApp` düğümleri; çözülmüş uygulama hücreye yazılır). Sınırlama: tanımı adıyla görünmeyen bir işlev değerine (`let h = ops.scale in h 4`) etiket içermeyen ama isteğe bağlı parametreyi atlayan bir uygulama yapılamaz (`?x` atlanan çağrı için başın adı etiketli bir tanıma/ek açıklamaya bağlı olmalı ya da başı değişken olmayan bir ifade olmalı: `r.f 4`); bu durumda açık bir tip hatası verilir. `?x:t` tip ek açıklaması `?x:t -> r` olarak işlenir (parametre tipi `t option`). Gerçek OCaml 5.5 çıktısıyla karşılaştırılmıştır. İmzalar modül yoluyla da kaydedilir (`Mod.f ~x:…` ve modül içinden `f ~x:…`); böylece stdlib'de OCaml'daki etiketler çalışır: `Fun.protect ~finally`, `Option.value o ~default`, `Option.fold ~none ~some`, `Result.value/fold`, `Either.fold ~left ~right`, `Format.pp_print_list/array/seq ?pp_sep`, `Format.pp_print_option ?none` (konumsal çağrılar da geçerlidir).
  Etiket imzaları tip ek açıklamalarından da alınır: `(f : x:int -> ?y:int -> int)` parametresi, `let g : a:int -> int = …` ek açıklaması ve `.mli`/`sig` içindeki `val f : by:int -> t -> t`; böylece parametre olarak gelen ya da imzayla gizlenmiş etiketli işlevler de `f ~x:1 …` ile çağrılabilir (etiket sırası ek açıklamadakiyle aynı olmalıdır, OCaml'da olduğu gibi). Çok dosyalı birleştirmede `.mli` artık `module Ad : sig … end = struct … end` olarak satır içi eklenir.
  Polimorfik varyantlar (satır polimorfizmiyle gerçek tip denetimi): `` `A``, `` `B 3``, `` `C (1, 2)``, desenlerde `` | `A x -> …``, `(`A | `B) as x`, tip ek açıklamalarında `[ `A | `B of int ]` (tam), `[> `A ]` (alt sınır, açık), `[< `A | `B > `A ]` (üst sınır, isteğe bağlı alt sınır), `[ t | `C ]` (kapalı bir varyant tipinin kalıtımı), `type t = [ … ]` kısaltmaları (özyinelemelisi dahil: `type tree = [ `Leaf | `Node of tree * int * tree ]`) ve `(e :> t)` / `(e : t1 :> t2)` zorlaması (varyant için). **Tip gösterimi**: varyant tipi bir satırdır (Rémy tarzı; `TyCon "%pv"` altında etiket alanları + kuyruk); her etiketin ayrı bir yük tipi ve bir varlık (kesin var / belki / yok) göstergesi vardır, kuyruk açık (satır değişkeni) ya da kapalıdır. Birleştirme etiket kümelerini birleştirir (açık kuyruk büyür), kapalı bir yanda olmayan kesin etiket tip hatasıdır, aynı etiketin farklı yükü hata verir. **Çıkarım**: `` `A`` ifadesi `[> `A ]`, bir desen sütunu joker içermiyorsa kapatılır (`function `A -> 1 | `B -> 2` : `[< `A | `B ] -> int`), joker varsa açık kalır (`function `A -> 1 | _ -> 0` : `[> `A ] -> int`); iç içe sütunlar (demet, yapıcı/etiket yükü, kayıt) da kapatılır. **Kapsamlılık**: kapalı bir tipte işlenmeyen etiket bir *tip hatasıdır* (`Bu eşleştirme kapsamlı değil: `B etiketi işlenmiyor`), tipte olmayan etiket deseni de; eski "son kol ekleme" hilesi kalktı. Tipler OCaml gibi yazdırılır (etiketler ada göre sıralı, `([> `A | `B ] as 'a) -> 'a`, zayıf `_[> `A ]`). **Çalışma zamanı**: etiket = yük taşıyan (etiketsiz olan `unit` taşır) bir yapıcıdır; etiket numarası programda ilk kullanıldığı sırayla küresel bir sayaçtan verilir (modüller/REPL girdileri arasında tutarlı), bu yüzden `compare` etiketleri OCaml'ın özet değerine göre değil bu sırayla karşılaştırır; yazdırmada etiket `PV_A` görünür. **Sınırlar**: `#t` desenleri, `[> `A ] as 'a` ek açıklama takma adları, tip denetleyicisinde döngüsel (adsız) özyinelemeli varyant tipleri (`let rec f = function `A y -> f y | …`: yalnızca `type t = [ … ]` ile adlandırılmış özyineleme çalışır), `type t = [> … ]` (OCaml da reddeder; burada her kullanımda taze bir satır değişkeni olur), etiketsiz `` `A`` ile `` `A ()`` ayrımı (ikisi de yükü `unit`; `[ `A of unit ]` ile `[ `A ]` aynıdır), `as` desenlerinde yalnızca saf etiket or-desenleri daraltılır, korumalı (`when`) kollar kapsamlılığa sayılmaz (kapsamlılık hatası yerine tip denetimi tüm kolların etiketlerini kapalı sayar). Gerçek OCaml 5.5 çıktısıyla karşılaştırılmıştır (tests/polyvar*.ata).
  Nesneler (hafif sürüm): `class ad parametreler = object (self) val mutable x = … method m p = … initializer … inherit üst args end`, `new ad args`, `o#m args`, anonim `object … end`, `x <- e` (örnek değişkeni ataması). Sınıf = `new_ad` adlı bir işleve açılır; nesne = yöntem adı → kapanış tablosu (`Object` modülü). Kalıtım üst sınıfın öğelerini metin olarak satır içine alır (yeniden tanımlanan yöntem üsttekini örter). **Yapısal nesne tipleri yoktur**: yöntem sonuçları `'a` tipindedir (tip hataları çalışma zamanında), `< m : t >`/`#sınıf` tip ek açıklamaları yok sayılır, `:>` ve `super#m`, sınıf tipleri, `{< >}`, `Oo.copy`, sanal/özel yöntem denetimi yoktur; yöntem çağrısında argümansız `o#m`, bilinen sıfır parametreli yöntemler için birim uygular. Gerçek OCaml 5.5 çıktısıyla karşılaştırılmıştır.
  Çok dosyalı programlar ve `.mli`: kaynakta `Ad.x`, `open Ad` ya da `include Ad` biçiminde, prelude'de ve kaynakta tanımlı olmayan bir modül adı geçerse, ana dosyanın yanında `ad.ata` aranır; bulunursa (varsa `ad.mli` imzasıyla: `module type Sig_of_Ad = sig <mli> end module Ad : Sig_of_Ad = struct <ad.ata> end`) kaynağın başına, satır sayısı değişmeden tek satır olarak eklenir; bağımlılıklar önce gelir. İmzada olmayan değerler dışarıdan görünmez. Bu bir **metin birleştirmesidir**: ayrı derleme/önbellek yoktur (her çalıştırmada bağımlılıklar yeniden çözülür), kitaplık dosyalarındaki hatalar 1. satırda raporlanır, döngüsel bağımlılık desteklenmez. `atac`, `--emit-c` ve `--build` aynı çözümlemeyi kullanır.
  Etkiler (Effect, deep, tek atımlık): tip güvenli bir API — `let ask : (unit, int) Effect.eff = Effect.create ()`, `Effect.perform ask ()`, `Effect.match_with body retc exnc [Effect.on ask (fun () k -> Effect.continue k 21)]`, `Effect.try_with`, `Effect.continue/discontinue`; kapsanmayan etkiler dıştaki işleyiciye yönlenir. OCaml'ın `type _ Effect.t += …` (GADT) yazımı yoktur. Gerçek OCaml 5.5 çıktısıyla karşılaştırılmıştır. Çalışır: OCaml VM/yorumlayıcı, Atac VM'i, yerel `atac` ve `--build` ile C'ye derlenen programlar (her lif kendi değer/çerçeve yığınında çalışır, GC tüm lifleri tarar; lif yığını 8 MB değer + 6 MB çerçeve ile sınırlıdır, lifin içinde doğrudan C çağrıları kapalıdır). Etki ilkelleri `Effect.run_raw/perform_raw/continue_raw`.
  İş parçacıkları ve alanlar: `Thread` (`create join yield self id exit delay`), `Mutex` (`lock unlock try_lock protect`), `Condition` (`wait signal broadcast`), `Semaphore.Counting/Binary`, `Atomic` (`make get set exchange compare_and_set fetch_and_add incr decr`), `Domain` (`spawn join cpu_relax recommended_domain_count`). `Thread` her zaman **yeşil iş parçacığıdır** (işbirlikçi, Effect üzerinde: evre engellenince/`yield` edince hazır evreler çalışır; yeni evre ana evre engellenene ya da `Thread.yield` edene kadar başlamaz). `Domain` ise motora göre değişir:
  - **Yerel kod** (`atac --build`, `--emit-c`; `Domain.spawn` kullanan programlar): her alan ayrı bir OS iş parçacığıdır (pthread) ve **gerçekten paralel** çalışır; `Domain.join` sonucu ya da alanın istisnasını döndürür; `Atomic` işlemleri C `__atomic` (seq_cst) ile gerçekten atomiktir (`compare_and_set` fiziksel/sözcük eşitliğidir, OCaml gibi); `Mutex`/`Condition`/`Semaphore` alanlar arasında çalışır (bu modda atomik karşılaştır-ve-yaz ile **dönen/yoklayan** kilit ve sayaçlı koşul: bekleyen alan güvenli noktalara ulaşmayı sürdürür, kilitlenme olmaz; `Condition.signal` bekleyenlerin hepsini uyandırabilir, sahte uyanmaya izin verilir; adil sıra yoktur). Her alanın kendi yeşil iş parçacığı çizelgesi vardır (`Thread` API'si alan içinde aynen çalışır; evreler alan değiştirmez). Çalışma zamanı GC'si çok alanlıdır: **durdur-dünya** kopyalayan GC (aşağıya bakın). Paylaşılan değişebilir veri (ref/dizi/kayıt/Hashtbl) üzerindeki yarışlar kullanıcının sorumluluğudur (OCaml 5 gibi); `Atomic`, `Mutex`, `Condition` ve `Domain.join` senkronizasyon sağlar. `Domain.recommended_domain_count ()` çevrimiçi CPU sayısıdır (en çok 64). En çok 64 alan (ana alan dahil); alan yığını 128 MB değer + 100 MB çerçeve (ana alan 1 GB + 800 MB).
  - **OCaml VM/yorumlayıcı ve Atac VM'i** (`atac dosya.ata`, `main.exe --vm/--interp`): alan yoktur; `Domain.spawn` yeşil iş parçacığına düşer (aynı program aynı çıktıyı verir; **paralellik yok**: tüm evreler tek CPU'da sırayla çalışır, `recommended_domain_count () = 1`). Aynı `.ata` dosyası iki yürütmede de aynı çıktıyı verir; yalnızca zamanlama (ve veri yarışı olan programların sonucu) değişebilir.
  - Yerel kodda çok alanlı mod yalnızca programda `Domain.spawn` varsa açılır (üretilen C'nin başında `#define ATAC_MT 1`; derleme `-pthread` ister): `D` (alan göstergesi) bu modda iş parçacığına bağlıdır (`__thread`) ve döngü geri kenarlarında da GC yoklaması yapılır. Tek alanlı programlar eski kodu üretir (macOS'ta `__thread` erişimi `fib 42`yi %25-35 yavaşlattığı için TLS yalnızca çok alanlı modda kullanılır).
  Sınırlamalar: bekleme (join/kilit/koşul) yoklamadır (kısa uykulu), uzun süre engelleyen C çağrıları (`Sys.command`, `input_line`) sırasında bekleyen alan GC'yi geciktirir (alan o çağrıdan dönene kadar durdur-dünya tamamlanamaz); alan başına `Thread.id` numaraları çakışabilir; bir alandan yakalanmayan `Stack_overflow`/`exit` tüm süreci sonlandırır; `Domain.DLS`, `Domain.at_exit`, `Domain.self/get_id`, `Atomic.make_contended` yalnızca takma ad, `Mutex` sahiplik denetimi yok; Linux'ta derleme/çalıştırma bu depoda yalnızca CI'da denenir (geliştirme macOS'ta yapıldı).

  Çok alanlı yerel çalışma zamanı (src/runtime_a.c, src/runtime_c.c): küresel durum `Dom` (alan) yapısına ayrılmıştır, `D` yürütülen alanı gösterir. **Alan başına:** değer/çerçeve/işleyici yığınları (`stk fr hs`), yürütme göstergeleri (`fp fsp self unw`; üretilen koddaki `g_fp/g_fsp/g_self/g_unw` makroları bunlara eşlenir), etkin lif ve lif tablosu, bekleyen istisna (`pmsg/pexn`), efekt geçici alanları, `Atomic`/`Domain` kökleri (`init_fn result dls`), karşılaştırma bayrakları (`cmp_*`, TLS) ve ayırıcı bölgesi (`hp hlim chunks alloc_since gcflag`: alan-yerel ayırma tamponu, kilitsiz; chunk'lar `malloc` ile alınır). **Paylaşımlı:** genel tablo `G/NG`, statik nesneler ve sabit tablolar, `argv`, stdout (stdio kendi kilidiyle), `gc_threshold`. **Durdur-dünya:** GC yalnızca üretilen kodun güvenli noktasında (`P:`: işlev girişi ya da döngü geri kenarı) başlar; bir alan lider olur (`stw_active`), öteki çalışan alanların `gcflag`ini kurar, hepsi bir güvenli noktada `gc_sp/gc_fsp`lerini kaydedip beklemeye geçene kadar bekler (`stw_stopped` = çalışan alan sayısı - 1; bitmiş/başlamamış alanlar durmuş sayılır), sonra `gc_do` tüm alanların köklerini (yığınlar, işleyiciler, lifler, `G`, sonuç/kapanış/depo kökleri) tek yeni bölgeye kopyalar ve herkes uyandırılır. Yeni alan GC sürerken başlamaz; biten alanın sonucu bir sonraki GC'ye kadar kökte tutulur, `join` sonrası yuvası serbest kalır.
  Yoktur: sabit olmayan biçim dizgisi (`format` tipi), `%h %H`, `%{ %}`, `%( %)`, `%n` değiştiricisi, `in_channel`, `Format` (`Format.asprintf` dahil).
- **`Int32` / `Int64`** (prelude, yeni yerleşik gerekmez; gerçek OCaml 5.5 ile satır satır karşılaştırılmıştır: `tests/int64_ops`, `tests/int32_ops`): `Int32` değeri her işlemden sonra 32 bite saran `{ v }` kaydıdır, `Int64` işaretli üst 32 bit + işaretsiz alt 32 bitten oluşan `{ hi; lo }` kaydıdır (Atac `int`i 63 bit olduğu için). 
  `zero one minus_one max_int min_int of_int to_int add sub mul div rem neg succ pred abs logand logor logxor lognot shift_left shift_right shift_right_logical equal compare min max unsigned_compare unsigned_div unsigned_rem unsigned_to_int(option) to_string of_string(_opt)` (0x/0o/0b ve `_` dahil, taşmada `Failure`), `to_float of_float`, `Int64.of_int32/to_int32`.
  Sabitler: `5l`, `5L`, `-5L`, `0xFFL`, `0xFFFFFFFFFFFFFFFFL`, `1_000L` (sözcük aşamasında `(Int64.of_int 5)` ya da 63 bite sığmıyorsa `(Int64.of_string "…")` dizisine açılır; öncesindeki tekli `-` sabite katılır). `Int64` bölme/kalan 63 bite sığmayan değerlerde bit bit yapılır (yavaş), toplama/çıkarma/çarpma sabit sayıda işlemdir.
  Yoktur: sabit desenleri (`| 0L ->`), `Int64.bits_of_float/float_of_bits`, `Nativeint`, `Printf` `%ld %Ld`. Not: `string_of_float` OCaml'dan farklı biçimler (en kısa gidiş-dönüş gösterimi; OCaml 12 anlamlı basamak).
- **Uzunluk:** `String.length` karakter (Unicode kod noktası) sayar ve `Printf` genişlikleri de karakterle hizalanır (OCaml bayt sayar, bu bilinçli fark); UTF-8 bayt sayısı için `String.byte_length`.
- **`nan`:** `=`, `<>`, `<`, `>`, `<=`, `>=` IEEE anlamlıdır (`nan = nan` yanlış, `nan <> nan` doğru; yapısal karşılaştırmada da ilk sırasız çiftte durur); `compare` toplam sıradır (`compare nan nan = 0`).
- **Dizi gösterimi:** diziler çalışma zamanında ayrı bir değerdir (OCaml `VArray`, C'de `K_TUPLE` aux = 1, Atac VM `VArr`); `-v`/yakalanmamış istisna iletilerinde `[|1; 2|]` diye yazılır.
- Dizgi birleştirme `++` (`"a" ++ "b"`, `(++)`; sağa birleşir, `@` ile aynı öncelik). OCaml'daki `^` yoktur.

## GADT'ler
```ocaml
type _ expr =
  | Int : int -> int expr
  | Add : int expr * int expr -> int expr
  | If : bool expr * 'a expr * 'a expr -> 'a expr
  | Pair : 'a expr * 'b expr -> ('a * 'b) expr

let rec eval : type a. a expr -> a = function
  | Int n -> n
  | Add (x, y) -> eval x + eval y
  | If (c, t, e) -> if eval c then eval t else eval e
  | Pair (x, y) -> (eval x, eval y)
```
- Bildirim: `type _ t = C : arg -> sonuç t | ...` (`_` ya da `'a` parametreleri). Yapıcı, tipinin herhangi bir örneğini döndürebilir.
- `let [rec] f : type a b. T = ...` yerel soyut tipler (katı/skolem) tanıtır ve `f`'yi çok biçimli özyinelemeli yapar; GADT kullanan
  fonksiyonların bu açık anotasyona ihtiyacı vardır (çıkarım yok), beklenen tip `fun`/`match`/`let`/`if` içine aşağı taşınır.
- Bir GADT yapıcısıyla eşleşen kolda, soyut tip ile yapıcının sonuç tipi arasındaki fark **yerel bir tip eşitliği** olarak
  yalnızca o kol boyunca geçerlidir (`a = int` gibi). Örnekler: tipli değerlendirici, `('a, 'b) eq` kanıtı (`Refl`), uzunluk indeksli vektör (`vhead Nil` tip hatasıdır).
- Sınırlar: farklı indeksli yapıcılar `|` ile birleştirilemez (OCaml'daki gibi); GADT eşleştirmeleri için kapsam (exhaustiveness) uyarısı verilmez;
  varoluşsal tip değişkenleri katı değil esnek tip değişkenidir (bazı güvensiz programlar, ör. varoluşsal tipin kaçması, kabul edilebilir);
  `type a.` yalnızca parametresiz `let`/`let rec` bağlamalarında.

## Bayt kodu derleyicisi ve VM
Boru hattı: `... → Desugar (Kernel) → Bytecode.comp → Vm.run_code`.
- `src/bytecode.ml`: Kernel → yığın makinesi komutları. Fonksiyonlar ayrı kod birimleridir; kapanışlar **düz** (flat) yapılır
  (serbest değişkenler yaratım anında diziye kopyalanır, `free_locals` ile bulunur). Yerel değişken yuvaları derleme zamanında
  yığın derinliğinden hesaplanır. Kuyruk konumundaki çağrılar `ITailCall`/`ITailCallO` olur (çerçeve yeniden kullanılır).
  Tamsayı aritmetiği/karşılaştırması ve `if` koşulları operandları yığına itmeden okuyan kaynaşık komutlara (`IArithO`, `IJmpCmpO`, `ICallO`) çevrilir.
- `src/vm.ml`: değer yığını + çerçeve yığını + işleyici (try) listesi. İstisnalar (`Atac_raise` ve yerleşik `Runtime_error`'lar)
  işleyici listesinden yakalanır; eşleşme olmazsa özgün istisna yeniden fırlatılır.
- Desenler **Maranget karar ağacı** olarak derlenir (`src/bytecode.ml` `simplify`, `pick_col`, `spec_rows`, `node`, `leaf`; `bootstrap/bytecode.ata` `bg_*`); yeni komut yoktur.
  Desen matrisinin sütunları *konum*lardır (kök yuva + yapıcı argümanı / demet bileşeni / kayıt alanı adımları), satırlar kollardır.
  Her düğümde: (1) `simplify` başlardaki değişken/`as`/`_`/birimi soyar (bağlamalar satıra yazılır), or-desenlerini satır çoğaltarak açar, demet/kayıt sütunlarını alt sütunlara
  açar ve tümü joker sütunları atar; (2) ilk satır tümüyle jokerse **yaprak**: bağlamalar kol yuvalarına yazılır (aynı ebeveynin demet/alan çocukları tek ebeveyn yüklemesini paylaşır),
  varsa `when` koruması değerlendirilir, başarısızsa o kolun *tüm* satırları (or alternatifleri dahil) çıkarılıp kalan matris derlenir; satır kalmadıysa eşleşme hatası;
  (3) değilse sütun seçilir (ilk satırın kuşkulu sütunları arasında en çok kuşkulu desen içeren, eşitlikte soldaki), sütundaki her baş (yapıcı etiketi ya da `int`/`string`/`char`/aralık/`bool` sabiti)
  için uzmanlaşmış matris ve joker satırlardan oluşan varsayılan matris derlenir. >= 3 yapıcı etiketi (hepsi 0..255) varsa `ISwitch`, yoksa sınama zinciri (`IPTag`/`IPInt`/`IPStr`/`IPChar`/`IPCharRange`/`IPBool`).
  Sütundaki başlar yalnızca aynı ya da ayrık olabilir; kesişen char aralıkları (`'a'..'f'` ile `'c'`) sütunu dilimlere böler (ilk dilim ağaç olur, kalan satırlar alt matrislerde yerinde kalır).
  Kol değişkenleri tüm kollar için tek `IReserve` ile ayrılmış ortak yuvalardadır (`d_scr + j`; sonuçta `ISlide`). Yalnızca ileri atlama vardır (yerel kod ve Atac VM'i böyle ister): önce kuru bir geçiş
  her kola kaç yaprağın ulaştığını sayar; tek yaprağa ulaşan kolun gövdesi o yaprakta satır içi derlenir, çok yaprağa ulaşanlarınki ağacın ardına konup ileri `IJmp` ile girilir.
  Kapsam bilgisi (tipin kaç yapıcısı olduğu) bilinmediği için son etiket de sınanır; kapsamlı olmayan eşleşmede aynı `Match_failure`/yeniden fırlatma davranışı korunur.
  Testler: `tests/decision_tree.ata`, `decision_tree2.ata`, `decision_tree3.ata` (+ `bootstrap/bytecode_cases/`).
- **Demetsiz çoklu eşleme:** `match a, b with ...` (2..4 bileşenli demet scrutinee ve her kolun deseni aynı uzunlukta demet deseni ya da `_`;
  `let (a, b) = (e1, e2)` ve `fun`/`let` indirgemeleri dahil) için ara demet ayrılmaz: bileşenler soldan sağa (mevcut `KTuple` sırası) ardışık
  yığın yuvalarına değerlendirilir ve her bileşen karar ağacında ayrı bir kök sütundur (`when`, `as`, or-deseni, iç içe demet aynen). Kernel/dump biçimi ve
  yeni komut yoktur; kapsamlı olmayan eşleşmede aynı `Match_failure` iletisi. Diğer durumlar (5+ bileşen, kolda değişken/`as` deseni ile tüm demet) tek değer üzerinde
  demet sütunlarına açılarak derlenir. `src/bytecode.ml` `comp_multi`, `bootstrap/bytecode.ata` `bg_comp_multi`. Test: `tests/multi_match.ata` (+ `bootstrap/bytecode_cases/`).
- Çok parametreli fonksiyonlar: iç içe `fun a -> fun b -> ...` (en çok 4) tek koda toplanır. Tüm argümanlarla yapılan çağrı
  (`ICallN`, işlev basit bir operandsa) ara kapanış üretmez; kısmi uygulama, fazla argüman ve arity uyuşmazlığı sarmalayıcı
  kodlar (`IPap`, `IEnterDirect`) ve yavaş yol (`apply_slow`) ile doğru çalışır.
- Başarım (OCaml 5.5, Apple silikon, `--vm`): fib 32 ≈ 0,19 sn, 100M yinelemeli kuyruk döngüsü ≈ 1,9 sn (yorumlayıcı 3,0 sn); `--emit-c` + `gcc -O2` ile aynı döngü ≈ 0,21 sn.
  `main.ml` GC'yi büyük küçük-yığına ayarlar (VM yığın yazımlarının GC maliyetini düşürür).

- Bootstrap derleyicisinin ölçeklenmesi: modül ortamları (`SM = Map.Make(String)`), tip ortamı (liste + harita), `desugar` global tabloları ve `minfo.vals` dizini (`Hashtbl`)
  eskiden doğrusal aranan listelerdi; derleme süresi program boyutuyla ikinci dereceden artıyordu (4000 fonksiyonluk dosya 1,43 sn → 0,21 sn, artık doğrusal).
  Liste sırasının anlamlı olduğu yerlerde (açma/`include`, varoluşsal kaçış denetimi) liste korunur, harita yalnızca arama içindir; çıktılar OCaml ile bayt bayt aynı kalır.

## REPL
Uçbirimde `atac` ya da `atac repl` (dosyasız) utop benzeri bir REPL açar (`bin/editor.ml`, yalnızca `unix`): renkli sözdizimi, ok tuşları ve `Ctrl-A/E/K/U/W`, Alt-b/f ile satır düzenleme,
`↑/↓` ile kalıcı geçmiş (`~/.atac_history`), **Tab** ile ad/modül tamamlama (`List.ma<Tab>`), `Ctrl-L` ekran temizleme, `Ctrl-C` ile girdiyi/çalışan programı kesme.
`;;` gerekmez: ayrıştırıcı dosya sonunda takılıyorsa girdi eksik sayılır ve `...` istemiyle sürer; `|` ile başlayan kollar (çok satırlı `match`) boş satırla bitirilir.
Komutlar: `#help`, `#quit`, `#use "dosya"`, `#clear`. Tab tipe duyarlıdır: `s.<Tab>` / `s.a.p<Tab>` değişkenin tipinden kayıt alanlarını (zincirleme) önerir, yapıcılar da tamamlanır (yerel REPL). Yerel REPL ayrıca: istem varsayılan olarak utop'taki gibi `─< command N >───` başlığı + `atac # ` (`#prompt simple` → `atac [N]> `, `#prompt dummy` → `# `); ifade değerleri `it`'in yanında `_N` adıyla da saklanır (N = komut numarası); `#typeof "List.map"` / `#typeof "Ctor"` tipi gösterir; açılışta `~/.config/atac/init.ata` varsa sessizce yüklenir (tanımlar, kütüphaneler için). Yazarken imlecin altındaki satırda **canlı tamamlama çubuğu** görünür (Alt-←/→ ile gez, Alt-↓ ile seç; macOS'ta Terminal'de “Option'ı Meta olarak kullan” açık olmalı); imleç bir parantezin (`( [ {`) yanındayken eşi ters renkle gösterilir. Başlıkta saat de görünür (`Sys.time_of_day : unit -> int`, yerel saatin gece yarısından beri saniyesi). `#edit_mode vi` vi kipini açar (normal/ekleme kipi; `h l 0 $ w b i a I A x X D C S d{w,$,0,d} c… y… r p P u ~ k j`; imleç biçimi kipi gösterir), `#edit_mode default` kapatır. Makro: `Ctrl-X (` kaydı başlatır, `Ctrl-X )` bitirir, `Ctrl-X e` oynatır (kayıt sürerken başlıkta `{ macro: N }`). `Ctrl-X Ctrl-E` satırı `$VISUAL`/`$EDITOR` ile düzenletir. Satırın son satırındaki sözdizimi hatasında girdi satırı yerinde yeniden çizilip hatalı sözcüğün altı çizilir. Hatalar utop'taki gibi hatalı sözcüğün altı çizili (kırmızı) gösterilerek bildirilir. Bir ifadenin değeri `it` adıyla saklanır (`3 + 4` → `- : int = 7`, sonra `it * 2`); iki REPL'de de geçerlidir. Girdi boru/dosyadan geliyorsa eski davranış (`;;` ile biten girdiler, çıktıda renk yok) sürer.
Yerel `atac` (OCaml'sız) da argümansız ve uçbirimde çalıştırılınca aynı REPL'i açar (`bootstrap/repl.ata`; `Tty.isatty/raw/read_byte/byte_ready/width` yerleşikleri), aynı tuşlar, geçmiş, tamamlama ve `val x : t = v` çıktısıyla.
Çalışan bir programı Ctrl-C ile kesersen "Kesildi." yazar ve REPL'de kalırsınız (OCaml'daki `Sys.Break` gibi: kullanıcı `try … with _` onu yakalayamaz; yerel sürümde derlenmiş kodun güvenli noktasında `VmBreak` olarak yayılır); girdiyi yazarken Ctrl-C yalnızca girdiyi iptal eder.

Sürüm ikilileri: `v*` etiketi atılınca `.github/workflows/release.yml` OCaml'sız (tohum C'den) Linux ve macOS için `atac-<os>-<mimari>.tar.gz` üretip GitHub sürümüne ekler (elle de çalıştırılabilir; arşivler iş çıktısında durur).

## Bootstrap (derleyiciyi Atac ile yazma)
`bootstrap/` altında derleyicinin ön yüzü Atac ile yazılıyor; her adım OCaml sürümüyle **birebir aynı çıktıyı** vermek zorunda:
- `lexer.ata` (+ `lex_main.ata`): lexer. `atac --tokens F` ile aynı token dökümü.
- `ast.ata`, `parser.ata`, `astdump.ata` (+ `ast_main.ata`): AST tipleri ve özyinelemeli iniş ayrıştırıcısı (tip, desen, ifade, let,
  tip bildirimi, modül/imza, program). `atac --ast F` ile aynı AST dökümü ve aynı sözdizimi hata mesajı/konumu.
- `sh bootstrap/check.sh`: `tests/`, `examples/`, `src/prelude.ata`, bootstrap kaynaklarının kendisi ve `bootstrap/errors`,
  `bootstrap/perrors` (50 sözdizimi hatası) dosyalarında iki dökümü karşılaştırır (`FLAGS=--interp` ile yorumlayıcıda).
- Elaborasyon, tip denetleyici ve kapsamlılık denetimi de Atac'ta:
  - `modules.ata` (+`modules_main.ata`): modül/functor/imza elaborasyonu; `atac --elab F` ile aynı (ad-mangling, hata mesajı ve konum dahil). `check_modules.sh`.
  - `types.ata` (+`types_init.ata`, `types_main.ata`): HM çıkarımı, kayıt, istisna, GADT, `type a.`, modül mühürleme (`ICoerce`); `atac --types F` ile aynı
    (tip değişkeni adları dahil). Yerleşik imzalar `types_builtins.ata` (kanonik `prims.ata`'dan Atac içinde türetilir), prelude (gömülü `prelude_str.ata`) çalışma anında Atac'ta
    elabore edilip denetlenir. Modüllü dosyalar dahil. `check_types.sh`.
  - `exhaust.ata` (+`exhaust_main.ata`): kapsamlılık/gereksiz kol uyarıları; `atac --exhaust F` ile aynı. Tablolar prelude dahil elabore edilmiş öğelerden kurulur
    (modüller ve ad-mangling dahil). `check_exhaust.sh`.
  - `kernel.ata`, `desugar.ata` (+`desugar_prims.ata` (`prims.ata`'dan türetilir), `desugar_main.ata`): Kernel IR ve yüzey AST → Kernel indirgemesi; `atac --desugar F` ile aynı döküm. `check_desugar.sh`.
  - `bcode.ata`, `bytecode.ata` (+`bytecode_main.ata`): bayt kodu derleyicisi; `atac --bcdump F` ile aynı döküm (prelude + `;target` + hedef öğeler). `check_bytecode.sh`.
  - `vm.ata`, `vm_prims.ata`, `vm_main.ata`: Atac'ta yazılmış VM; `--bcdump` çıktısını okuyup çalıştırır, çıktısı `atac --vm` ile aynı. `check_vm.sh`.
    Bilinen sınırlar: çalışma zamanı hataları stdout'a yazılır (stderr ilkeli yok), yalnızca ileri atlamalar, kapsamlılık uyarısı üretmez.
  - `atac_main.ata` + `build_atac.sh`: tüm hat tek programda, bellek içinde (kaynak → ayrıştırma/elab/tip/desugar → bayt kodu → VM); bcode değerleri s-ifade metnine çevrilmeden doğrudan VM'e verilir (öğe öğe, hata konumu aynı). `sh bootstrap/build_atac.sh /tmp/atac_tam.ata`;
    `main.exe /tmp/atac_tam.ata dosya.ata [arg…]` dosyayı çalıştırır, `… --bcdump dosya.ata` dökümü verir. `check_atac.sh` OCaml çıktısıyla karşılaştırır.
    **Kendi kendini çalıştırma:** `main.exe atac_tam.ata atac_tam.ata dosya.ata` (Atac, Atac'ı çalıştırır), üç katman da denendi; derleyicinin kendi bayt kodu
    OCaml, 1. ve 2. katmanda bayt bayt aynı (sabit nokta). (Bunun için OCaml VM yığın sınırları yükseltildi, `String.to_list` yinelemeli yapıldı.)
  - `emit_c.ata` (+`emit_c_main.ata`, `runtime_c_str.ata`): C arka ucu (bayt kodu -> C metni) Atac'ta; `atac_tam.ata --emit-c [--no-prune] dosya.ata`,
    `main.exe --emit-c dosya.ata` ile **bayt bayt aynı** C metnini üretir (budama dahil). `runtime_c_str.ata`, `src/runtime_{a,b,c}.c` metinlerini Atac
    dizgisi olarak gömer (`sh bootstrap/gen_runtime.sh` üretir; C çalışma zamanı değişince yeniden üretin). `ATAC_NO_PRUNE=1` yerine `--emit-c --no-prune` vardır.
    `check_emitc.sh` (`SELF=1` ile gcc'li kendi kendini derleme dahil): iki C çıktısını `cmp` eder, birkaç dosyada Atac'ın C'sini gcc ile derleyip `--vm` ile karşılaştırır,
    `atac_tam.ata`'yı kendisiyle derler (VM üzerinde ve gcc ile yerel; üçü de özdeş: sabit nokta).
    Notlar: Bootstrap derleyicisi yazıldığında Atac'ta dizi yoktu; dizgi tabloları özet-trie, "Buffer" ters dizgi listesidir (artık `Array`/`Hashtbl`/`Buffer` vardır, bootstrap kodu henüz kullanmaz). OCaml'daki fiziksel kimlik (`==`) yerine kod birimleri ağaç
    gezintisinde kimlik alır, `BUp n` çevreleyen kod yığınından çözülür; sabit/yapıcı numaralandırma sırası (OCaml'ın sağdan sola bağımsız değişken değerlendirmesi dahil) korunur.
  - **Tek kaynak (OCaml'sız tablolar ve prelude).** `bootstrap/prims.ata` kanonik yerleşik tablodur: `let prims = [(ad, tip imzası, arite); ...]`, **sıra anlamlı**
    (desugar yuva sırası). `types_builtins.ata` (`builtin_sigs`) ve `desugar_prims.ata` (`ds_prim_table`) yalnızca `List.map` ile bundan türetilen, elle yazılmış
    küçük dosyalardır (üretici betik gerekmez; birleşik programlarda `prims.ata` onlardan önce gelir). Yeni yerleşik: `prims.ata`'ya (sona) ekleyin, `src/eval.ml`
    `prim_defs`, `src/runtime_a.c` `PRIMS`, `vm_prims.ata` `vm_prim_table`, `emit_c.ata` `ec_prim_ids` aynı sırada/adla güncellenir; `sh bootstrap/check_prims.sh`
    bunları denetler (`main.exe --prims` = OCaml tablosu dökümü: `ad<TAB>imza<TAB>arite`; ad+tip+arite+sıra, C X-tablosu, vm_prims, emit_c kimlikleri, nitelikli ad listeleri).
    `src/prelude.ata` Atac dizgisi olarak `bootstrap/prelude_str.ata`'ya (`let prelude_src = ...`) gömülür: `sh bootstrap/gen_prelude.sh` (prelude değişince yeniden üretin;
    `check_fresh.sh` her `check_*.sh` başında eskiliği denetler). Atac hattı (`atac_tam.ata`, `--build`, `--emit-c` ve `*_main.ata` sürücüleri) artık diskten prelude okumaz,
    **herhangi bir dizinden çalışır** (örn. `cd /tmp; main.exe /tmp/atac_tam.ata prog.ata`). OCaml derleyicisi `src/prelude.ata`'yı kendi yöntemiyle (dune ile gömme) kullanır.
    Bağımsız `bootstrap/*_main.ata` birleşimlerinde `prims.ata` (types/desugar için) ve `prelude_str.ata` ilgili dosyalardan önce eklenmelidir (bkz. `check_*.sh`, `build_atac.sh`).
- Bilinen fark: hata mesajında `FLOAT`/`STR` tokenı gösterimi yaklaşıktır (`%g`/`%S` yerine basit biçim).
- Bu iş için dile `as` deseni (`p as x`), `type a = ... and b = ...` (karşılıklı özyinelemeli tipler), `--tokens`/`--ast` bayrakları ve
  `read_file`, `Sys.args`, `String.to_list`, `String.of_list`, `float_of_string` yerleşikleri eklendi.

## Yerel kod (C arka ucu)
`main.exe --emit-c FILE.ata > out.c` bayt kodunu (prelude + hedef öğeler; `--bcdump` ile aynı hat) tek dosyalık bir C programına çevirir;
`gcc -O2 out.c -o prog -pthread -lm` ile derlenen program `main.exe --vm FILE.ata` ile **birebir aynı** stdout/stderr/çıkış kodunu verir
(çalışma zamanı hata iletileri dahil; `Sys.args` = programa verilen argümanlar).
- Tasarım (`src/emit_c.ml`, çalışma zamanı `src/runtime_{a,b,c}.c`, OCaml dizgisi olarak gömülür): her bayt kodu birimi bir C işlevidir;
  komutlar C deyimlerine açılır (yığın derinliği derleme zamanında bilindiği için yuvalar sabit ofsettir). Bilinmeyen çağrı/kuyruk çağrısı/dönüş,
  C yığınını kullanmayan açık çerçeve yığını üzerinde bir dağıtıcı döngüsüyle yapılır (kendine kuyruk/öz çağrılar doğrudan `goto`);
  bu yüzden derin özyineleme (`tests/vm_deep.ata`) ve sonsuz özyinelemede `Stack_overflow` iletisi VM'deki gibidir. İstisnalar açık işleyici yığınıyla.
- **Bilinen çağrılar (doğrudan C çağrısı).** Üst düzey `let rec f`/`let f = fun ...` bir global hücreye tek bir kapanışsız (yakalamasız) kod
  birimi yazar; yayımcı bunu `known` tablosunda (global -> kod kimliği, parametre sayısı) tutar. `calln k (g G)` / `call (g G)` ile
  doğru aritede yapılan tam uygulamalar (a) kendine kuyruk çağrısıysa argümanları `S(0..k-1)`'e taşıyıp `goto` (döngü), (b) başka bilinen
  işleve kuyruk çağrısıysa kapanış/arite denetimsiz doğrudan dağıtıcı geçişi, (c) kuyruk olmayan çağrıysa **doğrudan C çağrısı** olur:
  `PUSH_DFRAME` (yalnızca dönüş belirteci `DIRECT_CID` + `self`) ve `t = cX(0, fp+d, fsp, V_UNIT, dd+1)`. Kod işlevleri artık
  `(entry, fp, fsp, self, dd)` parametrelidir (kayıtçıdan geçer; dağıtıcı `g_fp/g_fsp/g_self` genel değişkenlerinden besler);
  `IRet`, dönüş belirteci `DIRECT_CID` ise genel değişkenlere yazmadan C `return` eder.
  **Derinlik sayacı:** `dd` iç içe doğrudan çağrı sayısıdır; `ATAC_DD_MAX` (varsayılan 2000, `-DATAC_DD_MAX=n`) değerine ulaşınca çağrı
  eskisi gibi açık çerçeve + dağıtıcıya geri düşer, böylece C yığını taşmaz (en kötü kod işlevi çerçevesi gcc -O2'de 150 B; büyük
  işlevlerde birkaç yüz B; yani <= ~1-2 MB). Doğrudan çağrılan işlev kuyruk çağrısı/bilinmeyen çağrı yapınca `drive(t, L)` döngüsü
  (dağıtıcının küçük kopyası) devralır ve `DIRECT_CID` dönüşünü görünce C çağırana döner. **İstisnalar:** işleyici kurulduğu `dd` düzeyini
  saklar; `do_raise` bunu `g_unw`'ye yazar, `g_unw < L` gören daha derin `drive` döngüleri ve kod işlevleri C yığınını `return t` ile çözer,
  düzeyi eşleşen döngü işleyiciye atlar (`tests/native_direct.ata`; `CFLAGS=-DATAC_DD_MAX=0/1/3` ile tüm test kümesi aynı çıktıyı verir).
  `self` (kapanış ortamı) okumayan "yalın" kodlarda (çoğu üst düzey işlev) doğrudan çağrı `self`'i kaydetmez/geri yüklemez.
- Ucuz kazanımlar: (1) tamsayı sabitiyle karşılaştırmada (`n < 2`, `i = 0`) tür gereği iki taraf da `int` olduğundan etiket denetimi ve
  yavaş yol yoktur; (2) GC yoklaması yalnızca çağrı içeren kodların girişindedir (çağrısız "yaprak" kodlarda yok; her özyineleme/döngü
  çevrimi bir çağrı komutundan geçtiğinden güvenlidir); kendine kuyruk çağrısı döngüsü ayırma ve başka çağrı yapmıyorsa geri kenarda yoklama da
  yapılmaz (`B`), yoksa yalnızca yoklama yinelenir (`P`; yığın denetimi giriştedir, `E`).
- Değer gösterimi: 63 bit tamsayı (OCaml ile aynı sarma), char/bool/unit/argümansız yapıcı kutusuz; diğerleri başlıklı nesneler.
  GC: kopyalayan (Cheney), güvenli noktalar işlev girişleridir; kökler açık yığın, global tablo, çerçeve/işleyici yığınları.
  Tüm yerleşikler (`Eval.prim_defs`, 50+) C'de yeniden yazıldı (UTF-8 dizgiler, OCaml `int_of_string`/`float_of_string` kuralları, `compare` anlamı, `%.15g/16g/17g` float biçimi).
- Kullanım/doğrulama: `sh tests/check_native.sh` (`FILES="a.ata b.ata"` alt küme, `TMO=`, `CC=`, `CFLAGS=`): `tests/*.ata` ve `examples/*.ata` için
  VM çıktısı (stdout+stderr birleşik, uyarı blokları süzülür) ve çıkış koduyla `cmp`. GC sınaması:
  `CFLAGS="-O1 -w -DATAC_GC_STRESS -DATAC_GC_MIN=1 -DATAC_CHUNK_WORDS=64" sh tests/check_native.sh`;
  doğrudan çağrı yolunu sınamak için ek olarak `-DATAC_DD_MAX=0` (hepsi dağıtıcıda), `1`, `3` ile de çalıştırın.
- Hız (bu makine, `sh bench/run.sh`, en iyi 9 çalıştırma, `gcc -O2`; önce = bilinen çağrı iyileştirmesinden önceki yerel kod, VM = `main.exe --vm`):

  | ölçüt | VM | yerel önce | yerel sonra |
  |---|---|---|---|
  | fib 35 (`bench/fib35.ata`) | 1,37 sn | 0,145 sn | **0,079 sn** |
  | 100M yinelemeli kuyruk döngüsü (`bench/loop100m.ata`) | 3,6 sn | 0,83 sn | **0,034 sn** |
  | 200k elemanlı üretme + `List.sort` + map/filter/fold (`bench/listsort.ata`) | 3,2 sn | 0,46 sn | 0,42 sn |
  | `tests/vm_deep.ata` (1M derin özyineleme + Stack_overflow) | 10,5 sn (eski ölçüm) | 0,57 sn | 0,56 sn |

  Demetsiz çoklu eşleme sonrası (aynı makine, yoğun/gürültülü; en iyi 6 çalıştırma): `bench/listsort.ata` yerelde 0,50 sn -> **0,45 sn**, VM'de ≈3,7 sn -> **≈3,1 sn** (kullanıcı CPU).
  (`prelude` `merge`/`List.sort` yolundaki `match xs, ys with` artık demet ayırmıyor; statik `tuple 2` sayısı 18 -> 17, dinamik olarak merge başına 1 ayırma kalktı.)

  Karar ağacı dağıtımı sonrası (`bench/match_bench.ata`: 8 yapıcılı ifade ağacı gezen `eval` + 16 işlem kodlu yığın makinesi döngüsü `match code, st with`; aynı makine, gürültülü, en iyi 5 çalıştırma):
  VM 5,1 sn -> **3,0 sn**, yerel kod 0,244 sn -> **0,228 sn** (gcc zaten ucuz etiket zincirini iyi dallandırır; kazanç VM'de belirgin, yerelde küçük). Kazanç esas olarak
  `Push n :: r` gibi iç içe desenlerde (liste + komut etiketi iki düzey) ve etiket sınamasının atlanmasındandır.

  Kazanç bilinen işlev çağrılarında ve kendine kuyruk döngülerinde; `listsort` zamanı çoğunlukla bayt kodunun `match a, b with` için
  ürettiği ara demetlerin ayrılmasında (12M demet) ve bilinmeyen (`cmp`) çağrılardadır; `vm_deep` derinliği `ATAC_DD_MAX`'ı aştığından
  zaten dağıtıcı yolundadır (bellek bant genişliği sınırlı). Atac'ta yazılmış tam derleyici (`bootstrap/atac_tam.ata`, 5700 satır) yerel koda derlenip
  `--bcdump`/çalıştırma çıktılarında OCaml sürümüyle özdeş sonuç verdi (gcc ≈ 60 sn); Atac'ın Atac'ı yerel çalıştırması da denendi.
- Sınırlar: derleme zamanı uyarıları (`Uyarı (satır …)`) üretilen programda yoktur (VM'de derleme sırasında stderr'e yazılır); tip/sözdizimi hatası olan dosya
  için üretilen program, hatadan önceki öğeleri çalıştırıp aynı iletiyi basar. Yığın sınırları VM ile aynıdır (2^27 değer, çerçeve sayısı 2^25;
  sanal bellek `mmap` ile ayrılır, tüketilen kadarı fiziksel bellektir). GC yalnızca çağrı içeren işlevlerin girişinde (ve ayıran öz kuyruk döngülerinin geri kenarında) çalışır (tek çağrısız çok büyük ayırmalar arada bellek şişirebilir).
  Çok büyük programlarda gcc süresi doğrusaldır ama uzundur (≈0,5 ms/satır C). Kullanılmayan prelude öğeleri ayıklanır (`ATAC_NO_PRUNE=1` ile kapanır).
  `compare`/`=` çok derin iç içe değerlerde (ilk bileşen yönünde) C yığınında özyinelenir.

- Paket imzalarında parametreli soyut tip (`type 'a t`, `type ('k,'v) t`): tip denetleyiciye yeni bir şey eklenmedi; yapıcı değişkeni `%app` zinciriyle
  uygulanır (`'a t` = `%app (F, 'a)`, `F` açılışta katı tip olur), böylece farklı paketlerin `t`'leri karışmaz. Paketlerken modülün değerleri,
  imza uyumu `check_sig` ile zaten denetlendiği için `Obj.magic` (kimlik işlevi) ile tipe sokulur. `Obj.magic : 'a -> 'b` bu yüzden yerleşiktir; kullanıcı kodunda güvensizdir.
- Tek komutla Atac'tan yerel kod: `main.exe /tmp/atac_tam.ata --build prog dosya.ata` `prog.c` üretir ve `gcc` ile `prog` çalıştırılabilirini derler.
  Bunun için yerleşik işlevlere `write_file : string -> string -> unit` ve `Sys.command : string -> int` eklendi (OCaml, VM, C çalışma zamanı).
  `int_of_float` aralık dışı/nan değerlerde artık her mimaride `0` verir (önceden mimariye bağlıydı).

## Bağımsız yerel `atac` (OCaml'sız çalışma)
`sh bootstrap/build_native.sh [dizin]` Atac'ta yazılmış tüm hattı (ayrıştırma, modül, tip, exhaust, desugar, bayt kodu, VM, C üretimi, gömülü prelude)
tek bir yerel çalıştırılabilir dosyaya (`dizin/atac`) çevirir. Aşama 0'da OCaml `main.exe` `atac_tam.ata`'yı C'ye çevirir (yalnızca ilk kurulum), sonrası OCaml'sız:
`atac dosya.ata [arg…]`, `atac --emit-c d.ata`, `atac --build prog d.ata` (gcc ile), `atac --bcdump d.ata`. Aşama 2'de `atac` kendini yeniden derler
(`atac --build atac2 atac_tam.ata`) ve üretilen C ilkiyle bayt bayt aynıdır (sabit nokta). `sh bootstrap/check_selfhost.sh` bağımsız `atac`'ı (`A=…/atac`) başka bir
çalışma dizininden OCaml ile karşılaştırır (99 dosya özdeş). Kurulum yaklaşık 90 sn (gcc ağırlıklı).

**OCaml'sız kurulum (tohum C):** `bootstrap/seed/atac_stage0.c.gz`, `atac_tam.ata`'nın C çıktısıdır (yaklaşık 0,35 MB sıkıştırılmış). OCaml yoksa ya da `SEED=1` verilirse
`sh bootstrap/build_native.sh` bu tohumu kullanır; yalnızca `gcc`, `sh`, `gzip` ve `awk` gerekir. Aşama 2 (atac kendini derler, C aynı) tohumun güncelliğini de kanıtlar.
Bağımsız `atac` (`atac dosya.ata`), OCaml sürümü gibi her öğeden önce kapsamlılık/gereksiz-kol **uyarılarını** da yazar (`atac_main.ata`, `exhaust.ata` artık `atac_tam.ata`'da).
**Geliştirme döngüsü OCaml'sızdır:**
- `NO_OCAML=1 sh bootstrap/check_all.sh` (OCaml/dune yoksa kendiliğinden): tohumdan yerel atac kurar + sabit nokta, `tests/*.expected`'i yerel atac ile doğrular (`tests/run_native.sh`),
  `tests/*.ata` + `examples/*.ata`'yı yerel koda derleyip yerel atac'ın çıktısıyla karşılaştırır (`tests/check_native.sh`), yerleşik tabloları (`check_prims.sh`; OCaml tablosu karşılaştırması atlanır) ve tohum güncelliğini (`check_seed.sh`) denetler.
- Bootstrap kaynakları ya da C çalışma zamanı değişince `NO_OCAML=1 sh bootstrap/update_seed.sh` tohumu eski tohumdan kurulan yerel atac ile yeniler (OCaml gerekmez; üretilen `atac_tam.ata` geçerliliği denetlenir, bozuk çıktı yazılmaz).
- OCaml sürümü artık yalnızca *karşılaştırma kıyas noktasıdır*: `sh bootstrap/check_all.sh` (OCaml varken) aşama aşama (lexer, modül, tip, exhaust, desugar, bayt kodu, VM, uçtan uca, C) Atac'ın OCaml ile bayt bayt aynı çıktıyı verdiğini de doğrular.
`sh bootstrap/check_all.sh` tüm kontrolleri sırayla ve ayrı geçici dizinlerle çalıştırıp özet tablo verir (`QUICK=1` hızlı küme).

## Henüz olmayanlar (sıradaki adımlar)
- Yerleşik işlev gövdeleri üç yerde elle eşzamanlı tutuluyor (OCaml `prim_defs`, C `runtime_*.c`, `vm_prims.ata`); ad/arite/sıra `prims.ata`'dan `check_prims.sh` ile denetlenir,
  C kimlikleri ise C X-tablosundan okunur (emit_c.ata'da ayrı liste yok). OCaml sürümü derleme/test/tohum yenileme için gerekmez; silinirse `prim_defs` kopyası ve `--prims` karşılaştırması da gider.
- Karar ağacı tipin kaç yapıcısı olduğunu bilmediğinden (KPCon sayı taşımaz) son etiketi de sınar; kapsamlı eşleşmede tek bir fazladan etiket sınaması kalır.
- Tamsayılar 63 bitliktir (OCaml `int`, C çalışma zamanında etiketli değer); Rust prototipinde 64 bit.
