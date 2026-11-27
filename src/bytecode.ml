(* Bayt kodu derleyicisi: Kernel ifadelerini yığın makinesi komutlarına çevirir.

   - Her fonksiyon (KFun) ayrı bir [code] birimidir. Kapanışlar düz (flat)
     yapılır: gövdede serbest geçen yereller yaratım anında bir diziye kopyalanır.
   - Derleme zamanında yığın derinliği bilinir; bir yerelin yuvası, bağlandığı
     andaki derinliktir (çerçeve tabanına göre).
   - Kuyruk konumundaki çağrılar ITailCall, diğer kuyruk sonuçları IRet olur. *)

open Syntax
open Kernel

(* ---------------------------------------------------------------- serbest değişkenler *)

(* [e] içinde, [depth] bağlayıcının dışına taşan yerel indekslerini toplar
   (indeks - depth olarak). *)
let free_locals (e : kexpr) (depth0 : int) : int list =
  let acc = Hashtbl.create 8 in
  let rec go depth e =
    match e with
    | KConst _ | KGlobal _ | KCon0 _ | KConFn _ -> ()
    | KLocal i -> if i >= depth then Hashtbl.replace acc (i - depth) ()
    | KConApp (_, _, a) -> go depth a
    | KTuple es -> Array.iter (go depth) es
    | KFun b -> go (depth + 1) b
    | KApp (f, a) -> go depth f; go depth a
    | KPrim1 (_, a) -> go depth a
    | KPrim2 (_, a, b) -> go depth a; go depth b
    | KLet (a, b) -> go depth a; go (depth + 1) b
    | KLetRec (rs, b) ->
      let d = depth + List.length rs in
      List.iter (go d) rs;
      go d b
    | KIf (c, t, f) -> go depth c; go depth t; go depth f
    | KMatch (s, arms, _) -> go depth s; List.iter (arm depth) arms
    | KSeq (a, b) -> go depth a; go depth b
    | KRecord (_, es) -> Array.iter (go depth) es
    | KField (r, _) -> go depth r
    | KSetField (r, _, v) -> go depth r; go depth v
    | KWith (r, fs) -> go depth r; List.iter (fun (_, x) -> go depth x) fs
    | KTry (b, arms) -> go depth b; List.iter (arm depth) arms
  and arm depth (a : karm) =
    let d = depth + a.nvars in
    (match a.kguard with Some g -> go d g | None -> ());
    go d a.kbody
  in
  go depth0 e;
  List.sort compare (Hashtbl.fold (fun k () l -> k :: l) acc [])

(* ---------------------------------------------------------------- derleme bağlamı *)

type ctx = {
  mutable buf : instr array;
  mutable n : int;
  mutable d : int; (* şimdiki yığın derinliği (çerçeveye göre) *)
  mutable maxd : int;
}

let new_ctx () = { buf = Array.make 32 IPop; n = 0; d = 1; maxd = 1 }

let adj c k =
  c.d <- c.d + k;
  if c.d > c.maxd then c.maxd <- c.d

let emit c ins =
  if c.n >= Array.length c.buf then begin
    let b = Array.make (2 * c.n) IPop in
    Array.blit c.buf 0 b 0 c.n;
    c.buf <- b
  end;
  c.buf.(c.n) <- ins;
  c.n <- c.n + 1;
  c.n - 1

let here c = c.n
let patch c i ins = c.buf.(i) <- ins

let arith_op (p : prim) =
  match p.pname with
  | "+" -> 0 | "-" -> 1 | "*" -> 2 | "<" -> 3 | "<=" -> 4 | ">" -> 5 | ">=" -> 6
  | "=" -> 7 | "<>" -> 8
  | _ -> -1

let read_loc (sc : loc list) (i : int) : loc =
  match List.nth_opt sc i with
  | Some l -> l
  | None -> raise (Runtime_error "iç hata: bytecode: yerel indeks kapsam dışı")

let emit_loc c = function
  | LSlot k -> ignore (emit c (ILocal k)); adj c 1
  | LCap k -> ignore (emit c (ICap k)); adj c 1
  | LDead -> raise (Runtime_error "iç hata: bytecode: yakalanmamış yerel")

let finish ?(nparams = 1) c name : code =
  { instrs = Array.sub c.buf 0 c.n; maxstack = c.maxd + 2; cname = name; nparams; wrap = None }

(* ---------------------------------------------------------------- ifadeler *)

let rec spine e acc = match e with KApp (f, a) -> spine f (a :: acc) | f -> (f, acc)

let simple_opd (sc : loc list) (e : kexpr) : opd option =
  match e with
  | KLocal i -> (
    match read_loc sc i with LSlot k -> Some (OLoc k) | LCap k -> Some (OCap k) | LDead -> None)
  | KConst v -> Some (OConst v)
  | KCon0 (cn, t) -> Some (OConst (VCon (cn, t, None)))
  | KGlobal g -> Some (OGlobal g)
  | _ -> None

let retarget c i t =
  c.buf.(i) <-
    (match c.buf.(i) with
     | IPTag (a, _) -> IPTag (a, t)
     | IPInt (a, _) -> IPInt (a, t)
     | IPStr (a, _) -> IPStr (a, t)
     | IPChar (a, _) -> IPChar (a, t)
     | IPCharRange (a, b, _) -> IPCharRange (a, b, t)
     | IPBool (a, _) -> IPBool (a, t)
     | x -> x)

(* ---------------------------------------------------------------- karar ağacı (Maranget)
   Desen matrisi: sütunlar "konum"lardır (kök yuva + adım yolu: yapıcı argümanı / demet bileşeni / kayıt alanı), satırlar
   (desenler, bağlamalar, kol no). Bir düğümde:
   1. [simplify]: başlardaki değişken/`as`/`_`/birim ayrıştırılır (bağlamalar satıra yazılır), or-desenleri satır çoğaltır,
      demet/kayıt sütunları alt sütunlara açılır, tümü joker sütunlar atılır.
   2. İlk satır tümüyle jokerse yaprak: bağlamalar yuvalara yazılır, (koruma) ve gövde. Koruma başarısızsa o kolun tüm satırları
      çıkarılıp kalan matris derlenir (or-desenlerinde başka alternatife geçilmez). Satır yoksa eşleşme hatası.
   3. Değilse sütun seçilir (ilk satırın kuşkulu sütunları arasında en çok yapıcı/sabit içeren, eşitlikte soldaki); sütundaki
      başlar (yapıcı etiketi ya da sabit) için uzmanlaşmış matris ve "varsayılan" matris derlenir. >= 3 etiket varsa ISwitch,
      yoksa sınama zinciri (IPTag/IPInt/...). Başlar çakışabilen (kesişen char aralıkları) ilk satır dilimiyle sınırlanır,
      kalan satırlar her alt matriste yerinde (sıra korunarak) kalır.
   Kol değişkenleri tüm kollar için ortak ayrılmış yuvalardadır (yuva j = d_scr + j); her yaprak kendi bağlamalarını yazar,
   gövde ilk ulaşılan yaprakta satır içi derlenir, sonrakiler ona atlar. Yeni komut yoktur. *)
type step = SArg | SNth of int | SFld of int
type occ = int * step list
type row = kpat list * (int * occ) list * int

let is_wild p = match p with KPWild -> true | _ -> false
let child ((r, st) : occ) s : occ = (r, st @ [ s ])

let rec splice l i xs =
  match l with
  | [] -> []
  | y :: r -> if i = 0 then xs @ r else y :: splice r (i - 1) xs

let rec head_strip (o : occ) (p : kpat) (bs : (int * occ) list) : (kpat * (int * occ) list) list =
  match p with
  | KPVar j -> [ (KPWild, (j, o) :: bs) ]
  | KPAs (q, j) -> head_strip o q ((j, o) :: bs)
  | KPOr (l, r) -> head_strip o l bs @ head_strip o r bs
  | KPUnit -> [ (KPWild, bs) ]
  | _ -> [ (p, bs) ]

let rec strip_row (occs : occ list) ps bs a : row list =
  match (occs, ps) with
  | o :: os, p :: pr ->
    List.concat
      (List.map
         (fun (p', bs') -> List.map (fun (pr', bs'', a') -> (p' :: pr', bs'', a')) (strip_row os pr bs' a))
         (head_strip o p bs))
  | _ -> [ ([], bs, a) ]

let rec tuple_len rows i =
  match rows with
  | [] -> -1
  | (ps, _, _) :: tl -> (match List.nth ps i with KPTuple qs -> List.length qs | _ -> tuple_len tl i)

let rec record_fields rows i =
  match rows with
  | [] -> []
  | (ps, _, _) :: tl -> (match List.nth ps i with KPRecord fs -> List.map fst fs @ record_fields tl i | _ -> record_fields tl i)

let rec assoc_find k l = match l with [] -> None | (a, b) :: tl -> if a = k then Some b else assoc_find k tl

let rec struct_col rows i n =
  if i >= n then -1
  else if
    List.exists (fun (ps, _, _) -> match List.nth ps i with KPTuple _ | KPRecord _ -> true | _ -> false) rows
  then i
  else struct_col rows (i + 1) n

let rec keep_cols (keep : bool list) l =
  match (keep, l) with
  | k :: kr, x :: xr -> if k then x :: keep_cols kr xr else keep_cols kr xr
  | _ -> []

let rec simplify (occs : occ list) (rows : row list) : occ list * row list =
  let rows = List.concat (List.map (fun (ps, bs, a) -> strip_row occs ps bs a) rows) in
  let n = List.length occs in
  let i = struct_col rows 0 n in
  if i >= 0 then begin
    let o = List.nth occs i in
    let tl = tuple_len rows i in
    if tl >= 0 then
      simplify
        (splice occs i (List.init tl (fun k -> child o (SNth k))))
        (List.map
           (fun (ps, bs, a) ->
             let nw = match List.nth ps i with KPTuple qs -> qs | _ -> List.init tl (fun _ -> KPWild) in
             (splice ps i nw, bs, a))
           rows)
    else begin
      let fields = List.sort_uniq compare (record_fields rows i) in
      simplify
        (splice occs i (List.map (fun f -> child o (SFld f)) fields))
        (List.map
           (fun (ps, bs, a) ->
             let nw =
               match List.nth ps i with
               | KPRecord fs ->
                 List.map (fun f -> match assoc_find f fs with Some q -> q | None -> KPWild) fields
               | _ -> List.map (fun _ -> KPWild) fields
             in
             (splice ps i nw, bs, a))
           rows)
    end
  end
  else begin
    let keep =
      List.init n (fun i -> List.exists (fun (ps, _, _) -> not (is_wild (List.nth ps i))) rows)
    in
    (keep_cols keep occs, List.map (fun (ps, bs, a) -> (keep_cols keep ps, bs, a)) rows)
  end

let count_refutable rows i =
  List.length (List.filter (fun (ps, _, _) -> not (is_wild (List.nth ps i))) rows)

let pick_col (rows : row list) =
  match rows with
  | [] -> -1
  | (ps0, _, _) :: _ ->
    let rec go i ps best bestn =
      match ps with
      | [] -> best
      | p :: tl ->
        if is_wild p then go (i + 1) tl best bestn
        else begin
          let k = count_refutable rows i in
          if k > bestn then go (i + 1) tl i k else go (i + 1) tl best bestn
        end
    in
    go 0 ps0 (-1) (-1)

let char_iv p = match p with KPChar x -> Some (x, x) | KPCharRange (x, y) -> Some (x, y) | _ -> None

let same_head p q =
  match (p, q) with
  | KPCon (_, a, _), KPCon (_, b, _) -> a = b
  | KPInt a, KPInt b -> a = b
  | KPStr a, KPStr b -> a = b
  | KPBool a, KPBool b -> a = b
  | KPChar a, KPChar b -> a = b
  | KPCharRange (a, b), KPCharRange (c, d) -> a = c && b = d
  | _ -> false

let clash p q =
  (not (same_head p q))
  && match (char_iv p, char_iv q) with Some (a, b), Some (c, d) -> a <= d && c <= b | _ -> false

(* (dilim, kalan): dilim, başları birbiriyle çakışmayan (aynı ya da ayrık) ilk satırlardır *)
let split_seg (rows : row list) col =
  let rec go seen rows acc =
    match rows with
    | [] -> (List.rev acc, [])
    | ((ps, _, _) as r) :: tl ->
      let h = List.nth ps col in
      if (not (is_wild h)) && List.exists (clash h) seen then (List.rev acc, rows)
      else go (if is_wild h then seen else h :: seen) tl (r :: acc)
  in
  go [] rows []

let distinct_heads (seg : row list) col =
  List.fold_left
    (fun acc (ps, _, _) ->
      let h = List.nth ps col in
      if is_wild h || List.exists (same_head h) acc then acc else acc @ [ h ])
    [] seg

(* [h] başı için uzmanlaşmış matris. Yapıcıda sütun, argüman sütununa (varsa) dönüşür; sabitte sütun yerinde kalır
   (eşleşen satırlarda joker olur; kalan satırlardaki çakışabilir desenler için). *)
let spec_rows (occs : occ list) col (o : occ) (seg : row list) (rest : row list) h : occ list * row list =
  match h with
  | KPCon (_, t, _) ->
    let has_arg =
      List.exists
        (fun (ps, _, _) -> match List.nth ps col with KPCon (_, t', Some _) -> t' = t | _ -> false)
        seg
    in
    let occs' = splice occs col (if has_arg then [ child o SArg ] else []) in
    let rows' =
      List.concat
        (List.map
           (fun (ps, bs, a) ->
             match List.nth ps col with
             | KPCon (_, t', sub) ->
               if t' = t then
                 [ (splice ps col (match sub with Some s -> [ s ] | None -> if has_arg then [ KPWild ] else []), bs, a) ]
               else []
             | _ -> [ (splice ps col (if has_arg then [ KPWild ] else []), bs, a) ])
           seg)
    in
    (occs', rows')
  | _ ->
    let rows' =
      List.concat
        (List.map
           (fun (ps, bs, a) ->
             let p = List.nth ps col in
             if is_wild p then [ (ps, bs, a) ]
             else if same_head p h then [ (splice ps col [ KPWild ], bs, a) ]
             else [])
           seg)
      @ rest
    in
    (occs, rows')

let default_rows (seg : row list) (rest : row list) col =
  List.filter (fun (ps, _, _) -> is_wild (List.nth ps col)) seg @ rest

let test_ins h =
  match h with
  | KPCon (_, t, _) -> IPTag (t, 0)
  | KPInt n -> IPInt (n, 0)
  | KPStr s -> IPStr (s, 0)
  | KPChar x -> IPChar (x, 0)
  | KPCharRange (x, y) -> IPCharRange (x, y, 0)
  | KPBool b -> IPBool (b, 0)
  | _ -> raise (Runtime_error "iç hata: bytecode: sınanamayan desen başı")

(* Konumdaki değeri yığına koyar; yığına eklenen değer sayısını (yol boyunca demet/alan adımı + 1) döner. *)
let push_path c ((r, st) : occ) : int =
  ignore (emit c (ILocal r));
  adj c 1;
  List.fold_left
    (fun g s ->
      match s with
      | SArg -> ignore (emit c IPArg); g
      | SNth i -> ignore (emit c (IPNth i)); adj c 1; g + 1
      | SFld i -> ignore (emit c (IPField i)); adj c 1; g + 1)
    1 st

let rec split_last l =
  match l with
  | [ x ] -> ([], x)
  | x :: r -> let a, b = split_last r in (x :: a, b)
  | [] -> raise (Runtime_error "iç hata: bytecode: boş yol")

(* Bağlamaları yuvalara yazar; aynı ebeveynin demet/alan çocukları tek ebeveyn yüklemesini paylaşır. [bs] ters sırada. *)
let emit_binds c slot0 (bs : (int * occ) list) =
  let drop g = if g > 0 then begin ignore (emit c (IDrop g)); adj c (-g) end in
  let rec go bs =
    match bs with
    | [] -> ()
    | (j, (r, st)) :: tl -> (
      match st with
      | [] ->
        ignore (emit c (ILocal r));
        adj c 1;
        ignore (emit c (IStoreSlot (slot0 + j)));
        adj c (-1);
        go tl
      | _ -> (
        let pre, last = split_last st in
        match last with
        | SArg ->
          let g = push_path c (r, pre) in
          ignore (emit c (IPArgStore (slot0 + j)));
          adj c (-1);
          drop (g - 1);
          go tl
        | _ ->
          let g = push_path c (r, pre) in
          let member (_, (r2, st2)) =
            r2 = r
            && st2 <> []
            &&
            let p2, l2 = split_last st2 in
            p2 = pre && match l2 with SArg -> false | _ -> true
          in
          List.iter
            (fun ((j2, (_, st2)) as b) ->
              if member b then begin
                let _, l2 = split_last st2 in
                match l2 with
                | SNth i -> ignore (emit c (IPNthStore (i, slot0 + j2)))
                | SFld i -> ignore (emit c (IPFieldStore (i, slot0 + j2)))
                | SArg -> ()
              end)
            bs;
          drop g;
          go (List.filter (fun b -> not (member b)) bs)))
  in
  go (List.rev bs)

type mctx = {
  mc : ctx;
  msc : loc list;
  mtail : bool;
  marms : karm array;
  mscr : int; (* kol değişkeni yuvalarının tabanı *)
  mbase : int; (* ayrılmış yuvalardan sonraki derinlik: her düğüme bu derinlikle girilir *)
  mslide : int;
  mdry : bool; (* kuru geçiş: yalnızca her kola kaç yaprağın ulaştığı sayılır, kod üretilmez *)
  mcnt : int array;
  mshared : bool array; (* birden çok yaprağa ulaşan kolun gövdesi ağacın ardında, ileri atlamayla *)
  mpend : (int * int) list ref; (* (atlama komutu, kol) *)
  mends : int list ref;
  mfails : int list ref;
}

let rec comp (c : ctx) (sc : loc list) (tail : bool) (e : kexpr) : unit =
  let leaf () = if tail then ignore (emit c IRet) in
  match e with
  | KConst v -> ignore (emit c (IConst v)); adj c 1; leaf ()
  | KLocal i -> emit_loc c (read_loc sc i); leaf ()
  | KGlobal s -> ignore (emit c (IGlobal s)); adj c 1; leaf ()
  | KCon0 (cn, t) -> ignore (emit c (IConst (VCon (cn, t, None)))); adj c 1; leaf ()
  | KConFn (cn, t) -> ignore (emit c (IConst (VConFn (cn, t)))); adj c 1; leaf ()
  | KConApp (cn, t, a) ->
    comp c sc false a;
    ignore (emit c (ICon (cn, t)));
    leaf ()
  | KTuple es ->
    Array.iter (comp c sc false) es;
    ignore (emit c (ITuple (Array.length es)));
    adj c (1 - Array.length es);
    leaf ()
  | KFun _ ->
    comp_closure c sc e;
    leaf ()
  | KApp _ when (let f, args = spine e [] in List.length args >= 2 && List.length args <= 4 && simple_opd sc f <> None) ->
    let f, args = spine e [] in
    let o = match simple_opd sc f with Some o -> o | None -> assert false in
    let n = List.length args in
    List.iter (comp c sc false) args;
    adj c (1 - n);
    if tail then begin
      ignore (emit c (ITailCallN (n, o)));
      ignore (emit c IRet)
    end
    else ignore (emit c (ICallN (n, o)))
  | KApp (f, a) -> (
    match simple_opd sc f with
    | Some o ->
      comp c sc false a;
      if tail then begin
        ignore (emit c (ITailCallO o));
        ignore (emit c IRet)
      end
      else ignore (emit c (ICallO o))
    | None ->
      comp c sc false f;
      comp c sc false a;
      if tail then begin
        ignore (emit c ITailCall);
        ignore (emit c IRet)
      end
      else begin
        ignore (emit c ICall);
        adj c (-1)
      end)
  | KPrim1 (p, a) ->
    comp c sc false a;
    ignore (emit c (IPrim1 p));
    leaf ()
  | KPrim2 (p, a, b) ->
    let op = arith_op p in
    if op >= 0 then begin
      let oa, ob, nstk = operands c sc a b in
      ignore (emit c (IArithO (op, p, oa, ob)));
      adj c (1 - nstk)
    end
    else begin
      comp c sc false a;
      comp c sc false b;
      ignore (emit c (IPrim2 p));
      adj c (-1)
    end;
    leaf ()
  | KLet (a, b) ->
    comp c sc false a;
    let slot = c.d - 1 in
    comp c (LSlot slot :: sc) tail b;
    if not tail then begin
      ignore (emit c (ISlide 1));
      adj c (-1)
    end
  | KLetRec (rs, b) ->
    let n = List.length rs in
    let d0 = c.d in
    (* kapanışlar yığına sırayla konur; ilki en dipte *)
    let sc' =
      List.fold_left (fun s k -> LSlot (d0 + k) :: s) sc (List.init n (fun k -> k))
    in
    let specs =
      List.map
        (function
          | KFun _ as f -> closure_parts sc' f
          | _ -> raise (Runtime_error "iç hata: let rec sağ tarafı fonksiyon değil"))
        rs
    in
    ignore (emit c (IMkRec (Array.of_list specs)));
    adj c n;
    comp c sc' tail b;
    if not tail then begin
      ignore (emit c (ISlide n));
      adj c (-n)
    end
  | KIf (cd, t, f) ->
    let jmp_ctor =
      match cd with
      | KPrim2 (p, a, b) when arith_op p >= 3 ->
        let oa, ob, nstk = operands c sc a b in
        adj c (-nstk);
        let op = arith_op p in
        fun t -> IJmpCmpO (op, p, oa, ob, t)
      | _ ->
        comp c sc false cd;
        adj c (-1);
        fun t -> IJmpNot t
    in
    let jn = emit c (jmp_ctor 0) in
    let d0 = c.d in
    comp c sc tail t;
    if tail then begin
      patch c jn (jmp_ctor (here c));
      c.d <- d0;
      comp c sc tail f
    end
    else begin
      let je = emit c (IJmp 0) in
      patch c jn (jmp_ctor (here c));
      c.d <- d0;
      comp c sc tail f;
      patch c je (IJmp (here c))
    end
  | KSeq (a, b) ->
    comp c sc false a;
    ignore (emit c IPop);
    adj c (-1);
    comp c sc tail b
  | KRecord (names, es) ->
    Array.iter (comp c sc false) es;
    ignore (emit c (IRecord names));
    adj c (1 - Array.length es);
    leaf ()
  | KField (r, i) ->
    comp c sc false r;
    ignore (emit c (IField i));
    leaf ()
  | KSetField (r, i, v) ->
    comp c sc false r;
    comp c sc false v;
    ignore (emit c (ISetField i));
    adj c (-1);
    leaf ()
  | KWith (r, fs) ->
    comp c sc false r;
    ignore (emit c IWithCopy);
    List.iter
      (fun (i, x) ->
        comp c sc false x;
        ignore (emit c (IWithSet i));
        adj c (-1))
      fs;
    leaf ()
  | KMatch (KTuple es, arms, msg) when multi_ok (Array.length es) arms ->
    comp_multi c sc tail es arms msg
  | KMatch (s, arms, msg) ->
    comp c sc false s;
    comp_arms c sc tail arms ~hidden:0 ~fail:(IFail msg)
  | KTry (b, arms) ->
    let d0 = c.d in
    let it = emit c (ITry 0) in
    comp c sc false b;
    ignore (emit c IPopTry);
    let je =
      if tail then begin
        ignore (emit c IRet);
        None
      end
      else Some (emit c (IJmp 0))
    in
    patch c it (ITry (here c));
    (* işleyici: VM yığına [işaret; istisna değeri] koyar *)
    c.d <- d0 + 2;
    if c.d > c.maxd then c.maxd <- c.d;
    comp_arms c sc tail arms ~hidden:1 ~fail:IReraise;
    (match je with Some j -> patch c j (IJmp (here c)) | None -> ())

(* Tepede eşleştirilecek değer var (derinlik d0+1 sonrası). Kollar sırayla denenir.
   [hidden]: değerin altındaki gizli yuva sayısı (try işaretçisi). *)
(* İki operandı hazırlar: basit olanlar doğrudan okunur, diğerleri yığına itilir. *)
and operands c sc a b : opd * opd * int =
  let sa = simple_opd sc a and sb = simple_opd sc b in
  let oa = match sa with Some o -> o | None -> comp c sc false a; OStk in
  let ob = match sb with Some o -> o | None -> comp c sc false b; OStk in
  (oa, ob, (if Option.is_none sa then 1 else 0) + if Option.is_none sb then 1 else 0)

(* Demetsiz çoklu eşleme: `match a, b with ...` (2..4 bileşen; her kol bir bileşen sayısı kadar
   demet deseni ya da `_`). Bileşenler soldan sağa yığına değerlendirilir (KTuple ile aynı sıra), demet ayrılmaz;
   her bileşen karar ağacında ayrı bir sütundur (kök konumu = bileşenin yığın yuvası). *)
and multi_ok n (arms : karm list) =
  n >= 2 && n <= 4
  && List.for_all
       (fun (a : karm) ->
         match a.kpat with KPTuple ps -> List.length ps = n | KPWild -> true | _ -> false)
       arms

and arm_scope (m : mctx) k =
  let nv = m.marms.(k).nvars in
  List.fold_left (fun s j -> LSlot (m.mscr + j) :: s) m.msc (List.init nv (fun j -> j))

(* Kol gövdesi: sonuç bir değerdir; kuyruk değilse tek değere indirilip sona atlanır. *)
and emit_body (m : mctx) k =
  let c = m.mc in
  c.d <- m.mbase;
  comp c (arm_scope m k) m.mtail m.marms.(k).kbody;
  if not m.mtail then begin
    ignore (emit c (ISlide m.mslide));
    m.mends := emit c (IJmp 0) :: !(m.mends)
  end

(* Tek yaprağa ulaşan kolun gövdesi yaprakta satır içi derlenir; çok yaprağa ulaşanlara ileri atlanır
   (geri atlama yoktur: yerel kod ve Atac VM'i yalnızca ileri atlamaları destekler). *)
and body_of (m : mctx) k =
  if m.mdry then m.mcnt.(k) <- m.mcnt.(k) + 1
  else if m.mshared.(k) then m.mpend := (emit m.mc (IJmp 0), k) :: !(m.mpend)
  else emit_body m k

and leaf (m : mctx) occs (rows : row list) bs a0 =
  let c = m.mc in
  if not m.mdry then emit_binds c m.mscr bs;
  match m.marms.(a0).kguard with
  | None -> body_of m a0
  | Some g ->
    let j =
      if m.mdry then -1
      else begin
        comp c (arm_scope m a0) false g;
        let j = emit c (IJmpNot 0) in
        adj c (-1);
        j
      end
    in
    body_of m a0;
    if not m.mdry then patch c j (IJmpNot (here c));
    cm m occs (List.filter (fun (_, _, a) -> a <> a0) rows)

and cm (m : mctx) (occs : occ list) (rows : row list) : unit =
  let c = m.mc in
  c.d <- m.mbase;
  let occs, rows = simplify occs rows in
  match rows with
  | [] -> m.mfails := emit c (IJmp 0) :: !(m.mfails)
  | (ps0, bs0, a0) :: _ ->
    if List.for_all is_wild ps0 then leaf m occs rows bs0 a0 else node m occs rows (pick_col rows)

and node (m : mctx) occs (rows : row list) col =
  let c = m.mc in
  let o = List.nth occs col in
  let seg, rest = split_seg rows col in
  let hs = distinct_heads seg col in
  let g = push_path c o in
  let specs = List.map (fun h -> spec_rows occs col o seg rest h) hs in
  let drows = default_rows seg rest col in
  let drop_stub () =
    c.d <- m.mbase;
    ignore (emit c (IDrop g))
  in
  let tags = List.filter_map (fun h -> match h with KPCon (_, t, _) -> Some t | _ -> None) hs in
  let use_switch = List.length tags >= 3 && List.for_all (fun t -> t >= 0 && t < 256) tags in
  if use_switch then begin
    let sw = emit c (ISwitch ([||], 0)) in
    let addrs = ref [] in
    List.iter
      (fun (occs', rows') ->
        addrs := here c :: !addrs;
        drop_stub ();
        cm m occs' rows')
      specs;
    let def = here c in
    drop_stub ();
    cm m occs drows;
    let tbl_l = List.combine tags (List.rev !addrs) in
    let maxt = List.fold_left max 0 tags in
    let tbl =
      Array.init (maxt + 1) (fun t -> match assoc_find t tbl_l with Some a -> a | None -> def)
    in
    patch c sw (ISwitch (tbl, def))
  end
  else begin
    List.iter2
      (fun h (occs', rows') ->
        let ti = emit c (test_ins h) in
        drop_stub ();
        cm m occs' rows';
        retarget c ti (here c))
      hs specs;
    drop_stub ();
    cm m occs drows
  end

and match_ctx c sc tail (arms : karm list) ~mscr ~nvals ~hidden : mctx =
  let arms_a = Array.of_list arms in
  let maxnv = Array.fold_left (fun mx (a : karm) -> max mx a.nvars) 0 arms_a in
  if maxnv > 0 then begin
    ignore (emit c (IReserve maxnv));
    adj c maxnv
  end;
  {
    mc = c;
    msc = sc;
    mtail = tail;
    marms = arms_a;
    mscr;
    mbase = c.d;
    mslide = maxnv + nvals + hidden;
    mdry = false;
    mcnt = Array.make (Array.length arms_a) 0;
    mshared = Array.make (Array.length arms_a) false;
    mpend = ref [];
    mends = ref [];
    mfails = ref [];
  }

(* Kuru geçiş (kol başına yaprak sayısı), ardından gerçek derleme, ortak gövdeler ve hata komutu. *)
and match_run (m : mctx) occs rows fail_ins =
  let c = m.mc in
  let dry = { m with mc = new_ctx (); mdry = true; mpend = ref []; mends = ref []; mfails = ref [] } in
  cm dry occs rows;
  Array.iteri (fun k n -> m.mshared.(k) <- n > 1) dry.mcnt;
  cm m occs rows;
  let lbl = Array.make (Array.length m.marms) 0 in
  Array.iteri
    (fun k sh ->
      if sh then begin
        lbl.(k) <- here c;
        emit_body m k
      end)
    m.mshared;
  List.iter (fun (j, k) -> patch c j (IJmp lbl.(k))) !(m.mpend);
  let fail_pc = here c in
  List.iter (fun j -> patch c j (IJmp fail_pc)) !(m.mfails);
  (match fail_ins with
   | IReraise -> if m.mbase > m.mscr then ignore (emit c (IDrop (m.mbase - m.mscr)))
   | _ -> ());
  ignore (emit c fail_ins);
  List.iter (fun j -> patch c j (IJmp (here c))) !(m.mends)

and comp_multi c sc tail es (arms : karm list) msg =
  let n = Array.length es in
  Array.iter (comp c sc false) es;
  let d_scr = c.d in
  let base = d_scr - n in
  let m = match_ctx c sc tail arms ~mscr:d_scr ~nvals:n ~hidden:0 in
  let rows =
    List.mapi
      (fun k (a : karm) ->
        ((match a.kpat with KPTuple ps -> ps | _ -> List.init n (fun _ -> KPWild)), [], k))
      arms
  in
  match_run m (List.init n (fun i -> (base + i, []))) rows (IFail msg);
  c.d <- d_scr - n + 1;
  if c.d > c.maxd then c.maxd <- c.d

and comp_arms c sc tail (arms : karm list) ~hidden ~fail =
  let d_scr = c.d in
  (* c.d: tarayıcı değer dahil *)
  let m = match_ctx c sc tail arms ~mscr:d_scr ~nvals:1 ~hidden in
  match_run m [ (d_scr - 1, []) ] (List.mapi (fun k (a : karm) -> ([ a.kpat ], [], k)) arms) fail;
  (* sonuç: tarayıcı değer ve gizli yuvalar yerine tek değer *)
  c.d <- d_scr - 1 - hidden + 1;
  if c.d > c.maxd then c.maxd <- c.d

(* Fonksiyon gövdesini ayrı kod birimi olarak derler; yakalama belirtimlerini döner. *)
and closure_parts (sc : loc list) (fn : kexpr) : code * loc array =
  (* iç içe KFun zincirini (en çok 4) tek çok parametreli kod birimine topla *)
  let rec peel k e = match e with KFun b when k < 4 -> peel (k + 1) b | _ -> (k, e) in
  let k, body = match fn with KFun b -> peel 1 b | _ -> assert false in
  let fvs = free_locals body k in
  let fva = Array.of_list fvs in
  let pos = Hashtbl.create 8 in
  Array.iteri (fun j i -> Hashtbl.replace pos i j) fva;
  let caps = Array.map (fun i -> read_loc sc i) fva in
  let outer =
    List.mapi
      (fun i _ -> match Hashtbl.find_opt pos i with Some j -> LCap j | None -> LDead)
      sc
  in
  let params = List.init k (fun j -> LSlot j) in
  let inner_sc = List.rev_append params outer in
  let c = new_ctx () in
  c.d <- k;
  c.maxd <- k;
  comp c inner_sc true body;
  let d = finish ~nparams:k c "fun" in
  if k > 1 then begin
    let m = Array.length caps in
    let mk instrs = { instrs; maxstack = 4; cname = "wrap"; nparams = 1; wrap = None } in
    (* W_k: son argüman geldi, doğrudan koda gir; W_j (2 <= j < k): bir argüman daha topla *)
    let rec chain j =
      if j = k then mk [| IEnterDirect (d, k, m) |]
      else mk [| IPap (chain (j + 1)); IRet |]
    in
    d.wrap <- Some (chain 2)
  end;
  (d, caps)

and comp_closure c sc fn =
  let code, caps = closure_parts sc fn in
  ignore (emit c (IClosure (code, caps)));
  adj c 1

(* Üst düzey ifade: parametresiz kod birimi (yığında 0 yuva, derinlik 0 → 1 uyumu için). *)
let compile_toplevel (e : kexpr) : code =
  let c = new_ctx () in
  c.d <- 0;
  c.maxd <- 1;
  comp c [] true e;
  finish c "top"

(* ---------------------------------------------------------------- yazdırıcı *)

let rec pp_code ?(indent = "") (code : code) : string =
  let b = Buffer.create 256 in
  let opd_s = function
    | OStk -> "stk" | OLoc k -> Printf.sprintf "s%d" k | OCap k -> Printf.sprintf "c%d" k
    | OGlobal g -> "@" ^ (!global_names).(g)
    | OConst v -> Format.asprintf "%a" pp_const v
  in
  let loc_s = function LSlot k -> Printf.sprintf "s%d" k | LCap k -> Printf.sprintf "c%d" k | LDead -> "_" in
  Array.iteri
    (fun i ins ->
      let s =
        match ins with
        | IConst v -> Format.asprintf "const %a" pp_const v
        | ILocal k -> Printf.sprintf "local %d" k
        | ICap k -> Printf.sprintf "cap %d" k
        | IGlobal g -> Printf.sprintf "global %s" (!global_names).(g)
        | IPop -> "pop"
        | ISlide n -> Printf.sprintf "slide %d" n
        | IDrop n -> Printf.sprintf "drop %d" n
        | ICon (c, _) -> Printf.sprintf "con %s" (name c)
        | ITuple n -> Printf.sprintf "tuple %d" n
        | IClosure (cd, caps) ->
          Printf.sprintf "closure [%s]\n%s" (String.concat " " (List.map loc_s (Array.to_list caps)))
            (pp_code ~indent:(indent ^ "      ") cd)
        | IMkRec arr ->
          "mkrec\n"
          ^ String.concat "\n"
              (List.map
                 (fun (cd, caps) ->
                   Printf.sprintf "%s    [%s]\n%s" indent
                     (String.concat " " (List.map loc_s (Array.to_list caps)))
                     (pp_code ~indent:(indent ^ "      ") cd))
                 (Array.to_list arr))
        | ICall -> "call"
        | ITailCall -> "tailcall"
        | IRet -> "ret"
        | IPrim1 p -> Printf.sprintf "prim1 %s" p.pname
        | IPrim2 p -> Printf.sprintf "prim2 %s" p.pname
        | IArithO (_, p, a, b) -> Printf.sprintf "arith %s %s %s" p.pname (opd_s a) (opd_s b)
        | IJmpCmpO (_, p, a, b, t) ->
          Printf.sprintf "jmpnot-%s %s %s -> %d" p.pname (opd_s a) (opd_s b) t
        | IPap cd -> Printf.sprintf "pap %s" cd.cname
        | IEnterDirect (_, k, m) -> Printf.sprintf "enter-direct k=%d caps=%d" k m
        | ICallN (n, o) -> Printf.sprintf "calln %d %s" n (opd_s o)
        | ITailCallN (n, o) -> Printf.sprintf "tailcalln %d %s" n (opd_s o)
        | ICallO o -> Printf.sprintf "call %s" (opd_s o)
        | ITailCallO o -> Printf.sprintf "tailcall %s" (opd_s o)
        | IJmp t -> Printf.sprintf "jmp %d" t
        | IJmpNot t -> Printf.sprintf "jmpnot %d" t
        | IRecord ns -> Printf.sprintf "record/%d" (Array.length ns)
        | IField k -> Printf.sprintf "field %d" k
        | ISetField k -> Printf.sprintf "setfield %d" k
        | IWithCopy -> "withcopy"
        | IWithSet k -> Printf.sprintf "withset %d" k
        | IMatch (p, n, t, _) ->
          Format.asprintf "match %a /%d else %d" pp_pat p n t
        | ISwitch (tbl, d) ->
          Printf.sprintf "switch [%s] default %d"
            (String.concat " " (List.map string_of_int (Array.to_list tbl))) d
        | IReserve n -> Printf.sprintf "reserve %d" n
        | IStoreSlot k -> Printf.sprintf "store s%d" k
        | IDup -> "dup"
        | IPTag (t, f) -> Printf.sprintf "ptag %d else %d" t f
        | IPArg -> "parg"
        | IPArgStore k -> Printf.sprintf "pargstore s%d" k
        | IPNthStore (i, k) -> Printf.sprintf "pnthstore %d s%d" i k
        | IPFieldStore (i, k) -> Printf.sprintf "pfieldstore %d s%d" i k
        | IPNth i -> Printf.sprintf "pnth %d" i
        | IPField i -> Printf.sprintf "pfield %d" i
        | IPInt (n, f) -> Printf.sprintf "pint %d else %d" n f
        | IPStr (x, f) -> Printf.sprintf "pstr %S else %d" x f
        | IPChar (x, f) -> Printf.sprintf "pchar %d else %d" x f
        | IPCharRange (x, y, f) -> Printf.sprintf "pcharrange %d %d else %d" x y f
        | IPBool (x, f) -> Printf.sprintf "pbool %b else %d" x f
        | IFail m -> Printf.sprintf "fail %S" m
        | ITry h -> Printf.sprintf "try handler=%d" h
        | IPopTry -> "poptry"
        | IReraise -> "reraise"
      in
      Buffer.add_string b (Printf.sprintf "%s%3d  %s\n" indent i s))
    code.instrs;
  Buffer.contents b
