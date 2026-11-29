(* Modül sistemi: yüzey AST -> düz AST.

   Modüller, tip denetiminden önce "açılır" (elaboration):
     - `module M = struct let f = ... end`  =>  `let M.f = ...` (nitelikli düz isimler)
     - `open M`, `let open M in e`          =>  isim çözümü ortamı genişler
     - `module L = M`                        =>  takma ad (aynı modül)
     - `module F (X : S) = body`             =>  functor tanımı (gövde saklanır)
     - `module N = F(M)`                     =>  gövde, X yerine M ile N adı altında yeniden açılır
     - imzalar (`sig ... end`)               =>  dışa açılan adları süzer, soyut tiplerin
                                                 yapıcı/alanlarını gizler, `val` tiplerini denetler

   Böylece Types/Exhaust/Desugar/Eval modülleri hiç görmez. Her tanımın mutlak adı
   `Yol.ad` biçimindedir (örn. `List.map`, `Set.Make.add`); kök düzeyde ön ek yoktur. *)

open Syntax
module SM = Map.Make (String)
module SS = Set.Make (String)

let merr msg pos = raise (Compile_error (msg, pos))

(* ---------------------------------------------------------------- bilgi tabloları *)

type minfo = {
  mutable vals : (string * string) list; (* yalın ad -> mutlak ad *)
  mutable ctors : (string * string) list;
  mutable types : (string * string) list;
  mutable fields : (string * string) list;
  mutable mods : (string * string) list; (* alt modül adı -> mutlak yol *)
  mutable tctors : (string * string list) list; (* tip -> yapıcılar (yalın) *)
  mutable tfields : (string * string list) list; (* tip -> alanlar (yalın) *)
}

let new_minfo () =
  { vals = []; ctors = []; types = []; fields = []; mods = []; tctors = []; tfields = [] }

let copy_minfo m = { m with vals = m.vals }

let registry : (string, minfo) Hashtbl.t = Hashtbl.create 32

(* Yerleşiklerden doğan modüller (`String`, `Char`, ...): `module String = struct ... end` bunları değiştirmez, genişletir *)
let prim_mods : (string, unit) Hashtbl.t = Hashtbl.create 8

type env = {
  v : string SM.t;
  c : string SM.t;
  t : string SM.t;
  f : string SM.t;
  m : string SM.t; (* modül adı -> mutlak yol *)
  mt : (sigexpr * env * int) SM.t; (* modül tipi -> (imza, tanım ortamı, bildirim no) *)
  fn : functor_def SM.t;
  pv : pksig SM.t;
    (* paket tipi bilinen değişkenler (yerel ad ya da mutlak ad -> imza): imzasız `(val e)` için *)
}

and functor_def = {
  params : (string * sigexpr option) list;
  fbody : modexpr;
  fenv : env;
}

let empty_env =
  { v = SM.empty; c = SM.empty; t = SM.empty; f = SM.empty; m = SM.empty;
    mt = SM.empty; fn = SM.empty; pv = SM.empty }

(* modül tipi bildirimlerine verilen sıra numarası: aynı adlı farklı bildirimleri ayırır *)
let mt_ctr = ref 0

(* Modül içinde tanımlanan functor'lar (`Map.Make`) mutlak adla burada da tutulur; `Map.Make(Int)` böyle çözülür *)
let glob_fn : (string, functor_def) Hashtbl.t = Hashtbl.create 8

let root_env = ref empty_env
let root_mi = new_minfo ()

let assoc_set l k v = (k, v) :: List.remove_assoc k l

(* ---------------------------------------------------------------- isim çözümü *)

let is_qualified s =
  String.length s > 0 && s.[0] >= 'A' && s.[0] <= 'Z' && String.contains s '.'

let rec follow abs = function
  | [] -> Some abs
  | x :: rest -> (
    match Hashtbl.find_opt registry abs with
    | None -> None
    | Some mi -> (
      match List.assoc_opt x mi.mods with
      | Some a -> follow a rest
      | None -> None))

let resolve_modpath env (path : string) : string option =
  match String.split_on_char '.' path with
  | [] -> None
  | h :: rest -> (
    match SM.find_opt h env.m with None -> None | Some abs -> follow abs rest)

let resolve env (map : env -> string SM.t) (sel : minfo -> (string * string) list)
    (s : string) pos : string =
  if not (is_qualified s) then
    match SM.find_opt s (map env) with Some a -> a | None -> s
  else begin
    let i = String.rindex s '.' in
    let pre = String.sub s 0 i in
    let last = String.sub s (i + 1) (String.length s - i - 1) in
    match resolve_modpath env pre with
    | None -> s
    | Some abs -> (
      match Hashtbl.find_opt registry abs with
      | None -> s
      | Some mi -> (
        match List.assoc_opt last (sel mi) with
        | Some a -> a
        | None ->
          merr (Printf.sprintf "`%s` modülünde `%s` tanımlı değil" pre last) pos))
  end

let res_v env s pos = resolve env (fun e -> e.v) (fun m -> m.vals) s pos
let res_c env s pos = resolve env (fun e -> e.c) (fun m -> m.ctors) s pos
let res_t env s pos = resolve env (fun e -> e.t) (fun m -> m.types) s pos
let res_f env s pos = resolve env (fun e -> e.f) (fun m -> m.fields) s pos

let open_env env (mi : minfo) : env =
  let add m l = List.fold_left (fun acc (k, a) -> SM.add k a acc) m (List.rev l) in
  { env with
    v = add env.v mi.vals;
    c = add env.c mi.ctors;
    t = add env.t mi.types;
    f = add env.f mi.fields;
    m = add env.m mi.mods }

let find_module env path pos : minfo * string =
  match resolve_modpath env path with
  | None -> merr (Printf.sprintf "`%s` adlı modül tanımlı değil" path) pos
  | Some abs -> (
    match Hashtbl.find_opt registry abs with
    | Some mi -> (mi, abs)
    | None -> merr (Printf.sprintf "`%s` adlı modül tanımlı değil" path) pos)

(* ---------------------------------------------------------------- desen yardımcıları *)

let rec pat_vars = function
  | PWild | PInt _ | PStr _ | PChar _ | PCharRange _ | PBool _ | PUnit -> []
  | PVar x -> [ name x ]
  | PTuple ps -> List.concat_map pat_vars ps
  | PCon (_, Some p, _) -> pat_vars p
  | PCon (_, None, _) -> []
  | PAnnot (p, _) -> pat_vars p
  | PAs (p, x) -> pat_vars p @ [ name x ]
  | POr (a, b) -> pat_vars a @ List.filter (fun x -> not (List.mem x (pat_vars a))) (pat_vars b)
  | PRecord (fs, _) -> List.concat_map (fun (_, p) -> pat_vars p) fs

let rec map_pat_vars f = function
  | PVar x -> PVar (f x)
  | PTuple ps -> PTuple (List.map (map_pat_vars f) ps)
  | PCon (c, a, p) -> PCon (c, Option.map (map_pat_vars f) a, p)
  | PAnnot (p, t) -> PAnnot (map_pat_vars f p, t)
  | PAs (p, x) -> PAs (map_pat_vars f p, f x)
  | POr (a, b) -> POr (map_pat_vars f a, map_pat_vars f b)
  | PRecord (fs, p) -> PRecord (List.map (fun (n, q) -> (n, map_pat_vars f q)) fs, p)
  | p -> p

type pkg = {
  pname : string; (* `(module S)` *)
  pctor : string;
  pvals : (string * texpr) list; (* val adı, tipi (soyut tipler değişken, takma adlar açılmış) *)
  pabs : string list; (* soyut tip adları *)
  palias : (string * string list * texpr) list; (* takma ad tipleri: ad, parametreler, gövde *)
  pcast : bool; (* parametreli soyut tip var: paketlerken değerler `%magic` (= `Obj.magic`) ile verilir *)
  pmods : string list; (* alt modül yolları (`Sub`, `Sub.Inner`); pvals/palias adları `Sub.f` biçiminde düz yazılır *)
}

(* Paket istisnaları: paketin değerleri arasında bir yapıcı-işlev (`E%mk : 'a -> exn`; argümansızsa
   `E%mk0 : exn`) ve eşleştirici (`E%mt : exn -> 'a option`) çifti olarak taşınır; kimlik paketlenen modüle aittir.
   Açılan modülde `X.E`, `X%N.E%mk` değişkenine çevrilir; desen olarak `match`/`function`/`try ... with`
   kollarının herhangi bir yerinde (iç içe, `|`, `as` içinde) olabilir: kol desenindeki her paket istisnası
   taze bir değişkenle (`%exN`) değiştirilir, eşleştirme koruma + gövdede `E%mt` ile yapılır (aşağıda `rn_arm`).
   Üretilen kod kullanıcıca gölgelenemeyen adlar kullanır: `%opt`/`%Some`/`%None`/`%unit`/`%U` ve `%magic`.
   Tablo: açılmış istisna mutlak adı -> argümanı var mı. *)
let pexn_tbl : (string * bool) list ref = ref []
let pkg_ctr = ref 0

let ends_with s suf =
  let n = String.length s and m = String.length suf in
  n >= m && String.sub s (n - m) m = suf

(* paket değer adının türü: 0 değer, 1 yapıcı-işlev, 2 argümansız yapıcı, 3 eşleştirici *)
let exn_kind f =
  if ends_with f "%mk" then 1 else if ends_with f "%mk0" then 2 else if ends_with f "%mt" then 3 else 0

let exn_base f k = String.sub f 0 (String.length f - if k = 2 then 4 else 3)

(* kol deseninden çıkarılan paket istisnası testi: değişken, istisna (mutlak ad), alt desen (zaten
   yeniden adlandırılmış), alt desendeki iç testler *)
type ptest = { xv : string; xn : string; xsub : pat; xts : ptest list; xpos : pos }

(* ---------------------------------------------------------------- yeniden adlandırma *)

(* Birinci sınıf modül paketleri: `(module S)` tipi ve `Pack`/`LetModVal` ifadeleri.
   Paket, imzadaki `val`ları saklayan GADT tarzı tek yapıcılı bir tiptir (soyut tipler
   varoluşsal tip değişkeni olur). Tip bildirimi ilk kullanımda [pending] ile öne eklenir. *)
let pkg_hook : (env -> string -> (string * string list * texpr) list -> pos -> string) ref =
  ref (fun _ n _ _ -> n)

let rec rn_texpr env te pos =
  match te with
  | TEVar _ -> te
  | TEPack (sp, cs) -> TECon (!pkg_hook env sp cs pos, [])
  | TECon ("%app", args) -> TECon ("%app", List.map (fun a -> rn_texpr env a pos) args)
  | TECon (n, args) when is_label_con n -> TECon (n, List.map (fun a -> rn_texpr env a pos) args)
  | TECon (n, args) -> TECon (res_t env n pos, List.map (fun a -> rn_texpr env a pos) args)
  | TEArrow (a, b) -> TEArrow (rn_texpr env a pos, rn_texpr env b pos)
  | TETuple ts -> TETuple (List.map (fun a -> rn_texpr env a pos) ts)

let rec prod_alts (l : (pat * ptest list) list list) : (pat list * ptest list) list =
  match l with
  | [] -> [ ([], []) ]
  | a :: rest ->
    let pr = prod_alts rest in
    List.concat_map (fun (p, t) -> List.map (fun (ps, ts) -> (p :: ps, t @ ts)) pr) a

(* Deseni yeniden adlandırır. Paket istisnası desenleri (allow açıkken) taze değişkenle değiştirilir ve
   testleri döner; paket istisnası içeren `|` desenleri alternatiflerine açılır (her biri ayrı kol olur). *)
let rec rn_pat_x allow env p : (pat * ptest list) list =
  match p with
  | PCon (c, _, pos) when String.length (name c) > 8 && String.sub (name c) 0 8 = "(module " ->
    merr "`(module M : S)` deseni yalnızca fonksiyon parametresi ya da `let` deseni olabilir" pos
  | PCon (c, a, pos) -> (
    let a' = Option.map (rn_pat_x allow env) a in
    let c' = res_c env (name c) pos in
    match List.assoc_opt c' !pexn_tbl with
    | None -> (
      match a' with
      | None -> [ (PCon (sym c', None, pos), []) ]
      | Some l -> List.map (fun (ap, t) -> (PCon (sym c', Some ap, pos), t)) l)
    | Some has_arg ->
      if not allow then
        merr
          (Printf.sprintf
             "paket istisnası `%s` yalnızca `match`/`function`/`try ... with` kollarının deseninde olabilir (üst düzey `let` deseninde olamaz)"
             (name c))
          pos;
      (match (has_arg, a) with
       | true, None ->
         merr (Printf.sprintf "`%s` istisnası bir argüman alır; `%s _` yazın" (name c) (name c)) pos
       | false, Some _ ->
         merr (Printf.sprintf "`%s` istisnasının argümanı yok" (name c)) pos
       | _ -> ());
      let subs = match a' with Some l -> l | None -> [ (PWild, []) ] in
      incr pkg_ctr;
      let v = "%ex" ^ string_of_int !pkg_ctr in
      List.map
        (fun (sp, st) ->
          (PVar (sym v), [ { xv = v; xn = c'; xsub = sp; xts = st; xpos = pos } ]))
        subs)
  | PRecord (fs, pos) ->
    let parts =
      List.map
        (fun (f, q) ->
          let qa = rn_pat_x allow env q in
          let f' = sym (res_f env (name f) pos) in
          (f', qa))
        fs
    in
    List.map
      (fun (l, t) -> (PRecord (List.map2 (fun (f', _) qp -> (f', qp)) parts l, pos), t))
      (prod_alts (List.map snd parts))
  | PTuple ps ->
    let parts = List.map (rn_pat_x allow env) ps in
    List.map (fun (l, t) -> (PTuple l, t)) (prod_alts parts)
  | PAnnot (q, te) ->
    let te' = rn_texpr env te no_pos in
    List.map (fun (qp, t) -> (PAnnot (qp, te'), t)) (rn_pat_x allow env q)
  | POr (a, b) -> (
    let bs = rn_pat_x allow env b in
    let as_ = rn_pat_x allow env a in
    match (as_, bs) with
    | [ (pa, []) ], [ (pb, []) ] -> [ (POr (pa, pb), []) ]
    | _ -> as_ @ bs)
  | PAs (q, x) -> List.map (fun (qp, t) -> (PAs (qp, x), t)) (rn_pat_x allow env q)
  | p -> [ (p, []) ]

(* Desen paket istisnası içeriyor mu? (`fun`/`let` deseni için: böyle desenler `match` koluna çevrilir) *)
let rec has_pkg_pat env p =
  match p with
  | PCon (c, _, _) when String.length (name c) > 8 && String.sub (name c) 0 8 = "(module " -> false
  | PCon (c, a, pos) ->
    List.mem_assoc (res_c env (name c) pos) !pexn_tbl
    || (match a with Some q -> has_pkg_pat env q | None -> false)
  | PRecord (fs, _) -> List.exists (fun (_, q) -> has_pkg_pat env q) fs
  | PTuple ps -> List.exists (has_pkg_pat env) ps
  | PAnnot (q, _) -> has_pkg_pat env q
  | PAs (q, _) -> has_pkg_pat env q
  | POr (a, b) -> has_pkg_pat env a || has_pkg_pat env b
  | _ -> false

(* üst düzey `let` deseni: paket istisnası olamaz, tek sonuç *)
let rn_pat env p =
  match rn_pat_x false env p with
  | [ (q, _) ] -> q
  | _ -> merr "iç hata: rn_pat" no_pos

(* Hiçbir zaman çalışmayan dal için sonsuz döngü ifadesi (`let rec %dv = fun _ -> %dv () in %dv ()`):
   kullanıcıca gölgelenebilen `raise` adına bağlı kalmaz. *)
let diverge pos =
  let f = sym "%dv" in
  let call () = mk (App (mk (Var f) pos, mk Unit pos)) pos in
  mk (LetRec ([ (f, mk (Fun (PWild, call ())) pos) ], call ())) pos

(* testleri iç içe `match` zincirine açar:
   `match E%mt v with %Some sub -> <iç testler / inner> | _ -> fail` *)
let rec nest_tests (tests : ptest list) (inner : expr) (fail : ptest -> expr) : expr =
  match tests with
  | [] -> inner
  | t :: rest ->
    let pos = t.xpos in
    mk
      (Match
         ( mk (App (mk (Var (sym (t.xn ^ "%mt"))) pos, mk (Var (sym t.xv)) pos)) pos,
           [ { pat = PCon (sym "%Some", Some t.xsub, pos); guard = None;
               body = nest_tests (t.xts @ rest) inner fail };
             { pat = PWild; guard = None; body = fail t } ] ))
      pos

let pack_hook : (env -> string -> pksig -> pos -> expr_desc) ref =
  ref (fun _ _ _ _ -> Unit)
let unpack_hook : (env -> string -> pkg -> pos -> env * pat) ref =
  ref (fun env _ _ _ -> (env, PWild))
let get_pkg_hook : (env -> pksig -> pos -> pkg) ref =
  ref (fun _ _ _ -> { pname = ""; pctor = ""; pvals = []; pabs = []; palias = []; pcast = false; pmods = [] })

(* Paket tipi yazımdan bilinen ifade: `(module M : S)`, `(e : (module S))` ya da paket tipi
   bilinen bir değişken. Bilinmiyorsa None. *)
let pkg_of_expr env (lo : SS.t) (e : expr) : pksig option =
  match e.e with
  | Pack (_, sg) -> Some sg
  | Annot (_, TEPack (sp, cs)) -> Some (sp, cs)
  | Var x ->
    let s = name x in
    let key = if SS.mem s lo then s else res_v env s e.pos in
    SM.find_opt key env.pv
  | _ -> None

(* Desen değişkenlerini bağlarken `pv` günceller: gölgelenenler silinir, tipi yazılanlar eklenir. *)
let pv_bind env (p : pat) (known : pksig option) : env =
  let pv = List.fold_left (fun m x -> SM.remove x m) env.pv (pat_vars p) in
  let pv =
    match (p, known) with
    | PVar x, Some sg -> SM.add (name x) sg pv
    | PAnnot (PVar x, TEPack (sp, cs)), _ -> SM.add (name x) (sp, cs) pv
    | _ -> pv
  in
  { env with pv }

(* `(val e : S)` imzası; yoksa paket tipi `e`nin yazımından çıkarılır *)
let pkg_sig_of env lo (e : expr) (sg : pksig option) pos : pksig =
  match sg with
  | Some sg -> sg
  | None -> (
    match pkg_of_expr env lo e with
    | Some sg -> sg
    | None ->
      merr
        "`(val e)` için paket tipi bilinmiyor; `(val e : S)` biçiminde imza yazın (paket tipi yalnızca `(module M : S)`, `(e : (module S))` ya da tipi yazılmış bir değişkenden çıkarılır)"
        pos)

let bind_names lo names = List.fold_left (fun s x -> SS.add x s) lo names

(* ---------------------------------------------------------------- Printf
   `Printf.sprintf "%d-%s" a b` (sabit biçim dizgisi) tip denetiminden önce
   `fun %pf1 %pf2 -> Printf.format_int "%d" %pf1 ++ "-" ++ Printf.fmt_s false 0 %pf2` biçiminde bir lambdaya açılır;
   argüman tiplerini Hindley-Milner kendiliğinden çıkarır. `Printf.printf` aynı, sonucu `print_string`e verir. *)
type fpiece =
  | FLit of string
  | FInt of string
  | FFloat of string
  | FStr of bool * int
  | FChr of bool * int
  | FBool of bool * int
  | FSq of bool * int           (* %S *)
  | FCq of bool * int           (* %C *)
  | FFq of bool * int           (* %F *)
  | FArr                        (* %a *)
  | FTee                        (* %t *)
  | FLong of bool * string * int * int * char   (* %ld/%Ld...: int64 mü, bayraklar, genişlik, duyarlık (-1 yok), dönüşüm *)
  | FStar of char * string * bool * int * bool * int * string
  | FAt of string * int * int   (* Format: @ yönergeleri (tür, n, o) *)
    (* yıldızlı: tür (i/f/s), bayraklar, genişlik yıldız mı, sabit genişlik (-1 yok), duyarlık yıldız mı, sabit duyarlık (-1 yok), dönüşüm *)

let printf_names =
  [ "Printf.sprintf"; "Printf.printf"; "Printf.eprintf"; "Printf.fprintf"; "Printf.bprintf";
    "Printf.ifprintf"; "Printf.ksprintf"; "Printf.kprintf"; "Printf.kfprintf"; "Printf.kbprintf";
    "Scanf.sscanf"; "Scanf.scanf"; "Scanf.bscanf";
    "Format.printf"; "Format.eprintf"; "Format.fprintf"; "Format.sprintf"; "Format.asprintf";
    "Format.ksprintf"; "Format.kasprintf"; "Format.kfprintf" ]

(* biçim dizgisinden önce gelen argüman sayısı *)
let printf_leads = function
  | "Printf.fprintf" | "Printf.bprintf" | "Printf.ifprintf" | "Printf.ksprintf" | "Printf.kprintf" -> 1
  | "Scanf.sscanf" | "Scanf.bscanf" | "Format.fprintf" | "Format.ksprintf" | "Format.kasprintf" -> 1
  | "Format.kfprintf" -> 2
  | "Printf.kfprintf" | "Printf.kbprintf" -> 2
  | _ -> 0

let parse_format ?(fmtmode = false) fmt pos : fpiece list =
  let n = String.length fmt in
  let pieces = ref [] in
  let lit = Buffer.create 16 in
  let flush () =
    if Buffer.length lit > 0 then begin
      pieces := FLit (Buffer.contents lit) :: !pieces;
      Buffer.clear lit
    end
  in
  let digits i =
    let j = ref i in
    while !j < n && fmt.[!j] >= '0' && fmt.[!j] <= '9' do incr j done;
    !j
  in
  let i = ref 0 in
  while !i < n do
    let c = fmt.[!i] in
    if c = '@' && fmtmode then begin
      incr i;
      let at k a b = flush (); pieces := FAt (k, a, b) :: !pieces in
      (* isteğe bağlı <...> içeriği *)
      let angle () =
        if !i < n && fmt.[!i] = '<' then begin
          match String.index_from_opt fmt !i '>' with
          | Some j -> let body = String.sub fmt (!i + 1) (j - !i - 1) in i := j + 1; Some body
          | None -> merr "Format: `@<` kapanmıyor" pos
        end else None
      in
      if !i >= n then Buffer.add_char lit '@'
      else begin
        let d = fmt.[!i] in
        incr i;
        match d with
        | '@' -> Buffer.add_char lit '@'
        | '%' -> Buffer.add_char lit '%'
        | ' ' -> at "brk" 1 0
        | ',' -> at "brk" 0 0
        | '.' -> at "nl" 0 0
        | '\n' -> at "fnl" 0 0
        | '?' -> at "flush" 0 0
        | ']' -> at "close" 0 0
        | '}' -> ()
        | '{' -> ignore (angle ())
        | ';' ->
          (match angle () with
           | None -> at "brk" 1 0
           | Some body ->
             (match List.filter (fun x -> x <> "") (String.split_on_char ' ' (String.trim body)) with
              | [ a; b ] -> at "brk" (int_of_string a) (int_of_string b)
              | [ a ] -> at "brk" (int_of_string a) 0
              | _ -> merr "Format: `@;<n o>` biçimi hatalı" pos))
        | '[' ->
          let body = match angle () with Some b -> String.trim b | None -> "" in
          let k = ref 0 in
          while !k < String.length body && body.[!k] >= 'a' && body.[!k] <= 'z' do incr k done;
          let ty = String.sub body 0 !k in
          let rest = String.trim (String.sub body !k (String.length body - !k)) in
          let ind = if rest = "" then 0 else int_of_string rest in
          let kind =
            match ty with
            | "" | "b" -> "bb" | "h" -> "bh" | "v" -> "bv" | "hv" -> "bhv" | "hov" -> "bhov"
            | _ -> merr ("Format: bilinmeyen kutu türü `" ^ ty ^ "`") pos
          in
          at kind ind 0
        | d -> Buffer.add_char lit '@'; Buffer.add_char lit d
      end
    end
    else if c <> '%' then begin
      Buffer.add_char lit c;
      incr i
    end
    else begin
      incr i;
      let st = !i in
      while !i < n && String.contains "-+ #0" fmt.[!i] do incr i done;
      let flags = String.sub fmt st (!i - st) in
      let wstar = !i < n && fmt.[!i] = '*' in
      let ws = !i in
      if wstar then incr i else i := digits !i;
      let width = if wstar then "" else String.sub fmt ws (!i - ws) in
      let pstar = ref false in
      let prec =
        if !i < n && fmt.[!i] = '.' then begin
          if !i + 1 < n && fmt.[!i + 1] = '*' then begin
            pstar := true;
            i := !i + 2;
            "."
          end
          else begin
            let ps = !i + 1 in
            i := digits ps;
            "." ^ String.sub fmt ps (!i - ps)
          end
        end
        else ""
      in
      if !i >= n then merr "Printf: biçim dizgisi yarım kalmış bir `%` ile bitiyor" pos;
      (* l / L değiştiricisi: int32 / int64 *)
      let modifier =
        if (fmt.[!i] = 'l' || fmt.[!i] = 'L') && !i + 1 < n && String.contains "diuxXo" fmt.[!i + 1] then begin
          let m = fmt.[!i] in
          incr i;
          Some m
        end
        else None
      in
      let cv = fmt.[!i] in
      incr i;
      let spec conv = "%" ^ flags ^ width ^ prec ^ conv in
      let w = if width = "" then 0 else int_of_string width in
      let left = String.contains flags '-' in
      let plain what =
        if prec <> "" then merr (Printf.sprintf "Printf: `%%%c` için duyarlık (`.`) desteklenmez" what) pos
      in
      let fixed_w = if width = "" then -1 else w in
      let fixed_p = if prec = "" || !pstar then -1 else if prec = "." then 0 else int_of_string (String.sub prec 1 (String.length prec - 1)) in
      let is_star = wstar || !pstar in
      (match cv with
       | '%' -> Buffer.add_char lit '%'
       | '!' | ',' -> ()
       | '@' -> Buffer.add_char lit '@'
       | ('d' | 'i' | 'u' | 'x' | 'X' | 'o') when modifier <> None ->
         if is_star then merr "Printf: `*` ile `l`/`L` birlikte desteklenmez" pos;
         flush ();
         pieces := FLong (modifier = Some 'L', flags, (if width = "" then 0 else w), fixed_p, (if cv = 'i' then 'd' else cv)) :: !pieces
       | ('d' | 'i' | 'u' | 'x' | 'X' | 'o') when is_star ->
         flush (); pieces := FStar ('i', flags, wstar, fixed_w, !pstar, fixed_p, (if cv = 'i' then "d" else String.make 1 cv)) :: !pieces
       | ('f' | 'e' | 'E' | 'g' | 'G') when is_star ->
         flush (); pieces := FStar ('f', flags, wstar, fixed_w, !pstar, fixed_p, String.make 1 cv) :: !pieces
       | 's' when is_star ->
         if !pstar then merr "Printf: `%s` için duyarlık (`.`) desteklenmez" pos;
         flush (); pieces := FStar ('s', flags, wstar, fixed_w, false, -1, "s") :: !pieces
       | _ when is_star -> merr (Printf.sprintf "Printf: `*` `%%%c` ile desteklenmez" cv) pos
       | 'd' | 'i' -> flush (); pieces := FInt (spec "d") :: !pieces
       | 'u' | 'x' | 'X' | 'o' -> flush (); pieces := FInt (spec (String.make 1 cv)) :: !pieces
       | 'f' | 'e' | 'E' | 'g' | 'G' -> flush (); pieces := FFloat (spec (String.make 1 cv)) :: !pieces
       | 's' -> plain 's'; flush (); pieces := FStr (left, w) :: !pieces
       | 'c' -> plain 'c'; flush (); pieces := FChr (left, w) :: !pieces
       | 'b' | 'B' -> plain cv; flush (); pieces := FBool (left, w) :: !pieces
       | 'S' -> plain 'S'; flush (); pieces := FSq (left, w) :: !pieces
       | 'C' -> plain 'C'; flush (); pieces := FCq (left, w) :: !pieces
       | 'F' -> plain 'F'; flush (); pieces := FFq (left, w) :: !pieces
       | 'a' -> flush (); pieces := FArr :: !pieces
       | 't' -> flush (); pieces := FTee :: !pieces
       | _ -> merr (Printf.sprintf "Printf: desteklenmeyen dönüşüm `%%%c`" cv) pos)
    end
  done;
  flush ();
  List.rev !pieces

(* leads: biçim dizgisinden önceki (kanal/tampon/devam) argümanlar, zaten yeniden adlandırılmış *)
(* Scanf biçim dizgisi: SLit düz metin (boşluk türleri "boşlukları atla" demektir); SCv (tür, genişlik (-1 yok), ek, sonuç verilsin mi) *)
type spiece = SLit of string | SCv of string * int * string * bool

let parse_scan_format fmt pos : spiece list =
  let n = String.length fmt in
  let pieces = ref [] in
  let lit = Buffer.create 16 in
  let flush () =
    if Buffer.length lit > 0 then begin
      pieces := SLit (Buffer.contents lit) :: !pieces;
      Buffer.clear lit
    end
  in
  let is_dig c = c >= '0' && c <= '9' in
  let i = ref 0 in
  while !i < n do
    let c = fmt.[!i] in
    if c <> '%' then begin Buffer.add_char lit c; incr i end
    else begin
      incr i;
      if !i >= n then merr "Scanf: biçim dizgisi yarım kalmış bir `%` ile bitiyor" pos;
      if fmt.[!i] = '%' || fmt.[!i] = '@' then begin Buffer.add_char lit fmt.[!i]; incr i end
      else begin
        flush ();
        let keep = ref true in
        if fmt.[!i] = '_' then begin keep := false; incr i end;
        let j = ref !i in
        while !j < n && is_dig fmt.[!j] do incr j done;
        let w = if !j > !i then int_of_string (String.sub fmt !i (!j - !i)) else -1 in
        i := !j;
        let is_ic ch = ch = 'd' || ch = 'i' || ch = 'u' || ch = 'x' || ch = 'X' || ch = 'o' in
        let len = if !i + 1 < n && (fmt.[!i] = 'l' || fmt.[!i] = 'L') && is_ic fmt.[!i + 1] then (let l = fmt.[!i] in incr i; l) else ' ' in
        if !i >= n then merr "Scanf: biçim dizgisi yarım kalmış bir `%` ile bitiyor" pos;
        let cv = fmt.[!i] in
        incr i;
        let term () =
          if !i + 1 < n && fmt.[!i] = '@' then begin
            let t = String.make 1 fmt.[!i + 1] in
            i := !i + 2;
            t
          end else ""
        in
        let add k ex kp = pieces := SCv (k, w, ex, kp && !keep) :: !pieces in
        match cv with
        | 'd' | 'i' | 'u' | 'x' | 'X' | 'o' ->
          add (match len with 'l' -> "i32" | 'L' -> "i64" | _ -> "int") (String.make 1 cv) true
        | 'f' | 'F' | 'e' | 'E' | 'g' | 'G' -> add "float" "" true
        | 's' -> let t = term () in add "str" t true
        | 'c' -> add "char" "" true
        | 'b' | 'B' -> add "bool" "" true
        | 'S' -> add "S" "" true
        | 'C' -> add "C" "" true
        | 'n' -> add "n" "" true
        | '!' -> add "end" "" false
        | ',' -> ()
        | '[' ->
          let j = ref !i in
          if !j < n && fmt.[!j] = '^' then incr j;
          if !j < n && fmt.[!j] = ']' then incr j;
          while !j < n && fmt.[!j] <> ']' do incr j done;
          if !j >= n then merr "Scanf: `%[` kümesi kapanmıyor" pos;
          let set = String.sub fmt !i (!j - !i) in
          i := !j + 1;
          add "set" set true
        | _ -> merr (Printf.sprintf "Scanf: desteklenmeyen dönüşüm `%%%c`" cv) pos
      end
    end
  done;
  flush ();
  List.rev !pieces

let scanf_expand ~target ~leads fmt pos : expr =
  let pieces = parse_scan_format fmt pos in
  let v nm = mk (Var (sym nm)) pos in
  let str s = mk (Str s) pos in
  let int n = mk (Int n) pos in
  let app f a = mk (App (f, a)) pos in
  let st = v "%sc" and k = v "%sk" in
  let src =
    match (target, leads) with
    | "Scanf.sscanf", [ s ] -> app (v "Scanf.make") s
    | "Scanf.scanf", [] -> v "stdin"
    | "Scanf.bscanf", [ ic ] -> ic
    | _ -> merr "Scanf: iç hata (argüman sayısı)" pos
  in
  let binds =
    List.mapi
      (fun i p ->
        match p with
        | SLit s -> ("%sd" ^ string_of_int i, app (app (app (v "Scanf.sc_lit") st) (int 0)) (str s), false)
        | SCv (kind, w, ex, keep) ->
          ( (if keep then "%sa" else "%sd") ^ string_of_int i,
            app (app (app (v ("Scanf.sc_" ^ kind)) st) (int w)) (str ex),
            keep ))
      pieces
  in
  let final = List.fold_left (fun acc (nm, _, keep) -> if keep then app acc (v nm) else acc) k binds in
  let body =
    List.fold_right (fun (nm, e, _) acc -> mk (Let (PVar (sym nm), e, acc)) pos) binds final
  in
  mk (Fun (PVar (sym "%sk"), mk (Let (PVar (sym "%sc"), src, body)) pos)) pos

let printf_expand ~target ~leads fmt pos : expr =
  if String.length target > 6 && String.sub target 0 6 = "Scanf." then scanf_expand ~target ~leads fmt pos else
  let fmtmode = String.length target > 7 && String.sub target 0 7 = "Format." in
  let pieces = parse_format ~fmtmode fmt pos in
  let k = ref 0 in
  let params = ref [] in
  let ppf = mk (Var (sym (if target = "Format.printf" then "Format.std_formatter" else if target = "Format.eprintf" then "Format.err_formatter" else "%ppf"))) pos in
  let is_act = ref false in
  let v nm = mk (Var (sym nm)) pos in
  let str s = mk (Str s) pos in
  let int n = mk (Int n) pos in
  let app f a = mk (App (f, a)) pos in
  let fresh () =
    incr k;
    let nm = "%pf" ^ string_of_int !k in
    params := nm :: !params;
    v nm
  in
  let cls =
    match target with
    | "Printf.sprintf" | "Printf.ksprintf" | "Printf.kprintf" -> "str"
    | "Printf.bprintf" | "Printf.kbprintf" -> "buf"
    | _ -> "chan"
  in
  let parts = ref [] in
  List.iter
    (fun p ->
      is_act := false;
      let part =
        match p with
        | FAt (kind, a, b) ->
          is_act := true;
          let call f args = List.fold_left (fun acc x -> app acc x) (app (v ("Format." ^ f)) ppf) args in
          let unit_ = mk Unit pos in
          (match kind with
           | "brk" -> call "pp_print_break" [ int a; int b ]
           | "nl" -> call "pp_print_newline" [ unit_ ]
           | "fnl" -> call "pp_force_newline" [ unit_ ]
           | "flush" -> call "pp_print_flush" [ unit_ ]
           | "close" -> call "pp_close_box" [ unit_ ]
           | "bh" -> call "pp_open_hbox" [ unit_ ]
           | "bv" -> call "pp_open_vbox" [ int a ]
           | "bhv" -> call "pp_open_hvbox" [ int a ]
           | "bhov" -> call "pp_open_hovbox" [ int a ]
           | _ -> call "pp_open_box" [ int a ])
        | FArr when fmtmode ->
          is_act := true;
          let f = fresh () in
          let x = fresh () in
          app (app f ppf) x
        | FTee when fmtmode -> is_act := true; let f = fresh () in app f ppf
        | FLit s -> str s
        | FInt spec -> let a = fresh () in app (app (v "Printf.format_int") (str spec)) a
        | FFloat spec -> let a = fresh () in app (app (v "Printf.format_float") (str spec)) a
        | FStr (l, w) -> let a = fresh () in app (app (app (v "Printf.fmt_s") (mk (Bool l) pos)) (mk (Int w) pos)) a
        | FChr (l, w) -> let a = fresh () in app (app (app (v "Printf.fmt_c") (mk (Bool l) pos)) (mk (Int w) pos)) a
        | FBool (l, w) -> let a = fresh () in app (app (app (v "Printf.fmt_b") (mk (Bool l) pos)) (mk (Int w) pos)) a
        | FSq (l, w) -> let a = fresh () in app (app (app (v "Printf.fmt_S") (mk (Bool l) pos)) (mk (Int w) pos)) a
        | FCq (l, w) -> let a = fresh () in app (app (app (v "Printf.fmt_C") (mk (Bool l) pos)) (mk (Int w) pos)) a
        | FFq (l, w) -> let a = fresh () in app (app (app (v "Printf.fmt_F") (mk (Bool l) pos)) (mk (Int w) pos)) a
        | FArr ->
          let f = fresh () in
          let x = fresh () in
          app (app (v ("Printf.a_" ^ cls)) f) x
        | FTee -> let f = fresh () in app (v ("Printf.t_" ^ cls)) f
        | FLong (is64, flags, w, pr, cv) ->
          let a = fresh () in
          app
            (app (app (app (app (v (if is64 then "Printf.fmt_i64" else "Printf.fmt_i32")) (str flags)) (int w)) (int pr))
               (mk (Char (Char.code cv)) pos))
            a
        | FStar (kind, flags, wstar, fw, pstar, fp, conv) ->
          let wa = if wstar then Some (fresh ()) else None in
          let pa = if pstar then Some (fresh ()) else None in
          let a = fresh () in
          let hasw = wstar || fw >= 0 in
          let hasp = pstar || fp >= 0 in
          let wexpr = match wa with Some x -> x | None -> int (if fw >= 0 then fw else 0) in
          let pexpr = match pa with Some x -> x | None -> int (if fp >= 0 then fp else 0) in
          if kind = 's' then
            app (app (app (app (v "Printf.star_s") (str flags)) (mk (Bool hasw) pos)) wexpr) a
          else
            app
              (app
                 (app
                    (app (app (app (app (v (if kind = 'i' then "Printf.star_i" else "Printf.star_f")) (str flags)) (mk (Bool hasw) pos)) wexpr)
                       (mk (Bool hasp) pos))
                    pexpr)
                 (str conv))
              a
      in
      parts := (!is_act, part) :: !parts)
    pieces;
  let rec cat = function
    | [] -> str ""
    | [ x ] -> x
    | x :: rest -> app (app (v "++") x) (cat rest)
  in
  let parts = List.rev !parts in
  let fmt_body () =
    (* ardışık dizgi parçaları tek pp_print_string olur; eylemler sırayla çalışır *)
    let acts = ref [] in
    let cur = ref [] in
    let flushc () =
      if !cur <> [] then begin
        acts := app (app (v "Format.pp_print_string") ppf) (cat (List.rev !cur)) :: !acts;
        cur := []
      end
    in
    List.iter (fun (a, e) -> if a then (flushc (); acts := e :: !acts) else cur := e :: !cur) parts;
    flushc ();
    let acts = List.rev !acts in
    let seq final = List.fold_right (fun a acc -> mk (Let (PWild, a, acc)) pos) acts final in
    let bind_ppf e body = mk (Let (PVar (sym "%ppf"), e, body)) pos in
    match (target, leads) with
    | ("Format.printf" | "Format.eprintf"), _ -> seq (app (v "Format.after") ppf)
    | "Format.fprintf", [ p ] -> bind_ppf p (seq (app (v "Format.after") ppf))
    | "Format.sprintf", _ | "Format.asprintf", _ ->
      bind_ppf (app (v "Format.make_buf") (mk Unit pos)) (seq (app (v "Format.finish_buf") ppf))
    | ("Format.ksprintf" | "Format.kasprintf"), [ kk ] ->
      bind_ppf (app (v "Format.make_buf") (mk Unit pos)) (seq (app kk (app (v "Format.finish_buf") ppf)))
    | "Format.kfprintf", [ kk; p ] -> bind_ppf p (seq (app kk ppf))
    | _ -> merr "Format: iç hata (argüman sayısı)" pos
  in
  let s = cat (List.map snd (List.filter (fun (a, _) -> not a) parts)) in
  let body =
    if fmtmode then fmt_body () else
    match (target, leads) with
    | "Printf.sprintf", _ -> s
    | "Printf.printf", _ -> app (v "print_string") s
    | "Printf.eprintf", _ -> app (v "prerr_string") s
    | "Printf.fprintf", [ oc ] -> app (app (v "output_string") oc) s
    | "Printf.bprintf", [ b ] -> app (app (v "Buffer.add_string") b) s
    | "Printf.ifprintf", [ _ ] -> mk Unit pos
    | ("Printf.ksprintf" | "Printf.kprintf"), [ kk ] -> app kk s
    | "Printf.kfprintf", [ kk; oc ] -> app (app (app (v "Printf.kf") kk) oc) s
    | "Printf.kbprintf", [ kk; b ] -> app (app (app (v "Printf.kb") kk) b) s
    | _ -> merr "Printf: iç hata (argüman sayısı)" pos
  in
  List.fold_left (fun acc nm -> mk (Fun (PVar (sym nm), acc)) pos) body !params

let rec rn_expr env (lo : SS.t) (e : expr) : expr =
  let r = rn_expr env lo in
  let d =
    match e.e with
    | (Int _ | Float _ | Str _ | Char _ | Bool _ | Unit) as x -> x
    | Var x ->
      let s = name x in
      if SS.mem s lo then Var x
      else begin
        let t = res_v env s e.pos in
        if List.mem t printf_names then
          merr (Printf.sprintf "`%s` yalnızca sabit bir biçim dizgisiyle uygulanabilir (örn. %s \"%%d\" n)" t t) e.pos;
        Var (sym t)
      end
    | Con c -> (
      let n = res_c env (name c) e.pos in
      match List.assoc_opt n !pexn_tbl with
      | Some true -> Var (sym (n ^ "%mk"))
      | Some false -> Var (sym (n ^ "%mk0"))
      | None -> Con (sym n))
    | Tuple es -> Tuple (List.map r es)
    | App (a, b) -> (
      (* Printf: (yönlendirme argümanları) + sabit biçim dizgisi *)
      let rec spine (x : expr) acc =
        match x.e with
        | App (f, y) -> spine f (y :: acc)
        | Var v -> Some (v, x, acc)
        | _ -> None
      in
      match (b.e, spine a []) with
      | Str fmt, Some (x, xe, leads)
        when (not (SS.mem (name x) lo))
             && List.mem (res_v env (name x) xe.pos) printf_names
             && List.length leads = printf_leads (res_v env (name x) xe.pos) ->
        (printf_expand ~target:(res_v env (name x) xe.pos) ~leads:(List.map r leads) fmt e.pos).e
      | _ -> App (r a, r b))
    | Fun (p, b) when has_pkg_pat env p ->
      (* çürütülebilir paket istisnası deseni: `fun %fa -> match %fa with p -> b` *)
      let arms = rn_arm env lo { pat = p; guard = None; body = b } in
      Fun (PVar (sym "%fa"), mk (Match (mk (Var (sym "%fa")) e.pos, arms)) e.pos)
    | Let (p, e1, e2) when has_pkg_pat env p ->
      let e1' = r e1 in
      Match (e1', rn_arm env lo { pat = p; guard = None; body = e2 })
    | Fun (p, b) ->
      Fun (rn_pat env p, rn_expr (pv_bind env p None) (bind_names lo (pat_vars p)) b)
    | Let (p, e1, e2) ->
      let e1' = r e1 in
      let known = pkg_of_expr env lo e1 in
      Let (rn_pat env p, e1', rn_expr (pv_bind env p known) (bind_names lo (pat_vars p)) e2)
    | LetRec (bs, body) ->
      let lo' = bind_names lo (List.map (fun (x, _) -> name x) bs) in
      let env' =
        List.fold_left (fun en (x, _) -> { en with pv = SM.remove (name x) en.pv }) env bs
      in
      LetRec (List.map (fun (x, rhs) -> (x, rn_expr env' lo' rhs)) bs, rn_expr env' lo' body)
    | If (a, b, c) -> If (r a, r b, r c)
    | Match (s, arms) -> Match (r s, List.concat_map (rn_arm env lo) arms)
    | Seq (a, b) -> Seq (r a, r b)
    | Annot (x, te) -> Annot (r x, rn_texpr env te e.pos)
    | LFun (k, l, p, b) ->
      LFun (k, l, rn_pat env p, rn_expr (pv_bind env p None) (bind_names lo (pat_vars p)) b)
    | LApp (f, args, _) -> LApp (r f, List.map (fun (k, l, a) -> (k, l, r a)) args, ref None)
    | LocAbs (ns, te, x) ->
      (* yerel soyut tip adları tip ortamında bilinmez: ad aynen bırakılır *)
      LocAbs (ns, rn_texpr env te e.pos, r x)
    | Try (b, arms) ->
      let arms' = List.concat_map (rn_arm env lo) arms in
      let b' = r b in
      Try (b', arms')
    | ERecord fs ->
      ERecord (List.map (fun (f, x) -> (sym (res_f env (name f) e.pos), r x)) fs)
    | EField (x, f) -> EField (r x, sym (res_f env (name f) e.pos))
    | EWith (x, fs) ->
      EWith (r x, List.map (fun (f, y) -> (sym (res_f env (name f) e.pos), r y)) fs)
    | ESetField (x, f, y) -> ESetField (r x, sym (res_f env (name f) e.pos), r y)
    | LetOpen (path, body) ->
      let mi, _ = find_module env path e.pos in
      (rn_expr (open_env env mi) lo body).e
    | Pack (m, sg) -> !pack_hook env m sg e.pos
    | LetModVal (x, e1, sg, body) ->
      let e1' = r e1 in
      let sg' = pkg_sig_of env lo e1 sg e.pos in
      let pk = !get_pkg_hook env sg' e.pos in
      let env', p = !unpack_hook env x pk e.pos in
      Match (e1', [ { pat = p; guard = None; body = rn_expr env' lo body } ])
    | LetModAlias (x, path, body) ->
      let _, abs = find_module env path e.pos in
      (rn_expr { env with m = SM.add x abs env.m } lo body).e
  in
  { e with e = d }

(* Bir kol, paket istisnası desenleri varsa birden çok kola açılır (`|` alternatifleri). Her paket
   istisnası deseni taze bir değişkene (`%exN`) dönüşür; koruma ve gövde `E%mt` eşleştirmesini
   (`match E%mt %exN with %Some alt_desen -> ... | _ -> ...`) kendi içinde yineler: koruma başarısızsa
   (`false`) sonraki kola düşülür, bağlamalar kullanıcı korumasına ve gövdeye taşınır. *)
and rn_arm env lo (a : arm) : arm list =
  let lo' = bind_names lo (pat_vars a.pat) in
  let env' = pv_bind env a.pat None in
  let body = rn_expr env' lo' a.body in
  let guard = Option.map (rn_expr env' lo') a.guard in
  let alts = rn_pat_x true env a.pat in
  List.map
    (fun (p, tests) ->
      match tests with
      | [] -> { pat = p; guard; body }
      | t0 :: _ ->
        let pos = t0.xpos in
        let g = match guard with Some g -> g | None -> mk (Bool true) pos in
        { pat = p;
          guard = Some (nest_tests tests g (fun t -> mk (Bool false) t.xpos));
          body = nest_tests tests body (fun t -> diverge t.xpos) })
    alts

(* ---------------------------------------------------------------- imzalar *)

let defabs prefix x = if prefix = "" then x else prefix ^ "." ^ x

(* İmzayı düz öğe listesine açar: `include S` ve `S with type t = ...` çözülür.
   Dönen ortam, imzadaki adların çözümlendiği ortamdır. *)
let rec sig_items env (sg : sigexpr) pos : sig_item list * env =
  match sg with
  | SigBody items ->
    let items =
      List.concat_map
        (function
          | SInclude p -> fst (sig_items env (SigPath p) pos)
          | it -> [ it ])
        items
    in
    (items, env)
  | SigPath p -> (
    match SM.find_opt p env.mt with
    | Some (SigBody items, denv, _) -> sig_items denv (SigBody items) pos
    | Some (sg', denv, _) -> sig_items denv sg' pos
    | None -> merr (Printf.sprintf "`%s` adlı modül tipi tanımlı değil" p) pos)
  | SigWith (base, cs) ->
    let items, benv = sig_items env base pos in
    List.fold_left
      (fun (items, benv) (n, params, te) ->
        (* `te`, `with` ifadesinin geçtiği ortamda çözümlenir *)
        let te' = rn_texpr env te pos in
        apply_with items benv n n params te' pos)
      (items, benv) cs

(* `with type n = te'` bir imza öğe listesine uygulanır; `n` alt modül yolu olabilir (`Sub.Inner.t`):
   alt modülün imzası açılır, kısıt orada uygulanır ve alt modül `%wN` adlı yeni bir modül tipine bağlanır
   (tanım ortamı korunur). `full` hata iletileri için yolun tamamıdır. *)
and apply_with items benv n full params te' pos : sig_item list * env =
  match String.index_opt n '.' with
  | None ->
    let found = ref false in
    let items' =
      List.map
        (function
          | SType (d, true) when d.tname = n ->
            found := true;
            if List.length params <> List.length d.params then
              merr (Printf.sprintf "`with type %s`: tip parametre sayısı uyuşmuyor" full) pos;
            STypeR { d with params; tbody = Alias te' }
          | it -> it)
        items
    in
    if not !found then
      merr (Printf.sprintf "`with type %s`: imzada soyut bir `type %s` yok" full full) pos;
    (items', benv)
  | Some i ->
    let m = String.sub n 0 i and rest = String.sub n (i + 1) (String.length n - i - 1) in
    let sub_sg =
      List.fold_left
        (fun acc it -> match (acc, it) with None, SMod (x, sg) when x = m -> Some sg | _ -> acc)
        None items
    in
    (match sub_sg with
     | None -> merr (Printf.sprintf "`with type %s`: imzada `module %s` yok" full m) pos
     | Some sg ->
       let sub_items, sub_env = sig_items benv sg pos in
       let sub_items', sub_env' = apply_with sub_items sub_env rest full params te' pos in
       incr mt_ctr;
       let nm = "%w" ^ string_of_int !mt_ctr in
       let items' =
         List.map (function SMod (x, _) when x = m -> SMod (x, SigPath nm) | it -> it) items
       in
       (items', { benv with mt = SM.add nm (SigBody sub_items', sub_env', !mt_ctr) benv.mt }))

let rec check_items deep env_c (items : sig_item list) (mi : minfo) pos : item list =
  let out = ref [] in
  List.iter
    (function
      | SVal (f, te, p) -> (
        match List.assoc_opt f mi.vals with
        | None ->
          merr (Printf.sprintf "imzada `val %s` var ama modülde tanımlı değil" f) p
        | Some inner ->
          let tc = rn_texpr env_c te p in
          out := ICoerce (None, sym inner, tc, tc, p) :: !out)
      | SType (d, _) | STypeR d ->
        if not (List.mem_assoc d.tname mi.types) then
          merr (Printf.sprintf "imzada `type %s` var ama modülde tanımlı değil" d.tname) d.tpos
      | SExn (c, _, p) ->
        if not (List.mem_assoc (name c) mi.ctors) then
          merr (Printf.sprintf "imzada `exception %s` var ama modülde tanımlı değil" (name c)) p
      | SMod (n, sg) ->
        if deep then begin
          match List.assoc_opt n mi.mods with
          | None -> merr (Printf.sprintf "imzada `module %s` var ama modülde tanımlı değil" n) pos
          | Some a -> (
            match Hashtbl.find_opt registry a with
            | None -> merr (Printf.sprintf "imzada `module %s` var ama modülde tanımlı değil" n) pos
            | Some sub ->
              let items', senv' = sig_items env_c sg pos in
              out := List.rev_append (check_items true (open_env senv' sub) items' sub pos) !out)
        end
      | SInclude _ -> ())
    items;
  List.rev !out

(* Functor argümanını parametre imzasına karşı denetler (kısıtlama yapmaz):
   her `val` için katı değişkenli tip denetimi, tip ve istisna varlığı. *)
let check_sig env (sg : sigexpr) (mi : minfo) pos : item list =
  let items, senv = sig_items env sg pos in
  check_items false (open_env senv mi) items mi pos

(* Mühürleme: [impl] modülünü [sg] imzasıyla dışa açar.
   - soyut tipler (`type t`) yeni, opak bir tip olur (`abs.t`); gövde `abs%impl` altındadır
   - `val f : T` için `abs.f` = (impl.f : T) imza tipiyle bağlanır (katı değişkenlerle denetlenir)
   - somut tipler (`type t = A | B`) ve istisnalar olduğu gibi dışa açılır *)
let seal_map : (string * string) list ref = ref [] (* mühürlü soyut tip -> gerçekleştirme tipi *)

let seal env abs (impl : minfo) (sg : sigexpr) pos : minfo * item list =
  let items, senv = sig_items env sg pos in
  let mo = new_minfo () in
  let out = ref [] in
  let env_c = open_env senv impl in
  (* soyut/dış tiplerin çözümlendiği ortam, tipler eklendikçe büyür *)
  let env_o = ref senv in
  let impl_type n d =
    match List.assoc_opt n impl.types with
    | Some a -> a
    | None -> merr (Printf.sprintf "imzada `type %s` var ama modülde tanımlı değil" n) d.tpos
  in
  List.iter
    (function
      | SType (d, true) ->
        let it = impl_type d.tname d in
        let t = defabs abs d.tname in
        seal_map := (t, it) :: !seal_map;
        out := IType { d with tname = t; tbody = Variant [] } :: !out;
        mo.types <- assoc_set mo.types d.tname t;
        mo.tctors <- assoc_set mo.tctors d.tname [];
        env_o := { !env_o with t = SM.add d.tname t !env_o.t }
      | STypeR d ->
        ignore (impl_type d.tname d);
        let t = defabs abs d.tname in
        out := IType { d with tname = t } :: !out;
        mo.types <- assoc_set mo.types d.tname t;
        env_o := { !env_o with t = SM.add d.tname t !env_o.t }
      | SType (d, false) -> (
        let inner = impl_type d.tname d in
        match d.tbody with
        | Variant _ | GVariant _ | Record _ ->
          (* somut: yapıcılar/alanlar gerçekleştirmeden olduğu gibi gelir *)
          mo.types <- assoc_set mo.types d.tname inner;
          let cs = Option.value ~default:[] (List.assoc_opt d.tname impl.tctors) in
          let fs = Option.value ~default:[] (List.assoc_opt d.tname impl.tfields) in
          mo.tctors <- assoc_set mo.tctors d.tname cs;
          mo.tfields <- assoc_set mo.tfields d.tname fs;
          List.iter
            (fun c ->
              match List.assoc_opt c impl.ctors with
              | Some a -> mo.ctors <- assoc_set mo.ctors c a
              | None -> ())
            cs;
          List.iter
            (fun f ->
              match List.assoc_opt f impl.fields with
              | Some a -> mo.fields <- assoc_set mo.fields f a
              | None -> ())
            fs;
          env_o := { !env_o with t = SM.add d.tname inner !env_o.t }
        | Alias te ->
          let t = defabs abs d.tname in
          (* özyinelemeli varyant kısaltmaları gövdede kendi adını görebilsin *)
          env_o := { !env_o with t = SM.add d.tname t !env_o.t };
          out := IType { d with tname = t; tbody = Alias (rn_texpr !env_o te d.tpos) } :: !out;
          mo.types <- assoc_set mo.types d.tname t)
      | SExn (c, _, p) -> (
        match List.assoc_opt (name c) impl.ctors with
        | Some a -> mo.ctors <- assoc_set mo.ctors (name c) a
        | None ->
          merr (Printf.sprintf "imzada `exception %s` var ama modülde tanımlı değil" (name c)) p)
      | SMod (n, _) -> (
        match List.assoc_opt n impl.mods with
        | Some a -> mo.mods <- assoc_set mo.mods n a
        | None -> ())
      | SVal _ | SInclude _ -> ())
    items;
  (* değerler: tipler kesinleştikten sonra *)
  List.iter
    (function
      | SVal (f, te, p) -> (
        match List.assoc_opt f impl.vals with
        | None ->
          merr (Printf.sprintf "imzada `val %s` var ama modülde tanımlı değil" f) p
        | Some inner ->
          let outer = defabs abs f in
          out :=
            ICoerce
              ( Some (sym outer), sym inner, rn_texpr env_c te p,
                rn_texpr !env_o te p, p )
            :: !out;
          mo.vals <- assoc_set mo.vals f outer)
      | _ -> ())
    items;
  (mo, List.rev !out)


(* ---------------------------------------------------------------- birinci sınıf modüller *)

let pkg_tbl : (string * pkg) list ref = ref [] (* anahtar: bildirim no + `with` kısıtları *)
let pending : item list ref = ref [] (* tersten; yaprak öğeden hemen önce yayımlanır *)
let pkg_busy : string list ref = ref []

(* tip değişkenlerini yerine koyar: m = (değişken adı, tip) *)
let rec subst_vars m te =
  match te with
  | TEVar v -> (match List.assoc_opt v m with Some t -> t | None -> te)
  | TEPack _ -> te
  | TECon (n, l) -> TECon (n, List.map (subst_vars m) l)
  | TEArrow (a, b) -> TEArrow (subst_vars m a, subst_vars m b)
  | TETuple l -> TETuple (List.map (subst_vars m) l)

(* imzadaki soyut tip adları (parametresiz değişken) ve takma adlar (parametreli olabilir) açılır *)
let rec subst_t tbl te =
  match te with
  | TEVar _ | TEPack _ -> te
  | TECon (n, l) -> (
    let l' = List.map (subst_t tbl) l in
    match List.assoc_opt n tbl with
    | Some (params, body) when List.length params = List.length l' ->
      subst_vars (List.combine params l') body
    | _ -> TECon (n, l'))
  | TEArrow (a, b) -> TEArrow (subst_t tbl a, subst_t tbl b)
  | TETuple l -> TETuple (List.map (subst_t tbl) l)

let rec has_abs_tvar = function
  | TEVar v -> String.length v > 2 && String.sub v 0 2 = "t%"
  | TECon (_, l) | TETuple l -> List.exists has_abs_tvar l
  | TEArrow (a, b) -> has_abs_tvar a || has_abs_tvar b
  | TEPack _ -> false

let rec poly_vars te =
  match te with
  | TEVar v -> TEVar ("p%" ^ v)
  | TECon (n, l) -> TECon (n, List.map poly_vars l)
  | TEArrow (a, b) -> TEArrow (poly_vars a, poly_vars b)
  | TETuple l -> TETuple (List.map poly_vars l)
  | TEPack _ -> te

(* tip ifadesinin (paket adı ve anahtar için) metni *)
let rec show_te te =
  match te with
  | TEVar v -> "'" ^ v
  | TECon (n, []) -> n
  | TECon (n, [ a ]) -> show_te a ^ " " ^ n
  | TECon (n, l) -> "(" ^ String.concat ", " (List.map show_te l) ^ ") " ^ n
  | TEArrow (a, b) -> "(" ^ show_te a ^ " -> " ^ show_te b ^ ")"
  | TETuple l -> "(" ^ String.concat " * " (List.map show_te l) ^ ")"
  | TEPack (n, cs) -> "(module " ^ n ^ show_cons cs ^ ")"

and show_cons cs =
  String.concat ""
    (List.map
       (fun (n, ps, te) ->
         let pt =
           match ps with
           | [] -> ""
           | [ v ] -> "'" ^ v ^ " "
           | l -> "(" ^ String.concat ", " (List.map (fun v -> "'" ^ v) l) ^ ") "
         in
         " with type " ^ pt ^ n ^ " = " ^ show_te te)
       cs)

let pkg_sigexpr sp cs = if cs = [] then SigPath sp else SigWith (SigPath sp, cs)

let pkg_alias prefix senv tbl aliases (d : type_decl) resolved =
  match d.tbody with
  | Alias te ->
    let te' = subst_t !tbl te in
    tbl := (d.tname, (d.params, te')) :: !tbl;
    (* `with type` ile gelen gövde zaten çözümlenmiştir *)
    aliases :=
      (prefix ^ d.tname, d.params, if resolved then te' else rn_texpr senv te' d.tpos) :: !aliases
  | _ ->
    merr "birinci sınıf modül imzasında yalnızca soyut ya da takma ad tipleri olabilir"
      d.tpos

let rec take_n n l =
  if n <= 0 then [] else match l with [] -> [] | x :: r -> x :: take_n (n - 1) r

(* İmza öğelerini düz paket listelerine açar. Alt modül öğeleri `Sub.f`, `Sub.t` gibi önekli yazılır;
   alt modülün kendi tip adları kendi kapsamında yalın, dışarıda `Sub.t` olarak görünür.
   Dönen liste: bu kapsamda eklenen tip tablosu girdileri (en yenisi başta). *)
let rec pkg_items senv items prefix tbl abs_ aliases vals mods app_needed exn_needed pos =
  let n0 = List.length !tbl in
  List.iter
    (function
      | SType (d, true) ->
        let full = prefix ^ d.tname in
        abs_ := full :: !abs_;
        (* parametreli soyut tip `('a, 'b) t`: yapıcı değişkeni `t%t` bir `%app` zinciriyle uygulanır
           (`%app (%app (t%t, 'a), 'b)`); açılışta `t%t` katı bir tipe dönüşür *)
        let body =
          List.fold_left
            (fun acc v -> TECon ("%app", [ acc; TEVar v ]))
            (TEVar ("t%" ^ full)) d.params
        in
        if d.params <> [] then app_needed := true;
        tbl := (d.tname, (d.params, body)) :: !tbl
      | STypeR d -> pkg_alias prefix senv tbl aliases d true
      | SType (d, false) -> pkg_alias prefix senv tbl aliases d false
      | SVal (f, te, p) ->
        (* çok biçimli `val`: tip değişkenleri `p%a` olur (tip denetleyicide her açılışta genelleşir) *)
        vals := (prefix ^ f, rn_texpr senv (subst_t !tbl (poly_vars te)) p) :: !vals
      | SExn (c, arg, p) -> (
        (* istisna: yapıcı-işlev + eşleştirici çifti (kimlik paketlenen modülde kalır) *)
        let cn = name c in
        let a = Option.map (fun te -> rn_texpr senv (subst_t !tbl te) p) arg in
        let exnt = TECon ("%exn", []) in
        exn_needed := true;
        match a with
        | Some at ->
          vals := (prefix ^ cn ^ "%mk", TEArrow (at, exnt)) :: !vals;
          vals := (prefix ^ cn ^ "%mt", TEArrow (exnt, TECon ("%opt", [ at ]))) :: !vals
        | None ->
          vals := (prefix ^ cn ^ "%mk0", exnt) :: !vals;
          vals :=
            (prefix ^ cn ^ "%mt", TEArrow (exnt, TECon ("%opt", [ TECon ("%unit", []) ])))
            :: !vals)
      | SMod (n, sg) ->
        let items', senv' = sig_items senv sg pos in
        mods := (prefix ^ n) :: !mods;
        let sub_tbl = ref !tbl in
        let exported =
          pkg_items senv' items' (prefix ^ n ^ ".") sub_tbl abs_ aliases vals mods app_needed exn_needed pos
        in
        List.iter (fun (k, e) -> tbl := (n ^ "." ^ k, e) :: !tbl) (List.rev exported)
      | SInclude _ -> ())
    items;
  take_n (List.length !tbl - n0) !tbl

(* Paket tipini oluşturur ve önbelleğe alır. Anahtar, imza adının çözümlendiği *bildirim*dir
   (farklı kapsamlardaki aynı adlı imzalar karışmaz) ve çözümlenmiş `with type` kısıtlarıdır. *)
let app_declared = ref false
let opt_declared = ref false
let get_pkg env ((sp, cs) : pksig) pos : pkg =
  let app_needed = ref false in
  let exn_needed = ref false in
  let id =
    match SM.find_opt sp env.mt with
    | Some (_, _, id) -> id
    | None -> merr (Printf.sprintf "`%s` adlı modül tipi tanımlı değil" sp) pos
  in
  let ctext = show_cons (List.map (fun (n, ps, te) -> (n, ps, rn_texpr env te pos)) cs) in
  let key = string_of_int id ^ "|" ^ sp ^ ctext in
  match List.assoc_opt key !pkg_tbl with
  | Some p -> p
  | None ->
    if List.mem key !pkg_busy then
      merr "özyinelemeli birinci sınıf modül imzası desteklenmiyor" pos;
    pkg_busy := key :: !pkg_busy;
    let items, senv = sig_items env (pkg_sigexpr sp cs) pos in
    let tbl = ref [] and aliases = ref [] and vals = ref [] and abs_ = ref [] and mods = ref [] in
    ignore (pkg_items senv items "" tbl abs_ aliases vals mods app_needed exn_needed pos);
    let base = "(module " ^ sp ^ ctext ^ ")" in
    let pname =
      if List.exists (fun (_, p) -> p.pname = base) !pkg_tbl then
        "(module " ^ sp ^ ctext ^ "%" ^ string_of_int id ^ ")"
      else base
    in
    let pk =
      { pname; pctor = "%Pkg." ^ String.sub pname 8 (String.length pname - 9); pvals = List.rev !vals; pabs = List.rev !abs_;
        palias = List.rev !aliases; pcast = !app_needed; pmods = List.rev !mods }
    in
    pkg_tbl := (key, pk) :: !pkg_tbl;
    pkg_busy := List.filter (fun x -> x <> key) !pkg_busy;
    let arg =
      match pk.pvals with
      | [] -> None
      | [ (_, t) ] -> Some t
      | l -> Some (TETuple (List.map snd l))
    in
    if !app_needed && not !app_declared then begin
      app_declared := true;
      pending :=
        IType { tname = "%app"; params = [ "f"; "a" ]; tbody = Variant []; tpos = pos } :: !pending
    end;
    if !exn_needed && not !opt_declared then begin
      opt_declared := true;
      (* kullanıcıca gölgelenemeyen (`%` önekli) `option`/`unit` benzerleri *)
      pending :=
        IType { tname = "%unit"; params = []; tbody = Variant [ (sym "%U", None) ]; tpos = pos }
        :: !pending;
      pending :=
        IType
          { tname = "%opt"; params = [ "a" ];
            tbody = Variant [ (sym "%None", None); (sym "%Some", Some (TEVar "a")) ]; tpos = pos }
        :: !pending
    end;
    pending :=
      IType
        { tname = pname; params = [];
          tbody = GVariant [ (sym pk.pctor, arg, TECon (pname, [])) ]; tpos = pos }
      :: !pending;
    pk

(* "Sub.Inner.f" -> (["Sub"; "Inner"], "f") *)
let split_path f =
  match List.rev (String.split_on_char '.' f) with
  | last :: rest -> (List.rev rest, last)
  | [] -> ([], f)

let rec sub_minfo (mi : minfo) (path : string list) pos : minfo =
  match path with
  | [] -> mi
  | x :: r -> (
    match List.assoc_opt x mi.mods with
    | None -> merr "iç hata" pos
    | Some a -> (
      match Hashtbl.find_opt registry a with
      | None -> merr "iç hata" pos
      | Some m -> sub_minfo m r pos))

(* Paketin adlarını `abs` altında kaydeder: alt modül minfo'ları, değer ve istisna adları
   (tipler ayrıca `register_alias` ile). Dışa açılan adlar `abs.f`dir. *)
let register_names abs (mi : minfo) pk pos =
  List.iter
    (fun path ->
      let pre, last = split_path path in
      let parent = sub_minfo mi pre pos in
      let a = abs ^ "." ^ path in
      Hashtbl.replace registry a (new_minfo ());
      parent.mods <- assoc_set parent.mods last a)
    pk.pmods;
  List.iter
    (fun (f, _) ->
      let pre, last = split_path f in
      let m = sub_minfo mi pre pos in
      let k = exn_kind last in
      if k = 0 then m.vals <- assoc_set m.vals last (abs ^ "." ^ f)
      else if k = 1 || k = 2 then begin
        let base = exn_base last k in
        let cabs = abs ^ "." ^ exn_base f k in
        m.ctors <- assoc_set m.ctors base cabs;
        pexn_tbl := (cabs, k = 1) :: !pexn_tbl
      end)
    pk.pvals

let register_alias abs (mi : minfo) t pos =
  let pre, last = split_path t in
  let m = sub_minfo mi pre pos in
  let tn = abs ^ "." ^ t in
  m.types <- assoc_set m.types last tn;
  tn

let pkg_pat pk (vars : string list) pos : pat =
  let arg =
    match vars with
    | [] -> None
    | [ v ] -> Some (PVar (sym v))
    | l -> Some (PTuple (List.map (fun v -> PVar (sym v)) l))
  in
  PCon (sym pk.pctor, arg, pos)

(* Mühürlü modülde istisna yük tipi gerçekleştirme tipiyle sızar (`seal`): paketleme denetiminde
   mühürlü soyut tip adları gerçekleştirme tipleriyle değiştirilir. *)
let rec unseal_te te =
  let rec chase n k =
    if k > 32 then n
    else match List.assoc_opt n !seal_map with Some m -> chase m (k + 1) | None -> n
  in
  match te with
  | TEVar _ | TEPack _ -> te
  | TECon (n, l) -> TECon (chase n 0, List.map unseal_te l)
  | TEArrow (a, b) -> TEArrow (unseal_te a, unseal_te b)
  | TETuple l -> TETuple (List.map unseal_te l)

let () =
  pkg_hook := (fun env sp cs pos -> (get_pkg env (sp, cs) pos).pname);
  get_pkg_hook := get_pkg;
  pack_hook :=
    (fun env mp ((sp, cs) as sg) pos ->
      let pk = get_pkg env sg pos in
      let mi, _ = find_module env mp pos in
      let checks =
        let items0, senv0 = sig_items env (pkg_sigexpr sp cs) pos in
        check_items true (open_env senv0 mi) items0 mi pos
      in
      (* takma ad / `with type` tipleri: modülün tipi imzadakiyle aynı olmalı; `fun (x : M.t) -> (x : te)` *)
      let items, senv = sig_items env (pkg_sigexpr sp cs) pos in
      let env_c = open_env senv mi in
      let rec alias_checks prefix env_c items (mi : minfo) =
        List.concat_map
          (function
            | SExn (c, Some te, _) -> (
              (* `%magic` ile paketlenen istisnaların yük tipi ayrıca denetlenir: modülün
                 istisnasının yükü, imzadaki yük tipinin (modülün kendi tipleriyle) aynısı olmalı *)
              match (List.assoc_opt (prefix ^ name c ^ "%mk") pk.pvals, List.assoc_opt (name c) mi.ctors) with
              | Some t, Some ca when pk.pcast || has_abs_tvar t ->
                let te_c = unseal_te (rn_texpr env_c te pos) in
                let w = sym "%chk" in
                [ ILet
                    ( PWild,
                      mk
                        (Fun
                           ( PAnnot (PVar w, te_c),
                             mk (App (mk (Con (sym ca)) pos, mk (Var w) pos)) pos ))
                        pos ) ]
              | _ -> [])
            | (STypeR d | SType (d, false)) as it -> (
              match (d.tbody, List.assoc_opt d.tname mi.types) with
              | Alias te, Some mt ->
                let te' = (match it with STypeR _ -> te | _ -> rn_texpr env_c te pos) in
                let w = sym "%chk" in
                let ann = TECon (mt, List.map (fun v -> TEVar v) d.params) in
                [ ILet
                    ( PWild,
                      mk (Fun (PAnnot (PVar w, ann), mk (Annot (mk (Var w) pos, te')) pos)) pos ) ]
              | _ -> [])
            | SMod (n, sg) -> (
              match List.assoc_opt n mi.mods with
              | None -> []
              | Some a -> (
                match Hashtbl.find_opt registry a with
                | None -> []
                | Some sub ->
                  let items', senv' = sig_items env_c sg pos in
                  alias_checks (prefix ^ n ^ ".") (open_env senv' sub) items' sub))
            | _ -> [])
          items
      in
      let alias_checks = alias_checks "" env_c items mi in
      pending := List.rev_append (checks @ alias_checks) !pending;
      let args =
        List.map
          (fun (f, _) ->
            let pre, last = split_path f in
            let m = sub_minfo mi pre pos in
            let k = exn_kind last in
            let v =
              if k = 0 then mk (Var (sym (List.assoc last m.vals))) pos
              else begin
                let base = exn_base last (if k = 3 then 1 else k) in
                let c = sym (List.assoc base m.ctors) in
                if k = 1 then
                  mk (Fun (PVar (sym "%x"), mk (App (mk (Con c) pos, mk (Var (sym "%x")) pos)) pos)) pos
                else if k = 2 then mk (Con c) pos
                else begin
                  let nullary = List.mem_assoc (exn_base f 1 ^ "%mk0") pk.pvals in
                  mk
                    (Fun
                       ( PVar (sym "%e"),
                         mk
                           (Match
                              ( mk (Var (sym "%e")) pos,
                                [ { pat = PCon (c, (if nullary then None else Some (PVar (sym "%x"))), pos);
                                    guard = None;
                                    body =
                                      mk
                                        (App
                                           ( mk (Con (sym "%Some")) pos,
                                             if nullary then mk (Con (sym "%U")) pos
                                             else mk (Var (sym "%x")) pos ))
                                        pos };
                                  { pat = PWild; guard = None; body = mk (Con (sym "%None")) pos } ] ))
                           pos ))
                    pos
                end
              end
            in
            (* soyut tipli yükü olan istisnalar: yük tipi mühürlü modüllerde sızdığından `Obj.magic` ile verilir *)
            let magic = pk.pcast || (k <> 0 && has_abs_tvar (List.assoc f pk.pvals)) in
            if magic then mk (App (mk (Var (sym "%magic")) pos, v)) pos else v)
          pk.pvals
      in
      let c = mk (Con (sym pk.pctor)) pos in
      match args with
      | [] -> c.e
      | [ a ] -> App (c, a)
      | l -> App (c, mk (Tuple l) pos));
  unpack_hook :=
    (fun env x pk pos ->
      incr pkg_ctr;
      let abs = x ^ "%" ^ string_of_int !pkg_ctr in
      let mi = new_minfo () in
      let locals = List.map (fun (f, _) -> abs ^ "." ^ f) pk.pvals in
      Hashtbl.replace registry abs mi;
      register_names abs mi pk pos;
      List.iter
        (fun (t, params, te) ->
          if not (has_abs_tvar te) then begin
            let tn = register_alias abs mi t pos in
            pending := IType { tname = tn; params; tbody = Alias te; tpos = pos } :: !pending
          end)
        pk.palias;
      ({ env with m = SM.add x abs env.m }, pkg_pat pk locals pos))

(* ---------------------------------------------------------------- öğeler *)

let rec elab_items env prefix mi items : env * item list =
  let env, acc =
    List.fold_left
      (fun (env, acc) it ->
        let env', its = elab_item env prefix mi it in
        (env', List.rev_append its acc))
      (env, []) items
  in
  (env, List.rev acc)

and add_val env mi prefix x =
  let abs = defabs prefix x in
  mi.vals <- assoc_set mi.vals x abs;
  { env with v = SM.add x abs env.v }

and elab_item env prefix mi (it : item) : env * item list =
  let saved = !pending in
  pending := [];
  let env', its = elab_item0 env prefix mi it in
  let p = List.rev !pending in
  pending := saved;
  (env', p @ its)

and elab_item0 env prefix mi (it : item) : env * item list =
  match it with
  | IExpr e -> (env, [ IExpr (rn_expr env SS.empty e) ])
  | ILet (p, e) ->
    let e' = rn_expr env SS.empty e in
    let vars = pat_vars p in
    let p' = map_pat_vars (fun x -> sym (defabs prefix (name x))) (rn_pat env p) in
    let known = pkg_of_expr env SS.empty e in
    let env' = List.fold_left (fun en x -> add_val en mi prefix x) env vars in
    (* paket tipi bilinen üst düzey değişkenler `pv`ye mutlak adla yazılır *)
    let env' =
      let pv = List.fold_left (fun m x -> SM.remove (defabs prefix x) m) env'.pv vars in
      let pv =
        match (p, known) with
        | PVar x, Some sg -> SM.add (defabs prefix (name x)) sg pv
        | PAnnot (PVar x, TEPack (sp, cs)), _ -> SM.add (defabs prefix (name x)) (sp, cs) pv
        | _ -> pv
      in
      { env' with pv }
    in
    (env', [ ILet (p', e') ])
  | ILetRec binds ->
    let names = List.map (fun (x, _) -> name x) binds in
    let env' = List.fold_left (fun en x -> add_val en mi prefix x) env names in
    let env' =
      { env' with pv = List.fold_left (fun m x -> SM.remove (defabs prefix x) m) env'.pv names }
    in
    let binds' =
      List.map
        (fun (x, rhs) -> (sym (defabs prefix (name x)), rn_expr env' SS.empty rhs))
        binds
    in
    (env', [ ILetRec binds' ])
  | IType d ->
    let abs = defabs prefix d.tname in
    mi.types <- assoc_set mi.types d.tname abs;
    let env1 = { env with t = SM.add d.tname abs env.t } in
    (match d.tbody with
     | Variant cs ->
       let cs' =
         List.map
           (fun (c, arg) ->
             (sym (defabs prefix (name c)), Option.map (fun te -> rn_texpr env1 te d.tpos) arg))
           cs
       in
       let env2 =
         List.fold_left
           (fun en (c, _) ->
             let u = name c in
             mi.ctors <- assoc_set mi.ctors u (defabs prefix u);
             { en with c = SM.add u (defabs prefix u) en.c })
           env1 cs
       in
       mi.tctors <- assoc_set mi.tctors d.tname (List.map (fun (c, _) -> name c) cs);
       (env2, [ IType { d with tname = abs; tbody = Variant cs' } ])
     | GVariant cs ->
       let cs' =
         List.map
           (fun (c, arg, res) ->
             ( sym (defabs prefix (name c)),
               Option.map (fun te -> rn_texpr env1 te d.tpos) arg,
               rn_texpr env1 res d.tpos ))
           cs
       in
       let env2 =
         List.fold_left
           (fun en (c, _, _) ->
             let u = name c in
             mi.ctors <- assoc_set mi.ctors u (defabs prefix u);
             { en with c = SM.add u (defabs prefix u) en.c })
           env1 cs
       in
       mi.tctors <- assoc_set mi.tctors d.tname (List.map (fun (c, _, _) -> name c) cs);
       (env2, [ IType { d with tname = abs; tbody = GVariant cs' } ])
     | Record fs ->
       let fs' =
         List.map
           (fun (f, mut, te) ->
             (sym (defabs prefix (name f)), mut, rn_texpr env1 te d.tpos))
           fs
       in
       let env2 =
         List.fold_left
           (fun en (f, _, _) ->
             let u = name f in
             mi.fields <- assoc_set mi.fields u (defabs prefix u);
             { en with f = SM.add u (defabs prefix u) en.f })
           env1 fs
       in
       mi.tfields <- assoc_set mi.tfields d.tname (List.map (fun (f, _, _) -> name f) fs);
       (env2, [ IType { d with tname = abs; tbody = Record fs' } ])
     | Alias te ->
       (env1, [ IType { d with tname = abs; tbody = Alias (rn_texpr env1 te d.tpos) } ]))
  | IException (c, arg, pos) ->
    let u = name c in
    let abs = defabs prefix u in
    mi.ctors <- assoc_set mi.ctors u abs;
    let arg' = Option.map (fun te -> rn_texpr env te pos) arg in
    ({ env with c = SM.add u abs env.c }, [ IException (sym abs, arg', pos) ])
  | IModType (n, sg, _) ->
    incr mt_ctr;
    ({ env with mt = SM.add n (sg, env, !mt_ctr) env.mt }, [])
  | IOpen (path, pos) ->
    let m, _ = find_module env path pos in
    (open_env env m, [])
  | IInclude (path, pos) ->
    (* include M = open M + M'in tüm adlarını bu modülün dışa açık adlarına kat *)
    let m, _ = find_module env path pos in
    mi.vals <- List.fold_left (fun l (k, a) -> assoc_set l k a) mi.vals m.vals;
    mi.ctors <- List.fold_left (fun l (k, a) -> assoc_set l k a) mi.ctors m.ctors;
    mi.types <- List.fold_left (fun l (k, a) -> assoc_set l k a) mi.types m.types;
    mi.fields <- List.fold_left (fun l (k, a) -> assoc_set l k a) mi.fields m.fields;
    mi.mods <- List.fold_left (fun l (k, a) -> assoc_set l k a) mi.mods m.mods;
    mi.tctors <- List.fold_left (fun l (k, a) -> assoc_set l k a) mi.tctors m.tctors;
    mi.tfields <- List.fold_left (fun l (k, a) -> assoc_set l k a) mi.tfields m.tfields;
    (open_env env m, [])
  | IModule md -> elab_module env prefix mi md
  | ICoerce _ -> (env, [ it ]) (* yalnızca iç üretim; kullanıcı kaynağında bulunmaz *)

and elab_module env prefix mi (md : module_decl) : env * item list =
  let abs = defabs prefix md.mname in
  (* imza varsa gövdeyi mühürlenecek biçimde sar: `M : S = e` = `M = (e : S)` *)
  let body =
    match md.msig with
    | Some sg -> { m = MConstraint (md.mbody, sg); mepos = md.mpos }
    | None -> md.mbody
  in
  if md.mparams <> [] then begin
    let fd = { params = md.mparams; fbody = body; fenv = env } in
    if prefix <> "" then Hashtbl.replace glob_fn abs fd;
    ({ env with fn = SM.add md.mname fd env.fn }, [])
  end
  else begin
    (* gövde içinden kendi adıyla başvurular: mühürlüyse gövde `abs%impl` altındadır *)
    let self_abs = if md.msig <> None then abs ^ "%impl" else abs in
    let env_self = { env with m = SM.add md.mname self_abs env.m } in
    let _, abs', its = elab_modexpr env_self abs body md.mpos in
    mi.mods <- assoc_set mi.mods md.mname abs';
    ({ env with m = SM.add md.mname abs' env.m }, its)
  end

and elab_modexpr env abs (me : modexpr) pos : minfo * string * item list =
  match me.m with
  | MStruct items ->
    let mi' =
      match Hashtbl.find_opt registry abs with
      | Some m when Hashtbl.mem prim_mods abs -> m
      | _ -> new_minfo ()
    in
    Hashtbl.replace registry abs mi';
    let _, its = elab_items env abs mi' items in
    (mi', abs, its)
  | MPath p ->
    let mi, a = find_module env p me.mepos in
    (mi, a, [])
  | MConstraint (inner, sg) ->
    let impl_abs = abs ^ "%impl" in
    let sub, _, its = elab_modexpr env impl_abs inner pos in
    let outer, sealed = seal env abs sub sg me.mepos in
    Hashtbl.replace registry abs outer;
    (outer, abs, its @ sealed)
  | MVal (e, sg) ->
    let sg' = pkg_sig_of env SS.empty e sg me.mepos in
    let pk = get_pkg env sg' me.mepos in
    if pk.pabs <> [] then
      merr "soyut tip içeren paket yalnızca `let module ... in` ile açılabilir" me.mepos;
    let e' = rn_expr env SS.empty e in
    let mi' = new_minfo () in
    Hashtbl.replace registry abs mi';
    register_names abs mi' pk me.mepos;
    let tmp = abs ^ "%pkg" in
    let locals = List.map (fun (f, _) -> abs ^ "%v." ^ f) pk.pvals in
    let body_of l =
      mk
        (Match
           ( mk (Var (sym tmp)) me.mepos,
             [ { pat = pkg_pat pk locals me.mepos; guard = None;
                 body = mk (Var (sym l)) me.mepos } ] ))
        me.mepos
    in
    let its =
      ILet (PVar (sym tmp), e')
      :: List.map2
           (fun (f, _) l -> ILet (PVar (sym (abs ^ "." ^ f)), body_of l))
           pk.pvals locals
    in
    let its_alias =
      List.map
        (fun (t, params, te) ->
          let tn = register_alias abs mi' t me.mepos in
          IType { tname = tn; params; tbody = Alias te; tpos = me.mepos })
        pk.palias
    in
    (mi', abs, its_alias @ its)
  | MApp _ ->
    (* F(A)(B) zincirini aç *)
    let rec spine (m : modexpr) acc =
      match m.m with MApp (f, a) -> spine f (a :: acc) | _ -> (m, acc)
    in
    let head, args = spine me [] in
    let fname =
      match (head : modexpr).m with
      | MPath p -> p
      | _ -> merr "functor adı bekleniyordu" me.mepos
    in
    let fd =
      match SM.find_opt fname env.fn with
      | Some f -> f
      | None -> (
        (* niteli ad: ilk bileşen modül takma adı olabilir *)
        let abs =
          match String.index_opt fname '.' with
          | Some i -> (
            let first = String.sub fname 0 i and rest = String.sub fname i (String.length fname - i) in
            match SM.find_opt first env.m with Some a -> a ^ rest | None -> fname)
          | None -> fname
        in
        match Hashtbl.find_opt glob_fn abs with
        | Some f -> f
        | None -> merr (Printf.sprintf "`%s` adlı functor tanımlı değil" fname) me.mepos)
    in
    if List.length args <> List.length fd.params then
      merr
        (Printf.sprintf "`%s` functor'ı %d argüman alır, %d verildi" fname
           (List.length fd.params) (List.length args))
        me.mepos;
    (* argüman bir yol ya da satır içi modül ifadesi (`F(struct ... end)`) olabilir;
       ikincisi `abs%argN` adı altında önce elabore edilir ve öğeleri functor gövdesinden önce gelir *)
    let arg_its = ref [] in
    let arg_no = ref 0 in
    let arg_abs =
      List.map
        (fun (a : modexpr) ->
          match a.m with
          | MPath p -> (find_module env p a.mepos, p)
          | _ ->
            let aabs = abs ^ "%arg" ^ string_of_int !arg_no in
            incr arg_no;
            let ami, aa, its = elab_modexpr env aabs a pos in
            arg_its := !arg_its @ its;
            ((ami, aa), "struct ... end"))
        args
    in
    let env_f =
      List.fold_left2
        (fun e (px, _) ((_, a), _) -> { e with m = SM.add px a e.m })
        fd.fenv fd.params arg_abs
    in
    (* argümanları parametre imzalarına karşı denetle *)
    let checks =
      List.concat
        (List.map2
           (fun (_, psig) ((amod, _), apath) ->
             match psig with
             | Some sg -> (
               try check_sig env_f sg amod me.mepos
               with Compile_error (m, p) ->
                 merr
                   (Printf.sprintf
                      "`%s` argümanı `%s` functor'unun parametre imzasını sağlamıyor: %s"
                      apath fname m)
                   p)
             | None -> [])
           fd.params arg_abs)
    in
    let sub, abs', its = elab_modexpr env_f abs fd.fbody pos in
    (sub, abs', !arg_its @ checks @ its)

(* ---------------------------------------------------------------- dışa açık *)

(* Yerleşiklerden gelen `String.length` gibi nitelikli adları modül olarak kaydeder. *)
let register_prim_modules (names : string list) =
  List.iter
    (fun n ->
      if is_qualified n then begin
        let i = String.rindex n '.' in
        let pre = String.sub n 0 i and last = String.sub n (i + 1) (String.length n - i - 1) in
        Hashtbl.replace prim_mods pre ();
        let mi =
          match Hashtbl.find_opt registry pre with
          | Some m -> m
          | None ->
            let m = new_minfo () in
            Hashtbl.replace registry pre m;
            m
        in
        mi.vals <- assoc_set mi.vals last n;
        root_mi.mods <- assoc_set root_mi.mods pre pre;
        root_env := { !root_env with m = SM.add pre pre !root_env.m }
      end)
    names

(* Üretilen paket kodunun kullandığı `Obj.magic` ilk (prelude) programda `%magic` adına bağlanır:
   kullanıcı sonradan `Obj`u gölgelese de paketler bozulmaz. *)
let magic_done = ref false

let elab_program (items : item list) : item list =
  let out = ref [] in
  if not !magic_done then begin
    magic_done := true;
    out := [ ILet (PVar (sym "%magic"), mk (Var (sym "Obj.magic")) no_pos) ]
  end;
  List.iter
    (fun it ->
      let env', its = elab_item !root_env "" root_mi it in
      root_env := env';
      out := List.rev_append its !out)
    items;
  List.rev !out
