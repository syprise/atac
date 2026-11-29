(* Hindley-Milner tip çıkarımı (seviye tabanlı genelleme, value restriction). *)

open Syntax

type ty =
  | TyVar of tv ref
  | TyGen of int
  | TyCon of string * ty list
  | TyArrow of ty * ty
  | TyTuple of ty list

and tv =
  | Unbound of int * int (* id, seviye *)
  | Link of ty

type scheme = { n : int; ty : ty }

let arrow a b = TyArrow (a, b)
let t0 n = TyCon (n, [])
let t_int = t0 "int"
let t_float = t0 "float"
let t_bool = t0 "bool"
let t_string = t0 "string"
let t_char = t0 "char"
let t_unit = t0 "unit"
let mono ty = { n = 0; ty }

let rec repr t =
  match t with
  | TyVar ({ contents = Link l } as r) ->
    let res = repr l in
    r := Link res;
    res
  | _ -> t

(* ---------------------------------------------------------------- satır (row) tipleri

   Polimorfik varyant tipi `TyCon ("%pv", [satır])`; satır, etiket alanlarının zinciridir:
     `TyCon ("%rf:A", [varlık; yük; geri_kalan])` ve kuyruk `TyCon ("%rnil", [])` (kapalı) ya da bir tip değişkeni (açık).
   Varlık `TyCon ("%pre", [])` (kesin var), `TyCon ("%abs", [])` (yok) ya da çözülmemiş bir değişkendir ("belki":
   `[< ...]` üst sınırındaki etiketler). Etiketsiz yük `unit`tir. *)

let is_rf n = String.length n > 4 && String.sub n 0 4 = "%rf:"
let is_row_con n = n = "%rnil" || is_rf n
let rf_tag n = String.sub n 4 (String.length n - 4)
let t_pre = TyCon ("%pre", [])
let t_abs = TyCon ("%abs", [])
let t_rnil = TyCon ("%rnil", [])
let mk_pv row = TyCon ("%pv", [ row ])

(* satırı (etiket, varlık, yük) listesine ve kuyruğa ayırır *)
let rec row_split t =
  match repr t with
  | TyCon (n, [ p; pl; rest ]) when is_rf n ->
    let fs, tl = row_split rest in
    ((rf_tag n, p, pl) :: fs, tl)
  | t -> ([], t)

let build_row fs tl =
  List.fold_right (fun (tag, p, pl) acc -> TyCon ("%rf:" ^ tag, [ p; pl; acc ])) fs tl

let is_abs p = match repr p with TyCon ("%abs", []) -> true | _ -> false
let is_pre p = match repr p with TyCon ("%pre", []) -> true | _ -> false

(* ---------------------------------------------------------------- yazdırma *)

type namer = {
  names : (int, string) Hashtbl.t;
  weak : bool;
  shared : (int, int) Hashtbl.t; (* satır kuyruğu değişkeni -> tipte kaç kez geçtiği *)
  aliased : (int, unit) Hashtbl.t; (* `as 'a` ile adlandırılmış satır değişkenleri *)
}

let new_namer () = { names = Hashtbl.create 8; weak = false; shared = Hashtbl.create 4; aliased = Hashtbl.create 4 }
let new_weak_namer () = { names = Hashtbl.create 8; weak = true; shared = Hashtbl.create 4; aliased = Hashtbl.create 4 }

(* anahtar: tip değişkeni için id >= 0, Gen(i) için -(i+1) *)
let name_for nm key =
  match Hashtbl.find_opt nm.names key with
  | Some s -> s
  | None ->
    let n = Hashtbl.length nm.names in
    let c = Char.chr (Char.code 'a' + (n mod 26)) in
    let q = if nm.weak && key >= 0 then "'_" else "'" in
    let s =
      if n < 26 then Printf.sprintf "%s%c" q c
      else Printf.sprintf "%s%c%d" q c (n / 26)
    in
    Hashtbl.add nm.names key s;
    s

let strip_sk n = match String.index_opt n '#' with Some i -> String.sub n 0 i | None -> n

let pv_key t =
  match repr t with
  | TyVar { contents = Unbound (id, _) } -> Some id
  | TyGen i -> Some (-(i + 1))
  | _ -> None

let rec count_tails nm t =
  match repr t with
  | TyCon ("%pv", [ row ]) ->
    let fs, tl = row_split row in
    (match pv_key tl with
     | Some k ->
       let c = match Hashtbl.find_opt nm.shared k with Some c -> c | None -> 0 in
       Hashtbl.replace nm.shared k (c + 1)
     | None -> ());
    List.iter (fun (_, p, pl) -> if not (is_abs p) then count_tails nm pl) fs
  | TyCon (_, args) -> List.iter (count_tails nm) args
  | TyArrow (a, b) -> count_tails nm a; count_tails nm b
  | TyTuple ts -> List.iter (count_tails nm) ts
  | _ -> ()

let rec show nm prec t =
  match repr t with
  | TyVar { contents = Unbound (id, _) } -> name_for nm id
  | TyVar _ -> assert false
  | TyGen i -> name_for nm (-(i + 1))
  | TyCon ("%pv", [ row ]) -> show_pv nm row
  | TyCon (n, []) -> strip_sk n
  | TyCon ("%app", [ f; a ]) -> show nm 2 a ^ " " ^ show nm 2 f
  | TyCon (n, [ a ]) when is_label_con n -> n ^ ":" ^ show nm 2 a (* ok alanı dışında: `~x:t` *)
  | TyCon (n, [ a ]) ->
    let s = show nm 2 a in
    s ^ " " ^ n
  | TyCon (n, args) ->
    let parts = List.map (show nm 0) args in
    "(" ^ String.concat ", " parts ^ ") " ^ n
  | TyArrow (a, b) ->
    let l =
      match repr a with
      | TyCon (n, [ x ]) when is_label_con n ->
        (* `~x:t` -> `x:t`; `?x:t` (iç tip `t option`) -> `?x:t` *)
        let x = if n.[0] = '?' then (match repr x with TyCon ("option", [ y ]) -> y | y -> y) else x in
        (if n.[0] = '?' then n else String.sub n 1 (String.length n - 1)) ^ ":" ^ show nm 1 x
      | _ -> show nm 1 a
    in
    let r = show nm 0 b in
    let s = l ^ " -> " ^ r in
    if prec > 0 then "(" ^ s ^ ")" else s
  | TyTuple ts ->
    let parts = List.map (show nm 2) ts in
    let s = String.concat " * " parts in
    if prec > 1 then "(" ^ s ^ ")" else s


and show_pv nm row =
  let fs, tl = row_split row in
  let fs = List.filter (fun (_, p, _) -> not (is_abs p)) fs in
  let fs = List.sort (fun (a, _, _) (b, _, _) -> compare a b) fs in
  let tag (g, _, pl) =
    "`" ^ g ^ (match repr pl with TyCon ("unit", []) -> "" | _ -> " of " ^ show nm 1 pl)
  in
  let tags = String.concat " | " (List.map tag fs) in
  let closed = (match repr tl with TyCon ("%rnil", []) -> true | _ -> false) in
  let body =
    if closed then begin
      if List.for_all (fun (_, p, _) -> is_pre p) fs then "[ " ^ tags ^ " ]"
      else begin
        let lo = List.filter (fun (_, p, _) -> is_pre p) fs in
        "[< " ^ tags
        ^ (if lo = [] then "" else " > " ^ String.concat " " (List.map (fun (g, _, _) -> "`" ^ g) lo))
        ^ " ]"
      end
    end
    else begin
      let pre = (match repr tl with TyVar _ when nm.weak -> "_" | _ -> "") in
      if fs = [] then pre ^ "[> ]" else pre ^ "[> " ^ tags ^ " ]"
    end
  in
  match (if closed then None else pv_key tl) with
  | Some k when (match Hashtbl.find_opt nm.shared k with Some c -> c >= 2 | None -> false) ->
    if Hashtbl.mem nm.aliased k then name_for nm k
    else begin
      Hashtbl.replace nm.aliased k ();
      "(" ^ body ^ " as " ^ name_for nm k ^ ")"
    end
  | _ -> body

let show_type nm t =
  Hashtbl.reset nm.shared;
  Hashtbl.reset nm.aliased;
  count_tails nm t;
  show nm 0 t
let show_scheme s = show_type (new_weak_namer ()) s.ty

(* ---------------------------------------------------------------- tablolar *)

type ctor_info = {
  ty_name : string;
  cn : int; (* tip parametre sayısı *)
  arg : ty option;
  res : ty;
  gadt : bool; (* GADT biçiminde bildirildi: desende yerel tip eşitlikleri doğurabilir *)
  univ : int list;
    (* paket yapıcılarında çok biçimli `val` değişkenleri (`p%a`): desende varoluşsal değil, `poli#N`
       katı tipi olur ve desen değişkenlerinin tipinde şemaya genelleştirilir *)
}

type field_info = {
  f_ty_name : string;
  f_arity : int;
  f_idx : int;
  f_mut : bool;
  f_ty : ty; (* TyGen'li alan tipi *)
  f_res : ty; (* kayıt tipi *)
}

type tycon_info = {
  arity : int;
  alias : (string list * texpr) option;
  ctors : sym list;
}

type st = {
  mutable next_id : int;
  mutable level : int;
  mutable env : (sym * scheme) list; (* üst düzey ortam *)
  ctors : (sym, ctor_info) Hashtbl.t;
  tycons : (string, tycon_info) Hashtbl.t;
  fields : (sym, field_info) Hashtbl.t;
  records : (string, sym list) Hashtbl.t; (* kayıt tipi -> alanlar, bildirim sırasıyla *)
}

type item_type =
  | Values of (sym * scheme) list
  | ExprT of ty
  | TypeDecl of string
  | ExnDecl of string
  | NoPrint

exception Mismatch
exception Occurs

let terr pos msg = raise (Type_error (msg, pos))

(* Özyinelemeli polimorfik varyant kısaltmaları (`type t = [ `Leaf | `Node of t * t ]`): ad -> gövde tipi (parametreler
   TyGen i). Tip adı adsal kalır; bir varyant satırıyla birleşirken ancak bir düzey açılır (ardışık açılım sonsuz olmaz). *)
let rec_tbl : (string, ty) Hashtbl.t = Hashtbl.create 8

let create () =
  Hashtbl.reset rec_tbl;
  let st =
    {
      next_id = 0;
      level = 0;
      env = [];
      ctors = Hashtbl.create 64;
      tycons = Hashtbl.create 32;
      fields = Hashtbl.create 32;
      records = Hashtbl.create 16;
    }
  in
  List.iter
    (fun (n, a) ->
      Hashtbl.replace st.tycons n { arity = a; alias = None; ctors = [] })
    [ ("int", 0); ("float", 0); ("bool", 0); ("string", 0); ("char", 0); ("unit", 0);
      ("list", 1); ("ref", 1); ("exn", 0); ("array", 1) ];
  let nil = sym "[]" and cons = sym "::" in
  Hashtbl.replace st.tycons "list" { arity = 1; alias = None; ctors = [ nil; cons ] };
  let lst = TyCon ("list", [ TyGen 0 ]) in
  Hashtbl.replace st.ctors nil { ty_name = "list"; cn = 1; arg = None; res = lst; gadt = false; univ = [] };
  Hashtbl.replace st.ctors cons
    { ty_name = "list"; cn = 1; arg = Some (TyTuple [ TyGen 0; lst ]); res = lst; gadt = false; univ = [] };
  st

(* ---------------------------------------------------------------- temel işlemler *)

let fresh st =
  st.next_id <- st.next_id + 1;
  TyVar (ref (Unbound (st.next_id, st.level)))

let generalize st t =
  let map : (int, int) Hashtbl.t = Hashtbl.create 8 in
  let rec walk t =
    match repr t with
    | TyVar ({ contents = Unbound (id, lvl) } as r) ->
      if lvl > st.level then begin
        let idx =
          match Hashtbl.find_opt map id with
          | Some i -> i
          | None ->
            let i = Hashtbl.length map in
            Hashtbl.add map id i;
            i
        in
        TyGen idx
      end
      else TyVar r
    | TyVar _ -> assert false
    | TyCon (n, args) -> TyCon (n, List.map walk args)
    | TyArrow (a, b) ->
      let a' = walk a in
      let b' = walk b in
      TyArrow (a', b')
    | TyTuple ts -> TyTuple (List.map walk ts)
    | TyGen _ as g -> g
  in
  let ty = walk t in
  { n = Hashtbl.length map; ty }

let rec lower_levels st t =
  match repr t with
  | TyVar ({ contents = Unbound (id, l) } as r) ->
    if l > st.level then r := Unbound (id, st.level)
  | TyVar _ -> ()
  | TyCon (_, args) -> List.iter (lower_levels st) args
  | TyArrow (a, b) -> lower_levels st a; lower_levels st b
  | TyTuple ts -> List.iter (lower_levels st) ts
  | TyGen _ -> ()

let rec subst vars t =
  match repr t with
  | TyGen i -> vars.(i)
  | TyCon (n, args) -> TyCon (n, List.map (subst vars) args)
  | TyArrow (a, b) ->
    let a' = subst vars a in
    let b' = subst vars b in
    TyArrow (a', b')
  | TyTuple ts -> TyTuple (List.map (subst vars) ts)
  | TyVar _ as v -> v

let instantiate st s =
  if s.n = 0 then s.ty
  else begin
    let vars = Array.init s.n (fun _ -> fresh st) in
    subst vars s.ty
  end

(* ---------------------------------------------------------------- birleştirme *)

let rec occurs_adjust v level t =
  match repr t with
  | TyVar r ->
    if r == v then raise Occurs
    else begin
      match !r with
      | Unbound (id, l) when l > level -> r := Unbound (id, level)
      | _ -> ()
    end
  | TyCon (_, args) -> List.iter (occurs_adjust v level) args
  | TyArrow (a, b) -> occurs_adjust v level a; occurs_adjust v level b
  | TyTuple ts -> List.iter (occurs_adjust v level) ts
  | TyGen _ -> ()

let bind v t =
  let level = match !v with Unbound (_, l) -> l | Link _ -> assert false in
  occurs_adjust v level t;
  v := Link t

(* Yerel tip eşitlikleri (GADT): soyut (skolem) tip adı -> tip. Yalnızca bir eşleştirme kolu
   boyunca geçerlidir; kol bitince önceki liste geri yüklenir. *)
let eqs : (string * ty) list ref = ref []

let is_sk n = String.contains n '#'

let rec norm t =
  let t = repr t in
  match t with
  | TyCon (n, []) when !eqs <> [] -> (
    match List.assoc_opt n !eqs with Some u -> norm u | None -> t)
  | _ -> t

let add_eq n t =
  let t = norm t in
  match t with
  | TyCon (m, []) when m = n -> ()
  | _ ->
    let rec mentions u =
      match repr u with
      | TyCon (m, args) -> (m = n && args = []) || List.exists mentions args
      | TyArrow (x, y) -> mentions x || mentions y
      | TyTuple ts -> List.exists mentions ts
      | _ -> false
    in
    if mentions t then raise Mismatch;
    eqs := (n, t) :: !eqs

(* Varoluşsal tipler (GADT yapıcısının sonuç tipinde geçmeyen değişkenler; paketlerin soyut tipleri):
   desenle açıldığında yaratılan katı tip adları. Açıldıkları kapsamdan (kol/işlev/let gövdesi)
   sonuç tipi ya da çevredeki bir değişken aracılığıyla kaçamazlar. *)
let ex_new : string list ref = ref []

let with_ex f =
  let saved = !ex_new in
  ex_new := [];
  let r = f () in
  let ids = !ex_new in
  ex_new := saved;
  (r, ids)

let rec ex_mentions ids t =
  match repr t with
  | TyCon (n, args) -> List.mem n ids || List.exists (ex_mentions ids) args
  | TyArrow (a, b) -> ex_mentions ids a || ex_mentions ids b
  | TyTuple ts -> List.exists (ex_mentions ids) ts
  | _ -> false

let ex_check ids env (t : ty) pos =
  if ids <> [] then begin
    let esc id = ex_mentions [ id ] t || List.exists (fun (_, sc) -> ex_mentions [ id ] sc.ty) env in
    if List.exists esc ids then
      terr pos
        "Varoluşsal tip (paketin soyut tipi) açıldığı kapsamdan kaçıyor: sonuç tipinde ya da çevredeki bir değişkenin tipinde geçemez"
  end

(* Satır birleştirme (Rémy): ortak etiketlerde varlık ve yük birleştirilir; yalnızca bir yanda olan etiketler diğer yanın
   kuyruğuna eklenir (kuyruk açıksa) ya da o yanda "yok" olmak zorundadır (kapalıysa). *)
let row_note = ref ""
let row_ctr = ref 1000000000

let fresh_row_var level =
  incr row_ctr;
  TyVar (ref (Unbound (!row_ctr, level)))

let tail_level t = match repr t with TyVar { contents = Unbound (_, l) } -> l | _ -> max_int

let unify_row uf a b =
  let f1, t1 = row_split a and f2, t2 = row_split b in
  let find tag l = List.find_opt (fun (g, _, _) -> g = tag) l in
  List.iter
    (fun (tag, p1, pl1) ->
      match find tag f2 with
      | Some (_, p2, pl2) ->
        (try uf p1 p2
         with Mismatch ->
           row_note := Printf.sprintf "`%s etiketi birinde var, diğerinde yok" tag;
           raise Mismatch);
        (try uf pl1 pl2
         with Mismatch ->
           if !row_note = "" then row_note := Printf.sprintf "`%s etiketinin yük tipleri uyuşmuyor" tag;
           raise Mismatch)
      | None -> ())
    f1;
  let only1 = List.filter (fun (g, _, _) -> find g f2 = None) f1 in
  let only2 = List.filter (fun (g, _, _) -> find g f1 = None) f2 in
  let absent fs =
    List.iter
      (fun (tag, p, _) ->
        try uf p t_abs
        with Mismatch ->
          row_note := Printf.sprintf "`%s etiketine diğer tip izin vermiyor" tag;
          raise Mismatch)
      fs
  in
  match (t1, t2) with
  | TyVar x, TyVar y when x == y ->
    (match only1 @ only2 with
     | (tag, _, _) :: _ ->
       row_note := Printf.sprintf "`%s etiketi yalnızca bir yanda var" tag;
       raise Mismatch
     | [] -> ())
  | TyVar x, TyVar y ->
    let tl = fresh_row_var (min (tail_level t1) (tail_level t2)) in
    bind x (build_row only2 tl);
    bind y (build_row only1 tl)
  | TyVar x, _ ->
    absent only1;
    bind x (build_row only2 t_rnil)
  | _, TyVar y ->
    absent only2;
    bind y (build_row only1 t_rnil)
  | _ ->
    absent only1;
    absent only2

let expand_rec n args =
  match Hashtbl.find_opt rec_tbl n with
  | Some body -> subst (Array.of_list args) body
  | None -> TyCon (n, args)

let rec norm_rec t =
  match repr t with
  | TyCon (n, args) when Hashtbl.mem rec_tbl n -> norm_rec (expand_rec n args)
  | t -> t

let rec unify a b =
  let a = repr a and b = repr b in
  match (a, b) with
  | TyVar x, TyVar y when x == y -> ()
  | TyVar x, _ -> bind x b
  | _, TyVar y -> bind y a
  | _ ->
    let na = norm a and nb = norm b in
    if na != a || nb != b then unify na nb
    else begin
      match (a, b) with
      | TyCon (n1, _), TyCon (n2, _) when is_row_con n1 && is_row_con n2 -> unify_row unify a b
      | TyCon (n1, a1), TyCon (n2, a2)
        when n1 = n2 && List.length a1 = List.length a2 ->
        List.iter2 unify a1 a2
      | TyCon (n, args), _ when Hashtbl.mem rec_tbl n -> unify (expand_rec n args) b
      | _, TyCon (n, args) when Hashtbl.mem rec_tbl n -> unify a (expand_rec n args)
      | TyArrow (a1, b1), TyArrow (a2, b2) -> unify a1 a2; unify b1 b2
      | TyTuple x, TyTuple y when List.length x = List.length y ->
        List.iter2 unify x y
      | _ -> raise Mismatch
    end

(* Desen birleştirmesi: soyut tipler ile somut tipler arasındaki uyuşmazlık, kol için
   yerel bir eşitlik olarak kaydedilir. *)
let rec unify_g a b =
  let a = repr a and b = repr b in
  match (a, b) with
  | TyVar x, TyVar y when x == y -> ()
  | TyVar x, _ -> bind x b
  | _, TyVar y -> bind y a
  | _ ->
    let na = norm a and nb = norm b in
    if na != a || nb != b then unify_g na nb
    else begin
      match (a, b) with
      | TyCon (n1, _), TyCon (n2, _) when is_row_con n1 && is_row_con n2 -> unify_row unify_g a b
      | TyCon (n1, []), TyCon (n2, []) when n1 = n2 && not (Hashtbl.mem rec_tbl n1) -> ()
      | TyCon (n1, a1), TyCon (n2, a2) when n1 = n2 && Hashtbl.mem rec_tbl n1 && List.length a1 = List.length a2 ->
        List.iter2 unify_g a1 a2
      | TyCon (n, args), _ when Hashtbl.mem rec_tbl n -> unify_g (expand_rec n args) b
      | _, TyCon (n, args) when Hashtbl.mem rec_tbl n -> unify_g a (expand_rec n args)
      | TyCon (n, []), t when is_sk n -> add_eq n t
      | t, TyCon (n, []) when is_sk n -> add_eq n t
      | TyCon (n1, a1), TyCon (n2, a2)
        when n1 = n2 && List.length a1 = List.length a2 ->
        List.iter2 unify_g a1 a2
      | TyArrow (a1, b1), TyArrow (a2, b2) -> unify_g a1 a2; unify_g b1 b2
      | TyTuple x, TyTuple y when List.length x = List.length y ->
        List.iter2 unify_g x y
      | _ -> raise Mismatch
    end

let note_suffix () = if !row_note = "" then "" else " (" ^ !row_note ^ ")"

let unify_at pos expected actual =
  row_note := "";
  try unify expected actual
  with (Mismatch | Occurs) as e ->
    let nm = new_namer () in
    let a = show_type nm actual in
    let x = show_type nm expected in
    let msg =
      match e with
      | Occurs ->
        Printf.sprintf
          "Bu ifade sonsuz (özyinelemeli) bir tip oluşturur: `%s` ile `%s` birleştirilemez"
          a x
      | _ -> Printf.sprintf "Bu ifadenin tipi `%s` ama `%s` bekleniyordu%s" a x (note_suffix ())
    in
    terr pos msg

let unify_pat_at pos expected actual =
  row_note := "";
  try unify_g expected actual
  with (Mismatch | Occurs) ->
    let nm = new_namer () in
    terr pos
      (Printf.sprintf "Bu desenin tipi `%s` ama `%s` bekleniyordu%s"
         (show_type nm actual) (show_type nm expected) (note_suffix ()))

(* ---------------------------------------------------------------- tip ifadeleri *)

let rec te_mentions n te =
  match te with
  | TEVar _ | TEPack _ -> false
  | TECon (m, args) -> m = n || List.exists (te_mentions n) args
  | TEArrow (a, b) -> te_mentions n a || te_mentions n b
  | TETuple ts -> List.exists (te_mentions n) ts

let is_pv_item pre n = String.length n >= String.length pre && String.sub n 0 (String.length pre) = pre

let rec conv_type st te (vars : (string, ty) Hashtbl.t) allow_new pos : ty =
  match te with
  | TEVar v -> (
    match Hashtbl.find_opt vars v with
    | Some t -> t
    | None ->
      if allow_new then begin
        let t = fresh st in
        Hashtbl.add vars v t;
        t
      end
      else terr pos (Printf.sprintf "'%s tip değişkeni tanımlı değil" v))
  | TEArrow (a, b) ->
    let a' = conv_type st a vars allow_new pos in
    let b' = conv_type st b vars allow_new pos in
    TyArrow (a', b')
  | TETuple ts ->
    TyTuple (List.map (fun t -> conv_type st t vars allow_new pos) ts)
  | TEPack _ -> failwith "TEPack elaborasyondan sonra kalmamalı"
  | TECon ("%pv", items) -> conv_pv st items vars allow_new pos
  | TECon (n, [ a ]) when is_label_con n -> TyCon (n, [ conv_type st a vars allow_new pos ])
  | TECon ("%exn", []) -> TyCon ("exn", []) (* üretilen kod: kullanıcı `type exn = ...` ile gölgelese de yerleşik exn *)
  | TECon (name, args) -> (
    let info =
      match Hashtbl.find_opt st.tycons name with
      | Some i -> i
      | None -> terr pos (Printf.sprintf "`%s` adlı tip tanımlı değil" name)
    in
    if List.length args <> info.arity then
      terr pos
        (Printf.sprintf "`%s` tipi %d tip argümanı alır, %d verildi" name
           info.arity (List.length args));
    let targs = List.map (fun a -> conv_type st a vars allow_new pos) args in
    match info.alias with
    | Some (params, body) ->
      let m = Hashtbl.create 8 in
      List.iter2 (fun p t -> Hashtbl.replace m p t) params targs;
      conv_type st body m false pos
    | None -> TyCon (name, targs))

(* Polimorfik varyant tip ifadesi: `%pv` öğeleri `%k:=`/`%k:>`/`%k:<` (tür), `%t:A` (etiket, yük tipi), `%lo:A` (`[< ... > `A]`
   alt sınırı) ve `%inh` (kalıtılan varyant tipi) olur. Türler: `[ ... ]` tam (kapalı, hepsi var), `[> ... ]` alt sınır
   (açık, hepsi var), `[< ... ]` üst sınır (kapalı, etiketler "belki"; `> ` ile verilenler var). Açık satır değişkeni her
   dönüşümde tazedir (tip kısaltmalarında bile; OCaml'da bu hatadır). *)
and conv_pv st items vars allow_new pos : ty =
  let kind =
    match items with
    | TECon (k, []) :: _ when is_pv_item "%k:" k -> k.[3]
    | _ -> '='
  in
  let lo =
    List.filter_map (function TECon (n, []) when is_pv_item "%lo:" n -> Some (String.sub n 4 (String.length n - 4)) | _ -> None) items
  in
  let acc : (string * ty * ty) list ref = ref [] in
  let add tag pres pl =
    match List.find_opt (fun (g, _, _) -> g = tag) !acc with
    | Some (_, p0, pl0) ->
      (try unify p0 pres; unify pl0 pl
       with Mismatch | Occurs -> terr pos (Printf.sprintf "`%s etiketi farklı yük tipleriyle bildirilmiş" tag))
    | None -> acc := !acc @ [ (tag, pres, pl) ]
  in
  List.iter
    (fun it ->
      match it with
      | TECon (n, [ te ]) when is_pv_item "%t:" n ->
        let tag = String.sub n 3 (String.length n - 3) in
        let pl = conv_type st te vars allow_new pos in
        let pres = if kind = '<' && not (List.mem tag lo) then fresh st else t_pre in
        add tag pres pl
      | TECon ("%inh", [ te ]) -> (
        match repr (conv_type st te vars allow_new pos) with
        | TyCon ("%pv", [ row ]) ->
          let fs, tl = row_split row in
          (match repr tl with
           | TyCon ("%rnil", []) -> ()
           | _ -> terr pos "Kalıtılan polimorfik varyant tipi kapalı olmalı");
          List.iter (fun (g, p, pl) -> if not (is_abs p) then add g (if kind = '<' then fresh st else t_pre) pl) fs
        | _ -> terr pos "`[ t | ... ]` biçiminde kalıtılan tip bir polimorfik varyant tipi olmalı")
      | _ -> ())
    items;
  let tail = if kind = '>' then fresh st else t_rnil in
  mk_pv (build_row !acc tail)

(* ---------------------------------------------------------------- desenler *)

let lookup_ctor st c pos =
  match Hashtbl.find_opt st.ctors c with
  | Some i -> i
  | None -> terr pos (Printf.sprintf "`%s` adlı yapıcı tanımlı değil" (name c))

let lookup_field st f pos =
  match Hashtbl.find_opt st.fields f with
  | Some i -> i
  | None -> terr pos (Printf.sprintf "`%s` adlı kayıt alanı tanımlı değil" (name f))

(* Alan listesinin tek bir kayıt tipine ait olduğunu denetler; örneklenmiş
   (kayıt tipi, alan tipi çifti) döndürür. *)
let record_inst st fs pos : ty * (field_info -> ty) =
  match fs with
  | [] -> terr pos "boş kayıt"
  | f0 :: _ ->
    let i0 = lookup_field st f0 pos in
    List.iter
      (fun f ->
        let i = lookup_field st f pos in
        if i.f_ty_name <> i0.f_ty_name then
          terr pos
            (Printf.sprintf "`%s` alanı `%s` tipine ait değil" (name f) i0.f_ty_name))
      fs;
    let vars = Array.init i0.f_arity (fun _ -> fresh st) in
    (subst vars i0.f_res, fun i -> subst vars i.f_ty)

let is_pv_name c = String.length c > 3 && String.sub c 0 3 = "PV_"
let pv_tag (c : sym) = let n = name c in String.sub n 3 (String.length n - 3)

(* desen yalnızca etiket desenlerinin (or ile birleşmiş) birleşimiyse etiket adları, değilse [] *)
let pv_alts p =
  let rec strip p = match p with PAs (q, _) | PAnnot (q, _) -> strip q | _ -> p in
  let rec alts p = match strip p with POr (a, b) -> alts a @ alts b | q -> [ q ] in
  let ps = alts p in
  if List.for_all (function PCon (c, _, _) -> is_pv_name (name c) | _ -> false) ps then
    List.fold_left
      (fun acc q -> match q with PCon (c, _, _) -> let g = pv_tag c in if List.mem g acc then acc else acc @ [ g ] | _ -> acc)
      [] ps
  else []

let rec infer_pat st p expected binds ctx : (sym * ty) list =
  match p with
  | PWild -> binds
  | PVar x ->
    if List.mem_assoc x binds then
      terr ctx
        (Printf.sprintf "`%s` bu desende birden fazla kez bağlanıyor" (name x));
    (x, expected) :: binds
  | PInt _ -> unify_at ctx expected t_int; binds
  | PStr _ -> unify_at ctx expected t_string; binds
  | PChar _ | PCharRange _ -> unify_at ctx expected t_char; binds
  | PBool _ -> unify_at ctx expected t_bool; binds
  | PUnit -> unify_at ctx expected t_unit; binds
  | PTuple ps ->
    let vars = List.map (fun _ -> fresh st) ps in
    unify_at ctx expected (TyTuple vars);
    List.fold_left2 (fun b p v -> infer_pat st p v b ctx) binds ps vars
  | PRecord (fs, pos) ->
    let rty, fty = record_inst st (List.map fst fs) pos in
    unify_at pos expected rty;
    List.fold_left
      (fun b (f, p) -> infer_pat st p (fty (lookup_field st f pos)) b pos)
      binds fs
  | PAs (p, x) when pv_alts p <> [] ->
    (* `(`A | `B) as x`: x'in tipi yalnızca bu etiketleri içeren açık tiptir (OCaml'daki gibi daralır) *)
    if List.mem_assoc x binds then
      terr ctx
        (Printf.sprintf "`%s` bu desende birden fazla kez bağlanıyor" (name x));
    let b = infer_pat st p expected binds ctx in
    let fs, _ = (match norm_rec expected with TyCon ("%pv", [ row ]) -> row_split row | _ -> ([], t_rnil)) in
    let fields = List.filter_map (fun g -> match List.find_opt (fun (h, _, _) -> h = g) fs with Some (_, _, pl) -> Some (g, t_pre, pl) | None -> None) (pv_alts p) in
    (x, mk_pv (build_row fields (fresh st))) :: b
  | PAs (p, x) ->
    if List.mem_assoc x binds then
      terr ctx
        (Printf.sprintf "`%s` bu desende birden fazla kez bağlanıyor" (name x));
    infer_pat st p expected ((x, expected) :: binds) ctx
  | PAnnot (p, te) ->
    let t = conv_type st te (Hashtbl.create 4) true ctx in
    unify_at ctx t expected;
    infer_pat st p expected binds ctx
  | POr (l, r) ->
    let b1 = infer_pat st l expected [] ctx in
    let b2 = infer_pat st r expected [] ctx in
    List.iter
      (fun (x, t1) ->
        match List.assoc_opt x b2 with
        | Some t2 -> unify_at ctx t1 t2
        | None ->
          terr ctx
            (Printf.sprintf "`%s` or-desenin her iki tarafında da bağlanmalı"
               (name x)))
      b1;
    List.iter
      (fun (y, _) ->
        if not (List.mem_assoc y b1) then
          terr ctx
            (Printf.sprintf "`%s` or-desenin her iki tarafında da bağlanmalı"
               (name y)))
      b2;
    List.fold_left
      (fun acc (x, t) ->
        if List.mem_assoc x acc then
          terr ctx
            (Printf.sprintf "`%s` bu desende birden fazla kez bağlanıyor"
               (name x));
        (x, t) :: acc)
      binds b1
  | PCon (c, arg, pos) when is_pv_name (name c) ->
    (* etiket deseni: yalnızca etiketi bilen açık satır; kapatma `close_col` ile (kollar bitince) yapılır *)
    let pl = fresh st in
    let pres = fresh st in
    let tl = fresh st in
    let tag = pv_tag c in
    unify_pat_at pos expected (mk_pv (TyCon ("%rf:" ^ tag, [ pres; pl; tl ])));
    if is_abs pres then
      terr pos
        (Printf.sprintf "Bu desen `%s etiketini eşler ama eşlenen değerin tipi bu etikete izin vermiyor" tag);
    (match arg with Some p -> infer_pat st p pl binds pos | None -> binds)
  | PCon (c, arg, pos) -> (
    let info = lookup_ctor st c pos in
    let vars = Array.init info.cn (fun _ -> fresh st) in
    (* GADT yapıcısında sonuç tipinde geçmeyen (varoluşsal) değişkenler katı tip olur *)
    if info.gadt then begin
      let rec gens acc t =
        match t with
        | TyGen i -> i :: acc
        | TyCon (_, l) | TyTuple l -> List.fold_left gens acc l
        | TyArrow (a, b) -> gens (gens acc a) b
        | _ -> acc
      in
      let in_res = gens [] info.res in
      let in_arg = match info.arg with Some a -> gens [] a | None -> [] in
      let ex = List.sort_uniq compare (List.filter (fun i -> not (List.mem i in_res)) in_arg) in
      List.iter
        (fun i ->
          st.next_id <- st.next_id + 1;
          let poly = List.mem i info.univ in
          let id = Printf.sprintf (if poly then "poli#%d" else "varoluşsal#%d") st.next_id in
          Hashtbl.replace st.tycons id { arity = 0; alias = None; ctors = [] };
          if not poly then ex_new := id :: !ex_new;
          vars.(i) <- TyCon (id, []))
        ex
    end;
    let res = subst vars info.res in
    if info.gadt then unify_pat_at pos expected res else unify_at pos expected res;
    match (info.arg, arg) with
    | None, None -> binds
    | Some a, Some p -> infer_pat st p (subst vars a) binds pos
    | Some _, None ->
      terr pos (Printf.sprintf "`%s` yapıcısı bir argüman almalı" (name c))
    | None, Some _ ->
      terr pos (Printf.sprintf "`%s` yapıcısı argüman almaz" (name c)))

(* Satır kapatma (kapsamlılık): bir sütundaki desenlerde joker yoksa etiket desenlerinin tipi `[< ... ]` olarak kapatılır;
   tipte kesin olup desenlerde olmayan bir etiket varsa eşleştirme kapsamlı değildir (tip hatası). Joker varsa satır açık
   kalır (`[> ...]`). İç içe sütunlar (demet, yapıcı argümanı, kayıt alanı, etiket yükü) yinelemeli işlenir. *)
let rec strip_p p = match p with PAs (q, _) | PAnnot (q, _) -> strip_p q | _ -> p

let rec flat_alts p =
  match strip_p p with POr (a, b) -> flat_alts a @ flat_alts b | q -> [ q ]

let is_wild_p p = match p with PWild | PVar _ -> true | _ -> false

let rec pat_has_pv p =
  match p with
  | PCon (c, a, _) -> is_pv_name (name c) || (match a with Some q -> pat_has_pv q | None -> false)
  | PTuple ps -> List.exists pat_has_pv ps
  | PRecord (fs, _) -> List.exists (fun (_, q) -> pat_has_pv q) fs
  | POr (a, b) -> pat_has_pv a || pat_has_pv b
  | PAs (q, _) | PAnnot (q, _) -> pat_has_pv q
  | _ -> false

let rec close_col st pats ty pos =
  let pats = List.concat_map flat_alts pats in
  if pats <> [] && not (List.exists is_wild_p pats) then begin
    match norm_rec ty with
    | TyCon ("%pv", [ row ]) as t ->
      let tags =
        List.fold_left
          (fun acc p ->
            match p with
            | PCon (c, _, _) when is_pv_name (name c) ->
              let g = pv_tag c in
              if List.mem g acc then acc else acc @ [ g ]
            | _ -> acc)
          [] pats
      in
      let fs, _ = row_split row in
      let missing =
        List.sort compare
          (List.filter_map (fun (g, p, _) -> if is_pre p && not (List.mem g tags) then Some g else None) fs)
      in
      (match missing with
       | g :: _ ->
         terr pos
           (Printf.sprintf "Bu eşleştirme kapsamlı değil: `%s etiketi işlenmiyor (eşlenen değerin tipi `%s`)" g
              (show_type (new_namer ()) t))
       | [] -> ());
      row_note := "";
      (try unify t (mk_pv (build_row (List.map (fun g -> (g, fresh st, fresh st)) tags) t_rnil))
       with Mismatch | Occurs ->
         terr pos
           (Printf.sprintf "Bu eşleştirme eşlenen değerin tipiyle `%s` bağdaşmıyor%s" (show_type (new_namer ()) t)
              (note_suffix ())));
      let fs, _ = row_split row in
      List.iter
        (fun g ->
          match List.find_opt (fun (h, _, _) -> h = g) fs with
          | Some (_, p, pl) ->
            if is_abs p then
              terr pos
                (Printf.sprintf "Bu desen `%s etiketini eşler ama eşlenen değerin tipi bu etikete izin vermiyor" g);
            let subs =
              List.filter_map
                (function PCon (c, Some q, _) when is_pv_name (name c) && pv_tag c = g -> Some q | _ -> None)
                pats
            in
            close_col st subs pl pos
          | None -> ())
        tags
    | TyTuple ts ->
      List.iteri
        (fun i ti ->
          let subs =
            List.filter_map
              (function PTuple qs when List.length qs = List.length ts -> Some (List.nth qs i) | _ -> None)
              pats
          in
          close_col st subs ti pos)
        ts
    | TyCon (_, targs) ->
      let vars = Array.of_list targs in
      let cs =
        List.fold_left
          (fun acc p -> match p with PCon (c, Some _, _) when not (List.mem c acc) -> acc @ [ c ] | _ -> acc)
          [] pats
      in
      List.iter
        (fun c ->
          match Hashtbl.find_opt st.ctors c with
          | Some { gadt = false; arg = Some a; cn; _ } when cn = Array.length vars && not (is_pv_name (name c)) ->
            let subs = List.filter_map (function PCon (c2, Some q, _) when c2 = c -> Some q | _ -> None) pats in
            close_col st subs (subst vars a) pos
          | _ -> ())
        cs;
      (match List.filter_map (function PRecord (fs, _) -> Some fs | _ -> None) pats with
       | fs0 :: _ as rs ->
         List.iter
           (fun (f, _) ->
             match Hashtbl.find_opt st.fields f with
             | Some fi when fi.f_arity = Array.length vars ->
               if List.for_all (fun fs -> List.mem_assoc f fs) rs then
                 close_col st (List.map (fun fs -> List.assoc f fs) rs) (subst vars fi.f_ty) pos
             | _ -> ())
           fs0
       | [] -> ())
    | _ -> ()
  end

let close_arms st (arms : arm list) ty pos =
  if List.exists (fun (a : arm) -> pat_has_pv a.pat) arms then
    close_col st
      (List.filter_map
         (fun (a : arm) -> if a.guard <> None && is_wild_p (strip_p a.pat) then None else Some a.pat)
         arms)
      ty pos

(* `(e :> t)`: varyant için etiket kümesi daralması/genişlemesi; açık satır hedefin etiketleriyle kapatılır, kapalıysa her
   etiket hedefte olmalıdır (yük tipleri aynı). Varyant olmayan tiplerde birleştirmedir. *)
let coerce_at st pos tx ta =
  match (norm_rec tx, norm_rec ta) with
  | TyCon ("%pv", [ r1 ]), TyCon ("%pv", [ r2 ]) -> (
    let f1, t1 = row_split r1 and f2, _ = row_split r2 in
    let fail why =
      terr pos
        (Printf.sprintf "Bu ifade `%s` tipinden `%s` tipine dönüştürülemez%s"
           (show_type (new_namer ()) tx) (show_type (new_namer ()) ta) why)
    in
    match repr t1 with
    | TyVar _ -> (
      row_note := "";
      try
        unify tx
          (mk_pv
             (build_row
                (List.filter_map (fun (g, p, pl) -> if is_abs p then None else Some (g, fresh st, pl)) f2)
                t_rnil))
      with Mismatch | Occurs -> fail (note_suffix ()))
    | _ ->
      List.iter
        (fun (g, p, pl) ->
          if not (is_abs p) then
            match List.find_opt (fun (h, _, _) -> h = g) f2 with
            | Some (_, p2, pl2) when not (is_abs p2) ->
              (try unify pl pl2 with Mismatch | Occurs -> fail (Printf.sprintf " (`%s etiketinin yük tipleri uyuşmuyor)" g))
            | _ -> fail (Printf.sprintf " (`%s etiketi hedef tipte yok)" g))
        f1)
  | _ -> unify_at pos ta tx

let close_pat st p ty pos = if pat_has_pv p then close_col st [ p ] ty pos

(* ---------------------------------------------------------------- ifadeler *)

let rec is_value (e : expr) =
  match e.e with
  | Int _ | Float _ | Str _ | Char _ | Bool _ | Unit -> true
  | Var _ | Con _ | Fun _ | LFun _ -> true
  | Tuple es -> List.for_all is_value es
  | Annot (x, _) -> is_value x
  | LocAbs (_, _, x) -> is_value x
  | App ({ e = Con _; _ }, a) -> is_value a (* yapıcı uygulaması *)
  | Match
      ( { e = Var _; _ },
        [ { pat = PCon (c, _, _); guard = None; body = { e = Var _; _ } } ] )
    when String.length (name c) > 5 && String.sub (name c) 0 5 = "%Pkg." ->
    true (* paketten değer çıkarma: saf izdüşüm *)
  | _ -> false

(* `poli#N` katı tipleri (paketteki çok biçimli `val` değişkenleri) şemanın genel değişkeni olur *)
let is_poli n = String.length n > 5 && String.sub n 0 5 = "poli#"

let rec has_poli t =
  match repr t with
  | TyCon (n, args) -> is_poli n || List.exists has_poli args
  | TyArrow (a, b) -> has_poli a || has_poli b
  | TyTuple ts -> List.exists has_poli ts
  | _ -> false

let poli_scheme t =
  if not (has_poli t) then mono t
  else begin
    let ids = ref [] in
    let rec walk t =
      match repr t with
      | TyCon (n, []) when is_poli n ->
        let rec idx i = function
          | [] -> ids := !ids @ [ n ]; i
          | x :: r -> if x = n then i else idx (i + 1) r
        in
        TyGen (idx 0 !ids)
      | TyCon (n, args) -> TyCon (n, walk_list args)
      | TyArrow (a, b) ->
        let a' = walk a in
        let b' = walk b in
        TyArrow (a', b')
      | TyTuple ts -> TyTuple (walk_list ts)
      | other -> other
    and walk_list = function
      | [] -> []
      | x :: r ->
        let y = walk x in
        y :: walk_list r
    in
    let t' = walk t in
    { n = List.length !ids; ty = t' }
  end

let push_all env binds =
  List.fold_left (fun env (x, t) -> (x, poli_scheme t) :: env) env binds

let bind_let st p (e : expr) t1 : (sym * scheme) list =
  match p with
  | PVar x ->
    let s =
      if is_value e then generalize st t1
      else begin
        lower_levels st t1;
        mono t1
      end
    in
    [ (x, s) ]
  | _ ->
    let tp = fresh st in
    let binds = infer_pat st p tp [] e.pos in
    unify_at e.pos tp t1;
    close_pat st p tp e.pos;
    List.rev_map
      (fun (x, t) ->
        lower_levels st t;
        (x, mono t))
      binds

(* Yerel soyut tipler: `type a b. T` — her ad için tazeye çıkarılmış, katı bir tip yaratır ve
   [f] çalışırken `a` adını ona bağlar. *)
let with_skolems st names f =
  let saved = List.map (fun n -> (n, Hashtbl.find_opt st.tycons n)) names in
  let sks =
    List.map
      (fun n ->
        st.next_id <- st.next_id + 1;
        let id = Printf.sprintf "%s#%d" n st.next_id in
        Hashtbl.replace st.tycons id { arity = 0; alias = None; ctors = [] };
        Hashtbl.replace st.tycons n
          { arity = 0; alias = Some ([], TECon (id, [])); ctors = [] };
        id)
      names
  in
  let restore () =
    List.iter
      (fun (n, o) ->
        match o with
        | Some i -> Hashtbl.replace st.tycons n i
        | None -> Hashtbl.remove st.tycons n)
      saved
  in
  match f sks with
  | r -> restore (); r
  | exception ex -> restore (); raise ex

let gen_skolems sks t =
  let idx n =
    let rec go i = function [] -> None | x :: r -> if x = n then Some i else go (i + 1) r in
    go 0 sks
  in
  let rec walk t =
    match repr t with
    | TyCon (n, []) as c -> (match idx n with Some i -> TyGen i | None -> c)
    | TyCon (n, args) -> TyCon (n, List.map walk args)
    | TyArrow (a, b) -> TyArrow (walk a, walk b)
    | TyTuple ts -> TyTuple (List.map walk ts)
    | other -> other
  in
  walk t

(* `let f : type a. T = ...` bildiriminin (çok biçimli) şeması *)
let locabs_scheme st names te pos : scheme =
  with_skolems st names (fun sks ->
      let t = conv_type st te (Hashtbl.create 4) true pos in
      { n = List.length sks; ty = gen_skolems sks t })

(* etiketli ok: alan tipi `TyCon ("~x", [t])` (etiketli) ya da `TyCon ("?x", [t option])` (isteğe bağlı) *)
let label_dom k l t = TyCon ((if k = 2 then "?" else "~") ^ l, [ t ])

(* alan tipi -> (tür, etiket, iç tip); tür 0 konumsal, 1 etiketli, 2 isteğe bağlı *)
let classify_dom d =
  match repr d with
  | TyCon (n, [ a ]) when is_label_con n -> ((if n.[0] = '?' then 2 else 1), String.sub n 1 (String.length n - 1), a)
  | t -> (0, "", t)

let rec arrow_chain t =
  match repr t with
  | TyArrow (d, r) ->
    let ds, tail = arrow_chain r in
    (d :: ds, tail)
  | t -> ([], t)

(* `let rec` ön yaklaşımı: etiketli parametre zincirinin biçimi (OCaml'ın type_approx'ı); etiket yoksa taze değişken *)
let rec has_lfun_chain (e : expr) =
  match e.e with
  | LFun _ -> true
  | Fun (_, b) -> has_lfun_chain b
  | _ -> false

let rec approx_fun st (e : expr) =
  match e.e with
  | LFun (k, l, _, b) -> arrow (label_dom k l (fresh st)) (approx_fun st b)
  | Fun (_, b) -> arrow (fresh st) (approx_fun st b)
  | _ -> fresh st

let rec infer st env (e : expr) : ty =
  match e.e with
  | Int _ -> t_int
  | Float _ -> t_float
  | Str _ -> t_string
  | Char _ -> t_char
  | Bool _ -> t_bool
  | Unit -> t_unit
  | Var x -> (
    match List.assoc_opt x env with
    | Some s -> instantiate st s
    | None ->
      terr e.pos (Printf.sprintf "`%s` değişkeni tanımlı değil" (name x)))
  | Con c when is_pv_name (name c) ->
    let pl = fresh st in
    let tl = fresh st in
    arrow pl (mk_pv (TyCon ("%rf:" ^ pv_tag c, [ t_pre; pl; tl ])))
  | Con c -> (
    let info = lookup_ctor st c e.pos in
    let vars = Array.init info.cn (fun _ -> fresh st) in
    let res = subst vars info.res in
    match info.arg with
    | Some a -> arrow (subst vars a) res
    | None -> res)
  | Tuple es -> TyTuple (List.map (infer st env) es)
  | App (f, a) -> (
    let tf = repr (infer st env f) in
    match tf with
    | TyArrow (p, r) -> (
      match classify_dom p with
      | 1, _, p' ->
        (* etiketsiz konumsal uygulama (etiketler atlanır) *)
        let ta = infer st env a in
        unify_at a.pos p' ta;
        r
      | 2, l, _ ->
        terr e.pos
          (Printf.sprintf
             "`?%s` isteğe bağlı parametreli işlev etiketsiz uygulanamaz: işlevin imzası uygulama noktasında ad ya da etiketli tip olarak görünmeli"
             l)
      | _ ->
        let ta = infer st env a in
        unify_at a.pos p ta;
        r)
    | TyVar _ ->
      let ta = infer st env a in
      let tr = fresh st in
      unify_at f.pos tf (arrow ta tr);
      tr
    | other ->
      terr f.pos
        (Printf.sprintf
           "Bu ifade bir fonksiyon değil, tipi `%s`; ama argümana uygulanıyor"
           (show_type (new_namer ()) other)))
  | Fun (p, body) ->
    let tp = fresh st in
    let binds, ids = with_ex (fun () -> infer_pat st p tp [] e.pos) in
    close_pat st p tp e.pos;
    let tb = infer st (push_all env (List.rev binds)) body in
    ex_check ids env tb e.pos;
    arrow tp tb
  | LFun (k, l, p, body) ->
    let tp = fresh st in
    let binds, ids = with_ex (fun () -> infer_pat st p tp [] e.pos) in
    close_pat st p tp e.pos;
    let tb = infer st (push_all env (List.rev binds)) body in
    ex_check ids env tb e.pos;
    arrow (label_dom k l tp) tb
  | LApp (f, args, res) -> infer_lapp st env e f args res
  | Let (p, e1, e2) ->
    st.level <- st.level + 1;
    let t1 = infer st env e1 in
    st.level <- st.level - 1;
    let schemes, ids = with_ex (fun () -> bind_let st p e1 t1) in
    let env' = List.fold_left (fun env (x, s) -> (x, s) :: env) env schemes in
    let r = infer st env' e2 in
    ex_check ids env r e2.pos;
    r
  | LetRec (binds, body) ->
    let schemes = rec_group st env binds in
    let env' = List.fold_left (fun env (x, s) -> (x, s) :: env) env schemes in
    infer st env' body
  | If (c, t, f) ->
    let tc = infer st env c in
    unify_at c.pos t_bool tc;
    let tt = infer st env t in
    let tf = infer st env f in
    unify_at f.pos tt tf;
    tt
  | Match (scrut, arms) ->
    let ts = infer st env scrut in
    let tr = fresh st in
    List.iter
      (fun (arm : arm) ->
        let saved = !eqs in
        let binds, ids = with_ex (fun () -> infer_pat st arm.pat ts [] scrut.pos) in
        let env' = push_all env (List.rev binds) in
        (match arm.guard with
         | Some g ->
           let tg = infer st env' g in
           unify_at g.pos t_bool tg
         | None -> ());
        let tb = infer st env' arm.body in
        unify_at arm.body.pos tr tb;
        ex_check ids env tr arm.body.pos;
        eqs := saved)
      arms;
    close_arms st arms ts scrut.pos;
    tr
  | Seq (a, b) ->
    ignore (infer st env a);
    infer st env b
  | LetOpen (_, x) -> infer st env x
  | Pack _ | LetModVal _ | LetModAlias _ -> failwith "Pack/LetModVal elaborasyondan sonra kalmamalı"
  | ERecord fs ->
    let names = List.map fst fs in
    let rty, fty = record_inst st names e.pos in
    let i0 = lookup_field st (List.hd names) e.pos in
    let decl = Hashtbl.find st.records i0.f_ty_name in
    List.iter
      (fun f ->
        if List.length (List.filter (fun g -> g = f) names) > 1 then
          terr e.pos (Printf.sprintf "`%s` alanı birden fazla kez veriliyor" (name f));
        if not (List.mem f names) then
          terr e.pos (Printf.sprintf "`%s` alanı eksik" (name f)))
      decl;
    List.iter
      (fun (f, x) ->
        let t = infer st env x in
        unify_at x.pos (fty (lookup_field st f x.pos)) t)
      fs;
    rty
  | EField (r, f) ->
    let tr = infer st env r in
    let rty, fty = record_inst st [ f ] e.pos in
    unify_at r.pos rty tr;
    fty (lookup_field st f e.pos)
  | EWith (r, fs) ->
    let tr = infer st env r in
    let rty, fty = record_inst st (List.map fst fs) e.pos in
    unify_at r.pos rty tr;
    List.iter
      (fun (f, x) ->
        let t = infer st env x in
        unify_at x.pos (fty (lookup_field st f x.pos)) t)
      fs;
    tr
  | ESetField (r, f, x) ->
    let tr = infer st env r in
    let rty, fty = record_inst st [ f ] e.pos in
    unify_at r.pos rty tr;
    let i = lookup_field st f e.pos in
    if not i.f_mut then
      terr e.pos (Printf.sprintf "`%s` alanı `mutable` değil" (name f));
    let t = infer st env x in
    unify_at x.pos (fty i) t;
    t_unit
  | Try (body, arms) ->
    let tr = infer st env body in
    List.iter
      (fun (arm : arm) ->
        let binds = infer_pat st arm.pat (TyCon ("exn", [])) [] e.pos in
        let env' = push_all env (List.rev binds) in
        (match arm.guard with
         | Some g -> unify_at g.pos t_bool (infer st env' g)
         | None -> ());
        let tb = infer st env' arm.body in
        unify_at arm.body.pos tr tb)
      arms;
    tr
  | LocAbs (names, te, body) ->
    let sc = locabs_scheme st names te e.pos in
    with_skolems st names (fun sks ->
        ignore sks;
        let t = conv_type st te (Hashtbl.create 4) true e.pos in
        check st env body t);
    instantiate st sc
  | Annot (x, TECon ("%coerce", [ te ])) ->
    let tx = infer st env x in
    let ta = conv_type st te (Hashtbl.create 4) true e.pos in
    coerce_at st e.pos tx ta;
    ta
  | Annot (x, te) ->
    let t = infer st env x in
    let ta = conv_type st te (Hashtbl.create 4) true e.pos in
    unify_at x.pos ta t;
    ta

(* Etiketli uygulama (OCaml tip denetimi gibi): işlev tipi biliniyorsa etiketler komütatiftir, atlanan `?x` sonraki
   konumsal argüman varsa `None` olur, atlanan etiketli/konumsal parametreler kısmi uygulama verir; tip bilinmiyorsa
   (tip değişkeni) argümanlar yazılış sırasıyla bir ok zinciri kurar. Sonuç, çalışma zamanı sırasına çevrilmiş
   konumsal uygulama olarak `res` hücresine yazılır. *)
and infer_lapp st env (e : expr) f args res : ty =
  let p = e.pos in
  let mkapp g a = mk (App (g, a)) p in
  let tf = repr (infer st env f) in
  let args = Array.of_list args in
  let n = Array.length args in
  let used = Array.make n false in
  (* kalan argümanları yazılış sırasıyla ok zincirine bağla *)
  let extend tail =
    let rest = ref [] in
    Array.iteri (fun i (k, l, a) -> if not used.(i) then rest := (k, l, a) :: !rest) args;
    let rest = List.rev !rest in
    let tys = List.map (fun (k, l, a) -> (k, l, a, infer st env a)) rest in
    let tr = fresh st in
    let ty = List.fold_right (fun (k, l, _, ta) acc -> arrow (if k = 0 then ta else label_dom k l ta) acc) tys tr in
    unify_at f.pos tail ty;
    (List.map (fun (_, _, a, _) -> a) tys, tr)
  in
  match tf with
  | TyVar _ ->
    let es, tr = extend tf in
    res := Some (List.fold_left mkapp f es);
    tr
  | TyArrow _ ->
    let ds, tail = arrow_chain tf in
    let nonopt = List.length (List.filter (fun d -> let k, _, _ = classify_dom d in k <> 2) ds) in
    let tail_var = (match repr tail with TyVar _ -> true | _ -> false) in
    let ignore_labels =
      (* gerçek OCaml, sonucu tip değişkeni olan işlevde etiket atlamayı reddeder; burada daha hoşgörülü (stdlib konumsal çağrıları) *)
      Array.for_all (fun (k, _, _) -> k = 0) args
      && n = nonopt
      && List.exists (fun d -> let k, _, _ = classify_dom d in k = 1) ds
    in
    let slots = ref [] in (* ters sırada *)
    let next_pos () =
      let r = ref (-1) in
      Array.iteri (fun i (k, _, _) -> if !r < 0 && k = 0 && not used.(i) then r := i) args;
      !r
    in
    let find_lab l =
      let r = ref (-1) in
      Array.iteri (fun i (k, l2, _) -> if !r < 0 && k <> 0 && l2 = l && not used.(i) then r := i) args;
      !r
    in
    let take i dt wrap =
      let _, _, a = args.(i) in
      used.(i) <- true;
      let ta = infer st env a in
      unify_at a.pos dt ta;
      slots := `Prov (if wrap then mk (App (mk (Con (sym "Some")) p, a)) p else a) :: !slots
    in
    List.iter
      (fun d ->
        let dk, dl, dt = classify_dom d in
        if ignore_labels then begin
          if dk = 2 then slots := `Def :: !slots
          else begin
            let i = next_pos () in
            if i >= 0 then take i dt false else slots := `Miss :: !slots
          end
        end
        else
          match dk with
          | 0 ->
            let i = next_pos () in
            if i >= 0 then take i dt false else slots := `Miss :: !slots
          | 1 ->
            let i = find_lab dl in
            if i >= 0 then begin
              let k, _, a = args.(i) in
              if k = 2 then terr a.pos (Printf.sprintf "`?%s:` ile verilen argüman, `~%s` parametresi isteğe bağlı olmadığından kullanılamaz" dl dl);
              take i dt false
            end
            else slots := `Miss :: !slots
          | _ ->
            let i = find_lab dl in
            if i >= 0 then begin
              let k, _, a = args.(i) in
              if k = 1 then begin
                let inner = fresh st in
                unify_at a.pos dt (TyCon ("option", [ inner ]));
                take i inner true
              end
              else take i dt false
            end
            else if next_pos () >= 0 then slots := `Def :: !slots
            else slots := `Miss :: !slots)
      ds;
    let leftover = ref false in
    Array.iter (fun u -> if not u then leftover := true) used;
    let extra, tr =
      if not !leftover then ([], tail)
      else if tail_var then extend tail
      else begin
        let i = ref (-1) in
        Array.iteri (fun j u -> if !i < 0 && not u then i := j) used;
        let k, l, a = args.(!i) in
        if k = 0 then
          terr f.pos
            (Printf.sprintf "Bu ifade bir fonksiyon değil, tipi `%s`; ama argümana uygulanıyor"
               (show_type (new_namer ()) tf))
        else terr a.pos (Printf.sprintf "`%s` etiketi bu işlevde yok ya da sırası uygun değil" l)
      end
    in
    let all = List.rev_append !slots (List.map (fun a -> `Prov a) extra) in
    (* sonuç tipi: atlanan parametreler (sırasıyla) -> kalan tip *)
    let dsl = ds @ List.map (fun _ -> t_unit) extra in
    let result_ty =
      List.fold_right2 (fun d s acc -> match s with `Miss -> arrow d acc | _ -> acc) dsl all tr
    in
    (* çalışma zamanı ifadesi *)
    let idx = List.mapi (fun i s -> (i, s)) all in
    let last = List.fold_left (fun m (i, s) -> match s with `Miss -> m | _ -> i) (-1) idx in
    let eta = List.exists (fun (i, s) -> s = `Miss && i < last) idx in
    let tmp i = sym (Printf.sprintf "%%la%d" i) in
    let lams = ref [] in
    let binds = ref [] in
    let cargs =
      List.filter_map
        (fun (i, s) ->
          if i > last then None
          else
            match s with
            | `Def -> Some (mk (Con (sym "None")) p)
            | `Miss -> lams := tmp i :: !lams; Some (mk (Var (tmp i)) p)
            | `Prov x ->
              if eta then begin
                binds := (tmp i, x) :: !binds;
                Some (mk (Var (tmp i)) p)
              end
              else Some x)
        idx
    in
    let body = List.fold_left mkapp f cargs in
    let body = List.fold_left (fun b v -> mk (Fun (PVar v, b)) p) body !lams in
    let body = List.fold_left (fun b (v, x) -> mk (Let (PVar v, x, b)) p) body !binds in
    res := Some body;
    result_ty
  | other ->
    terr f.pos
      (Printf.sprintf "Bu ifade bir fonksiyon değil, tipi `%s`; ama argümana uygulanıyor"
         (show_type (new_namer ()) other))

(* Beklenen tip aşağı taşınarak denetim: GADT eşleştirmelerinde sonuç tipi katı (skolem)
   olduğundan, kolların gövdeleri bu tipe karşı denetlenir. *)
and check st env (e : expr) (expected : ty) : unit =
  let fallback () = unify_at e.pos expected (infer st env e) in
  match e.e with
  | Fun (p, body) -> (
    match repr expected with
    | TyArrow (pt, rt) when (let k, _, _ = classify_dom pt in k = 0) ->
      let binds, ids = with_ex (fun () -> infer_pat st p pt [] e.pos) in
      close_pat st p pt e.pos;
      check st (push_all env (List.rev binds)) body rt;
      ex_check ids env rt e.pos
    | _ -> fallback ())
  | Match (scrut, arms) ->
    let ts = infer st env scrut in
    List.iter
      (fun (arm : arm) ->
        let saved = !eqs in
        let binds, ids = with_ex (fun () -> infer_pat st arm.pat ts [] scrut.pos) in
        let env' = push_all env (List.rev binds) in
        (match arm.guard with
         | Some g -> unify_at g.pos t_bool (infer st env' g)
         | None -> ());
        check st env' arm.body expected;
        ex_check ids env expected arm.body.pos;
        eqs := saved)
      arms;
    close_arms st arms ts scrut.pos
  | Let (p, e1, e2) ->
    st.level <- st.level + 1;
    let t1 = infer st env e1 in
    st.level <- st.level - 1;
    let schemes, ids = with_ex (fun () -> bind_let st p e1 t1) in
    let env' = List.fold_left (fun env (x, s) -> (x, s) :: env) env schemes in
    check st env' e2 expected;
    ex_check ids env expected e2.pos
  | If (c, t, f) ->
    unify_at c.pos t_bool (infer st env c);
    check st env t expected;
    check st env f expected
  | Seq (a, b) ->
    ignore (infer st env a);
    check st env b expected
  | LetOpen (_, x) -> check st env x expected
  | Pack _ | LetModVal _ | LetModAlias _ -> failwith "Pack/LetModVal elaborasyondan sonra kalmamalı"
  | _ -> fallback ()

and rec_group st env (binds : (sym * expr) list) : (sym * scheme) list =
  st.level <- st.level + 1;
  let vars = List.map (fun (_, (e : expr)) -> if has_lfun_chain e then approx_fun st e else fresh st) binds in
  (* `: type a. T` ile açıkça tiplenen bağlamalar çok biçimli özyinelemeye izin verir *)
  let annotated =
    List.map
      (fun (_, (e : expr)) ->
        match e.e with
        | LocAbs (names, te, _) -> Some (locabs_scheme st names te e.pos)
        | _ -> None)
      binds
  in
  let env' =
    List.fold_left2
      (fun env ((x, _), v) a ->
        match a with Some sc -> (x, sc) :: env | None -> (x, mono v) :: env)
      env (List.combine binds vars) annotated
  in
  List.iter2
    (fun ((_, e), v) a ->
      let t = infer st env' e in
      if a = None then unify_at e.pos v t)
    (List.combine binds vars) annotated;
  st.level <- st.level - 1;
  let all_values = List.for_all (fun (_, e) -> is_value e) binds in
  List.map2
    (fun ((x, _), v) a ->
      match a with
      | Some sc -> (x, sc)
      | None ->
        let s =
          if all_values then generalize st v
          else begin
            lower_levels st v;
            mono v
          end
        in
        (x, s))
    (List.combine binds vars) annotated

(* ---------------------------------------------------------------- üst düzey *)

let declare_type st (d : type_decl) : item_type =
  let stub = d.tpos.line < 0 in
  let n = List.length d.params in
  List.iteri
    (fun i p ->
      if List.mem p (List.filteri (fun j _ -> j < i) d.params) then
        terr d.tpos (Printf.sprintf "'%s tip parametresi tekrarlanıyor" p))
    d.params;
  (match d.tbody with
   | Record fs ->
     Hashtbl.replace st.tycons d.tname { arity = n; alias = None; ctors = [] };
     let vars = Hashtbl.create 8 in
     List.iteri (fun i p -> Hashtbl.replace vars p (TyGen i)) d.params;
     let res = TyCon (d.tname, List.init n (fun i -> TyGen i)) in
     Hashtbl.replace st.records d.tname (List.map (fun (f, _, _) -> f) fs);
     List.iteri
       (fun idx (f, mut, te) ->
         let t = conv_type st te vars false d.tpos in
         Hashtbl.replace st.fields f
           { f_ty_name = d.tname; f_arity = n; f_idx = idx; f_mut = mut;
             f_ty = t; f_res = res })
       fs
   | Alias (TECon ("%pv", _) as te) when te_mentions d.tname te ->
     (* özyinelemeli varyant kısaltması: adsal tip, gövde `rec_tbl`de *)
     Hashtbl.replace st.tycons d.tname { arity = n; alias = None; ctors = [] };
     let vars = Hashtbl.create 8 in
     List.iteri (fun i p -> Hashtbl.replace vars p (TyGen i)) d.params;
     Hashtbl.replace rec_tbl d.tname (conv_type st te vars false d.tpos)
   | Alias te ->
     Hashtbl.replace st.tycons d.tname
       { arity = n; alias = Some (d.params, te); ctors = [] }
   | GVariant cs ->
     Hashtbl.replace st.tycons d.tname
       { arity = n; alias = None; ctors = List.map (fun (c, _, _) -> c) cs };
     List.iter
       (fun (c, arg, res_te) ->
         let vars = Hashtbl.create 8 in
         let cnt = ref 0 in
         let rec collect = function
           | TEVar v ->
             if not (Hashtbl.mem vars v) then begin
               Hashtbl.replace vars v (TyGen !cnt);
               incr cnt
             end
           | TEArrow (a, b) -> collect a; collect b
           | TETuple ts -> List.iter collect ts
           | TECon (_, args) -> List.iter collect args
           | TEPack _ -> ()
         in
         collect res_te;
         Option.iter collect arg;
         let univ =
           List.sort compare
             (Hashtbl.fold
                (fun v t acc ->
                  match t with
                  | TyGen i when String.length v > 2 && String.sub v 0 2 = "p%" -> i :: acc
                  | _ -> acc)
                vars [])
         in
         let res = conv_type st res_te vars false d.tpos in
         (match res with
          | TyCon (nm, args) when nm = d.tname && List.length args = n -> ()
          | _ ->
            terr d.tpos
              (Printf.sprintf "`%s` yapıcısının sonuç tipi `%s` olmalı" (name c) d.tname));
         let a = Option.map (fun te -> conv_type st te vars false d.tpos) arg in
         Hashtbl.replace st.ctors c
           { ty_name = d.tname; cn = !cnt; arg = a; res; gadt = true; univ })
       cs
   | Variant cs ->
     Hashtbl.replace st.tycons d.tname
       { arity = n; alias = None; ctors = List.map fst cs };
     let vars = Hashtbl.create 8 in
     List.iteri (fun i p -> Hashtbl.replace vars p (TyGen i)) d.params;
     let res = TyCon (d.tname, List.init n (fun i -> TyGen i)) in
     List.iter
       (fun (c, arg) ->
         let a =
           match arg with
           | Some te -> Some (conv_type st te vars false d.tpos)
           | None -> None
         in
         Hashtbl.replace st.ctors c { ty_name = d.tname; cn = n; arg = a; res; gadt = false; univ = [] })
       cs);
  TypeDecl (if stub then d.tname ^ "%stub" else d.tname)

let check_item st (item : item) : item_type =
  let level = st.level in
  try
    match item with
    | IExpr e ->
      st.level <- st.level + 1;
      let t = infer st st.env e in
      st.level <- st.level - 1;
      ExprT t
    | ILet (p, e) ->
      st.level <- st.level + 1;
      let t1 = infer st st.env e in
      st.level <- st.level - 1;
      let schemes = bind_let st p e t1 in
      List.iter (fun (x, s) -> st.env <- (x, s) :: st.env) schemes;
      Values schemes
    | ILetRec binds ->
      let schemes = rec_group st st.env binds in
      List.iter (fun (x, s) -> st.env <- (x, s) :: st.env) schemes;
      Values schemes
    | IType d -> declare_type st d
    | ICoerce (nw, old, te_c, te_a, pos) ->
      let s =
        match List.assoc_opt old st.env with
        | Some s -> s
        | None -> terr pos (Printf.sprintf "iç hata: `%s` bulunamadı" (name old))
      in
      let tyvars te =
        let acc = ref [] in
        let rec go = function
          | TEVar v -> if not (List.mem v !acc) then acc := v :: !acc
          | TEArrow (a, b) -> go a; go b
          | TETuple ts -> List.iter go ts
          | TECon (_, args) -> List.iter go args
          | TEPack _ -> ()
        in
        go te;
        List.rev !acc
      in
      st.level <- st.level + 1;
      let t_old = instantiate st s in
      (* imza tipindeki değişkenler katıdır (skolem): modül daha genel olabilir ama daha özel olamaz *)
      let vars = Hashtbl.create 8 in
      List.iter
        (fun v ->
          st.next_id <- st.next_id + 1;
          Hashtbl.replace vars v (TyCon (Printf.sprintf "'%s" v, [])))
        (tyvars te_c);
      let t_c = conv_type st te_c vars false pos in
      unify_at pos t_c t_old;
      st.level <- st.level - 1;
      (match nw with
       | None -> NoPrint
       | Some nw ->
         let names = tyvars te_a in
         let vars2 = Hashtbl.create 8 in
         List.iteri (fun i v -> Hashtbl.replace vars2 v (TyGen i)) names;
         let t_a = conv_type st te_a vars2 false pos in
         let sc = { n = List.length names; ty = t_a } in
         st.env <- (nw, sc) :: st.env;
         Values [ (nw, sc) ])
    | IModule _ | IModType _ | IOpen _ | IInclude _ -> failwith "iç hata: modül öğesi açılmamış"
    | IException (c, arg, pos) ->
      let a = Option.map (fun te -> conv_type st te (Hashtbl.create 4) false pos) arg in
      Hashtbl.replace st.ctors c
        { ty_name = "exn"; cn = 0; arg = a; res = TyCon ("exn", []); gadt = false; univ = [] };
      ExnDecl (name c)
  with ex ->
    st.level <- level;
    eqs := [];
    raise ex

(* İmzası metin olarak verilen yerleşik bir değer tanıtır. *)
let add_builtin st nm sg =
  let te = Parser.parse_type_string sg in
  st.level <- 1;
  let t = conv_type st te (Hashtbl.create 4) true no_pos in
  st.level <- 0;
  let s = generalize st t in
  st.env <- (sym nm, s) :: st.env
