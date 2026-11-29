(* Pattern matching için kapsamlılık ve gereksiz-kol analizi
   (Maranget, "Warnings for pattern matching"). *)

open Syntax

type sp =
  | Wild
  | Con of sym * sp list
  | Or of sp list

let cur_st : Types.st option ref = ref None

let rec to_sp = function
  | PRecord (fs, _) -> (
    (* kayıt = alanların çarpımı; bildirim sırasıyla demet gibi ele alınır *)
    match !cur_st with
    | None -> Wild
    | Some st -> (
      match Hashtbl.find_opt st.Types.fields (fst (List.hd fs)) with
      | None -> Wild
      | Some i ->
        let decl = Hashtbl.find st.Types.records i.Types.f_ty_name in
        Con
          ( sym "(,)",
            List.map
              (fun f ->
                match List.assoc_opt f fs with Some p -> to_sp p | None -> Wild)
              decl )))
  | PWild | PVar _ -> Wild
  | PInt n -> Con (sym (Printf.sprintf "#%d" n), [])
  | PStr s -> Con (sym (Printf.sprintf "#%S" s), [])
  | PCharRange (a, b) -> Con (sym (Printf.sprintf "#range %d..%d" a b), [])
  | PChar c -> Con (sym (Printf.sprintf "#'%s'" (if c < 128 && c >= 32 then String.make 1 (Char.chr c) else Printf.sprintf "\\u{%x}" c)), [])
  | PBool b -> Con (sym (if b then "true" else "false"), [])
  | PUnit -> Con (sym "()", [])
  | PTuple ps -> Con (sym "(,)", List.map to_sp ps)
  | PCon (c, arg, _) -> Con (c, (match arg with Some a -> [ to_sp a ] | None -> []))
  | PAnnot (p, _) -> to_sp p
  | PAs (p, _) -> to_sp p
  | POr (a, b) -> Or [ to_sp a; to_sp b ]

let rec show_sp atomic p =
  match p with
  | Wild -> "_"
  | Or alts -> "(" ^ String.concat " | " (List.map (show_sp false) alts) ^ ")"
  | Con (c, args) -> (
    let nm =
      let n = name c in
      if String.length n > 0 && n.[0] >= 'A' && n.[0] <= 'Z' then
        (match String.rindex_opt n '.' with Some i -> String.sub n (i + 1) (String.length n - i - 1) | None -> n)
      else n
    in
    let is_pvn = String.length nm > 3 && String.sub nm 0 3 = "PV_" in
    match (nm, args) with
    | _, [ Con (u, []) ] when is_pvn && name u = "()" -> "`" ^ String.sub nm 3 (String.length nm - 3)
    | _, [ Wild ] when is_pvn -> "`" ^ String.sub nm 3 (String.length nm - 3) ^ " _"
    | _, [ a ] when is_pvn ->
      let s = "`" ^ String.sub nm 3 (String.length nm - 3) ^ " " ^ show_sp true a in
      if atomic then "(" ^ s ^ ")" else s
    | "(,)", _ -> "(" ^ String.concat ", " (List.map (show_sp false) args) ^ ")"
    | "::", [ Con (_, [ h; t ]) ] ->
      let s = show_sp true h ^ " :: " ^ show_sp false t in
      if atomic then "(" ^ s ^ ")" else s
    | "::", [ Wild ] -> if atomic then "(_ :: _)" else "_ :: _"
    | _ when String.length nm > 0 && nm.[0] = '#' ->
      String.sub nm 1 (String.length nm - 1)
    | _, [] -> nm
    | _, a :: _ ->
      let s = nm ^ " " ^ show_sp true a in
      if atomic then "(" ^ s ^ ")" else s)

(* Satır başındaki or-desenleri ayrı satırlara açar. *)
let expand rows =
  let rec go = function
    | [] -> []
    | (Or alts :: rest) :: more ->
      go (List.map (fun a -> a :: rest) alts @ more)
    | r :: more -> r :: go more
  in
  go rows

let specialize rows c a =
  List.filter_map
    (fun r ->
      match r with
      | Con (d, args) :: rest when d = c -> Some (args @ rest)
      | Wild :: rest -> Some (List.init a (fun _ -> Wild) @ rest)
      | _ -> None)
    rows

let default_rows rows =
  List.filter_map (function Wild :: rest -> Some rest | _ -> None) rows

let heads rows =
  List.fold_left
    (fun acc r ->
      match r with
      | Con (c, args) :: _ ->
        if List.mem_assoc c acc then acc else acc @ [ (c, List.length args) ]
      | _ -> acc)
    [] rows

(* Yapıcının ait olduğu tipin tüm yapıcıları (ad, argüman sayısı). *)
let sig_of (st : Types.st) c arity : (sym * int) list option =
  let nm = name c in
  if String.length nm > 0 && nm.[0] = '#' then None
  else
    match nm with
    | "(,)" -> Some [ (c, arity) ]
    | "()" -> Some [ (c, 0) ]
    | "true" | "false" -> Some [ (sym "true", 0); (sym "false", 0) ]
    | _ -> (
      match Hashtbl.find_opt st.Types.ctors c with
      | None -> None
      | Some info when info.Types.ty_name = "exn" -> None (* açık tip *)
      | Some info -> (
        match Hashtbl.find_opt st.Types.tycons info.Types.ty_name with
        | None -> None
        | Some ty ->
          Some
            (List.map
               (fun k ->
                 let has =
                   match Hashtbl.find_opt st.Types.ctors k with
                   | Some i -> i.Types.arg <> None
                   | None -> false
                 in
                 (k, if has then 1 else 0))
               ty.Types.ctors)))

let is_pv_sym c = let n = name c in String.length n > 3 && String.sub n 0 3 = "PV_"

(* Polimorfik varyant etiketleri: tip denetleyicisi jokersiz bir sütunu kapalı satıra (`[< ...]`) bağlar, yani eksik etiket
   zaten tip hatasıdır; kapsamlılıkta ([pv] doğru) imza sütunda görülen etiketlerdir. Gereksiz-kol denetiminde ([pv] yanlış)
   tip açık sayılır: joker her zaman yararlıdır. *)
let complete_sig pv st hs =
  match hs with
  | [] -> None
  | (c, _) :: _ when is_pv_sym c -> if pv then Some hs else None
  | (c, a) :: _ -> (
    match sig_of st c a with
    | None -> None
    | Some sg ->
      if List.for_all (fun (k, _) -> List.mem_assoc k hs) sg then Some sg
      else None)

let wilds n = List.init n (fun _ -> Wild)

let rec useful st rows q =
  match q with
  | [] -> rows = []
  | q0 :: qrest -> (
    let rows = expand rows in
    match q0 with
    | Or alts -> List.exists (fun a -> useful st rows (a :: qrest)) alts
    | Con (c, args) ->
      useful st (specialize rows c (List.length args)) (args @ qrest)
    | Wild -> (
      let hs = heads rows in
      match complete_sig false st hs with
      | Some sg ->
        List.exists
          (fun (k, a) -> useful st (specialize rows k a) (wilds a @ qrest))
          sg
      | None -> useful st (default_rows rows) qrest))

(* Hiçbir satırla eşleşmeyen, uzunluğu n olan bir desen vektörü bulur. *)
let rec missing st rows n : sp list option =
  if n = 0 then (if rows = [] then Some [] else None)
  else begin
    let rows = expand rows in
    let hs = heads rows in
    match complete_sig true st hs with
    | Some sg ->
      let rec try_ctors = function
        | [] -> None
        | (k, a) :: rest -> (
          match missing st (specialize rows k a) (a + n - 1) with
          | Some w ->
            let args = List.filteri (fun i _ -> i < a) w in
            let tl = List.filteri (fun i _ -> i >= a) w in
            Some (Con (k, args) :: tl)
          | None -> try_ctors rest)
      in
      try_ctors sg
    | None -> (
      match missing st (default_rows rows) (n - 1) with
      | None -> None
      | Some w ->
        let head =
          match hs with
          | (c, a) :: _ -> (
            match sig_of st c a with
            | Some sg -> (
              match List.find_opt (fun (k, _) -> not (List.mem_assoc k hs)) sg with
              | Some (k, a) -> Con (k, wilds a)
              | None -> Wild)
            | None -> Wild)
          | [] -> Wild
        in
        Some (head :: w))
  end

type ctx = { st : Types.st; mutable out : (pos * string) list }

let warn c pos msg = c.out <- (pos, msg) :: c.out

let check_irrefutable c p pos =
  match missing c.st [ [ to_sp p ] ] 1 with
  | Some (w :: _) ->
    warn c pos
      ("Bu desen kapsamlı değil; eşleşmeyen bir örnek: " ^ show_sp false w)
  | _ -> ()

let check_match c pos (arms : arm list) =
  let rows = ref [] in
  List.iter
    (fun (arm : arm) ->
      let sp = to_sp arm.pat in
      if not (useful c.st !rows [ sp ]) then
        warn c arm.body.pos "Bu kol hiçbir zaman eşleşmez (önceki kollar kapsıyor)";
      if arm.guard = None then rows := !rows @ [ [ sp ] ])
    arms;
  (* GADT eşleştirmelerinde erişilemez yapıcılar atlanabilir: kapsam denetimi yapılmaz *)
  let rec has_gadt (p : pat) =
    match p with
    | PCon (k, a, _) ->
      (match Hashtbl.find_opt c.st.Types.ctors k with Some i -> i.Types.gadt | None -> false)
      || (match a with Some q -> has_gadt q | None -> false)
    | PTuple ps -> List.exists has_gadt ps
    | PAnnot (q, _) -> has_gadt q
    | PAs (q, _) -> has_gadt q
    | POr (l, r) -> has_gadt l || has_gadt r
    | PRecord (fs, _) -> List.exists (fun (_, q) -> has_gadt q) fs
    | _ -> false
  in
  if not (List.exists (fun (a : arm) -> has_gadt a.pat) arms) then
  match missing c.st !rows 1 with
  | Some (w :: _) ->
    warn c pos
      ("Eşleştirme kapsamlı değil; eşleşmeyen bir örnek: " ^ show_sp false w)
  | _ -> ()

let rec walk c (e : expr) =
  match e.e with
  | Int _ | Float _ | Str _ | Char _ | Bool _ | Unit | Var _ | Con _ -> ()
  | Tuple es -> List.iter (walk c) es
  | App (f, a) -> walk c f; walk c a
  | Fun (p, b) | LFun (_, _, p, b) -> check_irrefutable c p e.pos; walk c b
  | LApp (f, args, res) -> (
    match !res with
    | Some r -> walk c r
    | None -> walk c f; List.iter (fun (_, _, a) -> walk c a) args)
  | Let (p, e1, e2) ->
    check_irrefutable c p e1.pos;
    walk c e1;
    walk c e2
  | LetRec (bs, body) -> List.iter (fun (_, x) -> walk c x) bs; walk c body
  | If (a, b, d) -> walk c a; walk c b; walk c d
  | Match (s, arms) ->
    walk c s;
    check_match c e.pos arms;
    List.iter
      (fun (a : arm) ->
        (match a.guard with Some g -> walk c g | None -> ());
        walk c a.body)
      arms
  | Seq (a, b) -> walk c a; walk c b
  | Annot (x, _) | LocAbs (_, _, x) -> walk c x
  | LetOpen (_, x) -> walk c x
  | Pack _ | LetModVal _ | LetModAlias _ -> failwith "Pack/LetModVal elaborasyondan sonra kalmamalı"
  | ERecord fs -> List.iter (fun (_, x) -> walk c x) fs
  | EField (x, _) -> walk c x
  | EWith (x, fs) -> walk c x; List.iter (fun (_, y) -> walk c y) fs
  | ESetField (x, _, y) -> walk c x; walk c y
  | Try (b, arms) ->
    (* istisna işleyicileri kısmi olabilir: kapsamlılık denenmez *)
    walk c b;
    List.iter
      (fun (a : arm) ->
        (match a.guard with Some g -> walk c g | None -> ());
        walk c a.body)
      arms

(* Bir üst düzey öğedeki tüm eşleştirmeleri denetler, uyarıları döndürür. *)
let check_item (st : Types.st) (item : item) : (pos * string) list =
  cur_st := Some st;
  let c = { st; out = [] } in
  (match item with
   | IExpr e -> walk c e
   | ILet (p, e) -> check_irrefutable c p e.pos; walk c e
   | ILetRec bs -> List.iter (fun (_, e) -> walk c e) bs
   | IType _ | IException _ | IModule _ | IModType _ | IOpen _ | IInclude _ | ICoerce _ -> ());
  List.rev c.out
