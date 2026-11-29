(* Özyinelemeli iniş ayrıştırıcısı (recursive descent) ve işleç öncelikleri. *)

open Syntax
open Lexer

type st = { toks : (token * pos) array; mutable i : int }

(* etiketli işlevlerin imzaları (ad -> (tür, etiket) listesi; tür: 0 konumsal, 1 ~etiket, 2 ?isteğe bağlı); tanımdan sonraki
   çağrılarda argümanları imza sırasına dizmek için kullanılır *)
(* nesneler (hafif sürüm): sınıf = parametrelerle bir `new_ad` işlevi; nesne = Object.t (ad -> kapanış tablosu) *)
type obj_item =
  | OVal of string * expr
  | OMeth of string * (int * string * pat * expr option) list * expr
  | OInit of expr
  | OBind of pat * expr

let obj_inst_vars : string list ref = ref []
let class_tbl : (string, (int * string * pat * expr option) list * obj_item list * string list) Hashtbl.t = Hashtbl.create 8
let method_arity : (string, int) Hashtbl.t = Hashtbl.create 16

(* içinde bulunulan modül yolu (en içteki başta); etiketli imzalar `Mod.f` olarak da kaydedilir *)
let module_path : string list ref = ref []
let qual_name n = match !module_path with [] -> n | p -> String.concat "." (List.rev p) ^ "." ^ n

(* parse_type'ın son okuduğu en dıştaki ok zincirinin parametre imzası: (tür, etiket); tür 0 konumsal, 1 etiketli, 2 isteğe bağlı *)
let type_sig : (int * string) list ref = ref []

let label_sigs : (string, (int * string) list) Hashtbl.t = Hashtbl.create 16

let peek st = fst st.toks.(st.i)

let peek_at st k =
  let j = min (st.i + k) (Array.length st.toks - 1) in
  fst st.toks.(j)

let pos st = snd st.toks.(st.i)

let bump st =
  let t = peek st in
  if st.i < Array.length st.toks - 1 then st.i <- st.i + 1;
  t

let eat st t =
  if peek st = t then begin ignore (bump st); true end else false

let err st msg = raise (Syntax_error (msg, pos st))

let expect st t what =
  if peek st = t then ignore (bump st)
  else
    err st
      (Printf.sprintf "%s bekleniyordu ama %s bulundu" what
         (token_text (peek st)))

let obj_stop_word s =
  s = "method" || s = "inherit" || s = "initializer" || s = "constraint" || s = "virtual" || s = "private"

let starts_atom st =
  match peek st with
  | IDENT s when obj_stop_word s -> false
  | INT _ | FLOAT _ | STR _ | CHAR _ | IDENT _ | UIDENT _ | TRUE | FALSE | LPAREN
  | LBRACKET | BEGIN | LBRACE | OP "!" -> true
  | _ -> false

let starts_expr st =
  starts_atom st
  ||
  match peek st with
  | LET | FUN | FUNCTION | MATCH | TRY | IF | WHILE | FOR | ASSERT | LAZY -> true
  | OP ("-" | "-." | "!") -> true
  | _ -> false

let starts_pat_atom st =
  match peek st with
  | UNDERSCORE | IDENT _ | LPAREN | LBRACKET | LBRACE | INT _ | STR _ | CHAR _ | TRUE | FALSE ->
    true
  | _ -> false

(* `(` işleç `)` biçimi mi? *)
let is_op_paren st =
  peek st = LPAREN
  && (match peek_at st 1 with OP _ | STAR | EQ -> true | _ -> false)
  && peek_at st 2 = RPAREN

let take_op_paren st =
  ignore (bump st);
  let s =
    match bump st with
    | OP s -> s
    | STAR -> "*"
    | EQ -> "="
    | _ -> assert false
  in
  ignore (bump st);
  sym s

let app2 op a b =
  let p = a.pos in
  let f = mk (Var (sym op)) p in
  mk (App (mk (App (f, a)) p, b)) p

let cons_expr h t =
  let p = h.pos in
  mk (App (mk (Con (sym "::")) p, mk (Tuple [ h; t ]) p)) p

(* `(module M : S)` deseni: yalnızca fonksiyon parametresi ve `let` deseni olarak anlamlıdır.
   Ayrıştırıcı onu `PCon ("(module M)", Some (PAnnot (PWild, TEPack S)))` işaretçisiyle taşır;
   parametre/let konumlarında hemen açılır, başka yerde kalırsa elaborasyon hata verir. *)
let pkg_marker m (sg : pksig) ps =
  PCon (sym ("(module " ^ m ^ ")"), Some (PAnnot (PWild, TEPack (fst sg, snd sg))), ps)

let pkg_marker_of = function
  | PCon (c, Some (PAnnot (PWild, TEPack (n, cs))), ps)
    when String.length (name c) > 8 && String.sub (name c) 0 8 = "(module " ->
    let c = name c in
    Some (String.sub c 8 (String.length c - 9), ((n, cs) : pksig), ps)
  | _ -> None

(* `fun p -> b`: p bir paket işaretçisiyse `fun $m -> let module M = (val $m : S) in b` *)
let wrap_param p b ps =
  match pkg_marker_of p with
  | Some (m, sg, mp) ->
    let v = sym "$m" in
    mk (Fun (PVar v, mk (LetModVal (m, mk (Var v) mp, Some sg, b)) ps)) ps
  | None -> mk (Fun (p, b)) ps

let is_pv c = String.length c > 3 && String.sub c 0 3 = "PV_"

let rec pat_has_pv p =
  match p with
  | PCon (c, a, _) -> is_pv (Syntax.name c) || (match a with Some q -> pat_has_pv q | None -> false)
  | PTuple ps -> List.exists pat_has_pv ps
  | POr (a, b) -> pat_has_pv a || pat_has_pv b
  | PAs (q, _) -> pat_has_pv q
  | PAnnot (q, _) -> pat_has_pv q
  | _ -> false

let rec irrefutable p =
  match p with
  | PWild | PVar _ -> true
  | PAs (q, _) -> irrefutable q
  | PAnnot (q, _) -> irrefutable q
  | _ -> false

(* polimorfik varyant desenleri: tüm program etiketleri tek tipte olduğundan, kapsayıcı olmayan eşlemeye çalışma
   zamanı hatası veren bir son kol eklenir (kapsamlılık denetimi bu tipte yanlış uyarı vermesin) *)
let pv_complete arms ps =
  if List.exists (fun a -> pat_has_pv a.pat) arms && not (List.exists (fun a -> a.guard = None && irrefutable a.pat) arms) then
    arms
    @ [ { pat = PWild; guard = None;
          body =
            mk
              (App
                 ( mk (Var (sym "raise")) ps,
                   mk (App (mk (Con (sym "Match_failure")) ps, mk (Str "polimorfik varyant eşlemesi: etiket kapsanmıyor") ps)) ps ))
              ps } ]
  else arms

let starts_param st = starts_pat_atom st || peek st = OP "?" || (peek st = OP "~" && peek_at st 1 = LPAREN)

(* parametre listesi (kaynak sırasıyla): `?(x = d)` varsayılanı `match %o_x with Some v -> v | None -> d` ile açılır *)
let wrap_params params body ps =
  List.fold_right
    (fun (k, _l, p, d) acc ->
      match (k, d, p) with
      | 2, Some e, PVar x ->
        let o = sym ("%o_" ^ name x) in
        let v = sym "%ov" in
        let m =
          mk
            (Match
               ( mk (Var o) ps,
                 [ { pat = PCon (sym "Some", Some (PVar v), ps); guard = None; body = mk (Var v) ps };
                   { pat = PCon (sym "None", None, ps); guard = None; body = e } ] ))
            ps
        in
        mk (Fun (PVar o, mk (Let (PVar x, m, acc)) ps)) ps
      | _ -> wrap_param p acc ps)
    params body

(* ------------------------------------------------------------ tip ifadeleri *)

let rec parse_type st =
  (* `x:t ->`, `~x:t ->` etiketleri tipten silinir (imza `type_sig`e yazılır); `?x:t` = `t option` *)
  let opt, lbl =
    match (peek st, peek_at st 1) with
    | IDENT s, COLON when s <> "" && s.[0] <> '~' && s.[0] <> '?' -> ignore (bump st); ignore (bump st); (false, Some (1, s))
    | IDENT s, _ when String.length s > 2 && (s.[0] = '~' || s.[0] = '?') && s.[String.length s - 1] = ':' ->
      ignore (bump st);
      (s.[0] = '?', Some ((if s.[0] = '?' then 2 else 1), String.sub s 1 (String.length s - 2)))
    | _ -> (false, None)
  in
  let t = parse_type_tuple st in
  let t = if opt then TECon ("option", [ t ]) else t in
  if eat st ARROW then begin
    let r = parse_type st in
    let rest = !type_sig in
    type_sig := (match lbl with Some kl -> kl | None -> (0, "")) :: rest;
    TEArrow (t, r)
  end
  else begin
    type_sig := [];
    t
  end


and parse_type_tuple st =
  let first = parse_type_app st in
  if peek st = STAR then begin
    let ts = ref [ first ] in
    while eat st STAR do
      ts := parse_type_app st :: !ts
    done;
    TETuple (List.rev !ts)
  end
  else first

and parse_type_app st =
  let base = ref (parse_type_atom st) in
  let go = ref true in
  while !go do
    match peek st with
    | IDENT name ->
      ignore (bump st);
      base := TECon (name, [ !base ])
    | _ -> go := false
  done;
  !base

(* `with type 'a t = ... and type u = ...` kısıtları (yoksa boş liste) *)
and parse_with_cs st : (string * string list * texpr) list =
  let cs = ref [] in
  let one () =
    expect st TYPE "`type`";
    let params =
      match peek st with
      | TYVAR v -> ignore (bump st); [ v ]
      | LPAREN ->
        ignore (bump st);
        let ps = ref [] in
        let go = ref true in
        while !go do
          (match bump st with
           | TYVAR v -> ps := v :: !ps
           | _ -> err st "tip parametresi bekleniyordu");
          if not (eat st COMMA) then go := false
        done;
        expect st RPAREN "`)`";
        List.rev !ps
      | _ -> []
    in
    let n = match bump st with IDENT s -> s | _ -> err st "tip adı bekleniyordu" in
    expect st EQ "`=`";
    cs := (n, params, parse_type st) :: !cs
  in
  while peek st = WITH do
    ignore (bump st);
    one ();
    while eat st AND do one () done
  done;
  List.rev !cs

(* paket imzası: `S` ya da `S with type t = ...` *)
and parse_pksig st : pksig =
  let p = match bump st with UIDENT p -> p | _ -> err st "modül tipi adı bekleniyordu" in
  (p, parse_with_cs st)

and parse_type_atom st =
  match peek st with
  | TYVAR v -> ignore (bump st); TEVar v
  | IDENT n -> ignore (bump st); TECon (n, [])
  | LBRACKET ->
    (* polimorfik varyant tipi `[ `A | `B of t ]`, `[> ...]`, `[< ...]` tek bir tipe (polyvar) indirgenir *)
    ignore (bump st);
    let depth = ref 1 in
    while !depth > 0 do
      (match bump st with
       | LBRACKET -> incr depth
       | RBRACKET -> decr depth
       | EOF -> err st "polimorfik varyant tipi kapanmıyor"
       | _ -> ())
    done;
    TECon ("polyvar", [])
  | LPAREN when peek_at st 1 = MODULE ->
    (* paket tipi: (module S) *)
    ignore (bump st);
    ignore (bump st);
    let sg = parse_pksig st in
    expect st RPAREN "`)`";
    TEPack (fst sg, snd sg)
  | LPAREN ->
    ignore (bump st);
    let t = parse_type st in
    if peek st = COMMA then begin
      let args = ref [ t ] in
      while eat st COMMA do
        args := parse_type st :: !args
      done;
      expect st RPAREN "`)`";
      match bump st with
      | IDENT n -> TECon (n, List.rev !args)
      | _ -> err st "tip yapıcısı adı bekleniyordu"
    end else begin
      expect st RPAREN "`)`";
      t
    end
  | other ->
    err st
      (Printf.sprintf "tip bekleniyordu ama %s bulundu" (token_text other))

let register_type_sig key = if List.exists (fun (k, _) -> k <> 0) !type_sig then Hashtbl.replace label_sigs key !type_sig

let parse_type_string (s : string) : texpr =
  let st = { toks = Lexer.lex s; i = 0 } in
  parse_type st

(* ------------------------------------------------------------ desenler *)

let rec parse_pattern st =
  let p = ref (parse_pat_tuple st) in
  while peek st = BAR do
    ignore (bump st);
    let q = parse_pat_tuple st in
    p := POr (!p, q)
  done;
  while peek st = AS do
    ignore (bump st);
    (match bump st with
     | IDENT s -> p := PAs (!p, sym s)
     | _ -> err st "`as` sonrasında değişken adı bekleniyordu")
  done;
  !p

and parse_pat_tuple st =
  let first = parse_pat_cons st in
  if peek st = COMMA then begin
    let ps = ref [ first ] in
    while eat st COMMA do
      ps := parse_pat_cons st :: !ps
    done;
    PTuple (List.rev !ps)
  end
  else first

and parse_pat_cons st =
  let p = parse_pat_app st in
  if peek st = COLONCOLON then begin
    let ps = pos st in
    ignore (bump st);
    let rest = parse_pat_cons st in
    PCon (sym "::", Some (PTuple [ p; rest ]), ps)
  end
  else p

and parse_pat_app st =
  match peek st with
  | UIDENT c ->
    let ps = pos st in
    ignore (bump st);
    let arg =
      if starts_pat_atom st || (match peek st with UIDENT _ -> true | _ -> false)
      then Some (parse_pat_atom st)
      else None
    in
    let arg = if arg = None && is_pv c then Some PWild else arg in
    PCon (sym c, arg, ps)
  | _ -> parse_pat_atom st

and parse_pat_atom st =
  let ps = pos st in
  match bump st with
  | UNDERSCORE -> PWild
  | IDENT s -> PVar (sym s)
  | UIDENT c -> PCon (sym c, (if is_pv c then Some PWild else None), ps)
  | INT n -> PInt n
  | OP "-" -> (
    match bump st with
    | INT n -> PInt (-n)
    | _ -> err st "`-` işaretinden sonra sayı bekleniyordu")
  | STR s -> PStr s
  | CHAR c ->
    if peek st = DOT && peek_at st 1 = DOT then begin
      ignore (bump st);
      ignore (bump st);
      match bump st with
      | CHAR d ->
        if d < c then err st "karakter aralığının başı sonundan büyük olamaz";
        PCharRange (c, d)
      | _ -> err st "aralığın sonunda karakter sabiti bekleniyordu"
    end
    else PChar c
  | TRUE -> PBool true
  | FALSE -> PBool false
  | LPAREN when peek st = MODULE ->
    ignore (bump st);
    let m = match bump st with UIDENT p -> p | _ -> err st "modül adı bekleniyordu" in
    expect st COLON "`:`";
    let sg = parse_pksig st in
    expect st RPAREN "`)`";
    pkg_marker m sg ps
  | LPAREN ->
    if eat st RPAREN then PUnit
    else begin
      let p = parse_pattern st in
      let p =
        if eat st COLON then begin
          let t = parse_type st in
          (match p with PVar f -> register_type_sig (Syntax.name f) | _ -> ());
          PAnnot (p, t)
        end
        else p
      in
      expect st RPAREN "`)`";
      p
    end
  | LBRACKET ->
    let elems = ref [] in
    if not (eat st RBRACKET) then begin
      let go = ref true in
      while !go do
        elems := parse_pat_cons st :: !elems;
        if not (eat st SEMI) then go := false
        else if peek st = RBRACKET then go := false
      done;
      expect st RBRACKET "`]`"
    end;
    List.fold_left
      (fun acc e -> PCon (sym "::", Some (PTuple [ e; acc ]), ps))
      (PCon (sym "[]", None, ps))
      !elems
  | LBRACE ->
    let fields = ref [] in
    let go = ref true in
    while !go do
      (match peek st with
       | UNDERSCORE -> ignore (bump st) (* { x; _ } *)
       | IDENT f ->
         ignore (bump st);
         let p = if eat st EQ then parse_pattern st else PVar (sym f) in
         fields := (sym f, p) :: !fields
       | t ->
         err st
           (Printf.sprintf "alan adı bekleniyordu ama %s bulundu" (token_text t)));
      if not (eat st SEMI) then go := false
      else if peek st = RBRACE then go := false
    done;
    expect st RBRACE "`}`";
    if !fields = [] then err st "boş kayıt deseni";
    PRecord (List.rev !fields, ps)
  | other ->
    st.i <- max 0 (st.i - 1);
    err st
      (Printf.sprintf "desen bekleniyordu ama %s bulundu" (token_text other))

(* ------------------------------------------------------------ ifadeler *)

let rec parse_expr st =
  let e = parse_nonseq st in
  if peek st = SEMI then begin
    (* `;` sonrası ifade başlamıyorsa sondaki `;` yok sayılır *)
    let save = st.i in
    ignore (bump st);
    let starts = starts_expr st in
    st.i <- save;
    if starts then begin
      ignore (bump st);
      let rest = parse_expr st in
      mk (Seq (e, rest)) e.pos
    end
    else e
  end
  else e

and parse_nonseq st =
  let ps = pos st in
  match peek st with
  | LET when peek_at st 1 = OPEN -> (
    ignore (bump st);
    ignore (bump st);
    match bump st with
    | UIDENT p ->
      expect st IN "`in`";
      let body = parse_expr st in
      mk (LetOpen (p, body)) ps
    | _ -> err st "modül adı bekleniyordu")
  | LET when peek_at st 1 = MODULE ->
    (* let module X = (val e : S) in body *)
    ignore (bump st);
    ignore (bump st);
    let x = match bump st with UIDENT n -> n | _ -> err st "modül adı bekleniyordu" in
    expect st EQ "`=`";
    (match peek st with
     | UIDENT p ->
       ignore (bump st);
       expect st IN "`in`";
       let body = parse_expr st in
       mk (LetModAlias (x, p, body)) ps
     | _ ->
       let e1, sg = parse_val_modexpr st in
       expect st IN "`in`";
       let body = parse_expr st in
       mk (LetModVal (x, e1, sg, body)) ps)
  | LET ->
    let rec_, binds = parse_let_header st in
    expect st IN "`in`";
    let body = parse_expr st in
    build_let st rec_ binds body ps
  | FUN ->
    ignore (bump st);
    let params = ref [] in
    while starts_param st do
      params := parse_param st :: !params
    done;
    if !params = [] then
      err st "`fun` sonrasında en az bir parametre bekleniyordu";
    expect st ARROW "`->`";
    let body = parse_expr st in
    wrap_params (List.rev !params) body ps
  | FUNCTION ->
    ignore (bump st);
    let arms = pv_complete (parse_arms st) ps in
    let v = sym "$f" in
    mk (Fun (PVar v, mk (Match (mk (Var v) ps, arms)) ps)) ps
  | MATCH ->
    ignore (bump st);
    let scrut = parse_expr st in
    expect st WITH "`with`";
    let arms = pv_complete (parse_arms st) ps in
    mk (Match (scrut, arms)) ps
  | TRY ->
    ignore (bump st);
    let body = parse_expr st in
    expect st WITH "`with`";
    let arms = parse_arms st in
    mk (Try (body, arms)) ps
  | WHILE ->
    (* while c do b done  ==>  let rec %loop = fun _ -> if c then (b; %loop ()) else () in %loop () *)
    ignore (bump st);
    let c = parse_expr st in
    expect st DO "`do`";
    let body = parse_expr st in
    expect st DONE "`done`";
    let lp = sym "%loop" in
    let call () = mk (App (mk (Var lp) ps, mk Unit ps)) ps in
    mk
      (LetRec
         ( [ (lp, mk (Fun (PWild, mk (If (c, mk (Seq (body, call ())) ps, mk Unit ps)) ps)) ps) ],
           call () ))
      ps
  | FOR ->
    (* for i = a to b do e done  ==>  let %lo = a in let %hi = b in
       let rec %loop = fun i -> if i <= %hi then (e; %loop (i + 1)) else () in %loop %lo   (downto: >=, - 1) *)
    ignore (bump st);
    let i = match bump st with IDENT s -> s | UNDERSCORE -> "_" | _ -> err st "döngü değişkeni bekleniyordu" in
    expect st EQ "`=`";
    let lo = parse_expr st in
    let up = match bump st with TO -> true | DOWNTO -> false | _ -> err st "`to` ya da `downto` bekleniyordu" in
    let hi = parse_expr st in
    expect st DO "`do`";
    let body = parse_expr st in
    expect st DONE "`done`";
    let lp = sym "%loop" and vlo = sym "%lo" and vhi = sym "%hi" in
    let v n = mk (Var n) ps in
    let step = app2 (if up then "+" else "-") (v (sym i)) (mk (Int 1) ps) in
    let test = app2 (if up then "<=" else ">=") (v (sym i)) (v vhi) in
    let next = mk (App (v lp, step)) ps in
    let loop = mk (Fun (PVar (sym i), mk (If (test, mk (Seq (body, next)) ps, mk Unit ps)) ps)) ps in
    mk
      (Let
         ( PVar vlo, lo,
           mk (Let (PVar vhi, hi, mk (LetRec ([ (lp, loop) ], mk (App (v lp, v vlo)) ps)) ps)) ps ))
      ps
  | IF ->
    ignore (bump st);
    let c = parse_expr st in
    expect st THEN "`then`";
    let t = parse_nonseq st in
    if eat st ELSE then begin
      let f = parse_nonseq st in
      mk (If (c, t, f)) ps
    end
    else mk (If (c, t, mk Unit ps)) ps
  | _ -> parse_assign st

(* sınıf gövdesi ön taraması: yöntem adı -> parametre sayısı (ileri başvurular için) *)
and scan_method_arities st =
  let i = ref st.i in
  let depth = ref 1 in
  let n = Array.length st.toks in
  while !depth > 0 && !i < n do
    (match fst st.toks.(!i) with
     | IDENT "object" | BEGIN | STRUCT | SIG -> incr depth
     | END -> decr depth
     | IDENT "method" when !depth = 1 ->
       let j = ref (!i + 1) in
       while !j < n && (match fst st.toks.(!j) with IDENT ("private" | "virtual") | OP "!" -> true | _ -> false) do incr j done;
       (match fst st.toks.(!j) with
        | IDENT m ->
          incr j;
          let cnt = ref 0 in
          let fin = ref false in
          while not !fin && !j < n do
            (match fst st.toks.(!j) with
             | EQ | COLON | EOF | END -> fin := true
             | LPAREN ->
               incr cnt;
               let d = ref 1 in
               incr j;
               while !d > 0 && !j < n do
                 (match fst st.toks.(!j) with LPAREN -> incr d | RPAREN -> decr d | _ -> ());
                 if !d > 0 then incr j
               done;
               incr j
             | IDENT _ | UNDERSCORE -> incr cnt; incr j
             | _ -> incr j)
          done;
          Hashtbl.replace method_arity m !cnt
        | _ -> ())
     | _ -> ());
    incr i
  done

(* `object` sözcüğünden sonra: (öz adı, öğeler, örnek değişkenleri); `end` çağıranda tüketilir *)
and parse_object st =
  scan_method_arities st;
  let self =
    if peek st = LPAREN then begin
      ignore (bump st);
      let s = match bump st with IDENT s -> s | _ -> err st "öz (self) adı bekleniyordu" in
      if eat st COLON then ignore (parse_type st);
      expect st RPAREN "`)`";
      s
    end
    else "%self"
  in
  let saved = !obj_inst_vars in
  let items = ref [] in
  let vals = ref [] in
  let fin = ref false in
  while not !fin do
    match peek st with
    | END -> fin := true
    | VAL ->
      ignore (bump st);
      if peek st = IDENT "mutable" then ignore (bump st);
      let x = match bump st with IDENT x -> x | _ -> err st "örnek değişkeni adı bekleniyordu" in
      if eat st COLON then ignore (parse_type st);
      expect st EQ "`=`";
      let e = parse_expr st in
      items := OVal (x, e) :: !items;
      vals := x :: !vals;
      obj_inst_vars := x :: !obj_inst_vars
    | IDENT "method" ->
      ignore (bump st);
      while (match peek st with IDENT ("private" | "virtual") | OP "!" -> true | _ -> false) do ignore (bump st) done;
      let m = match bump st with IDENT m -> m | _ -> err st "yöntem adı bekleniyordu" in
      let params = ref [] in
      while starts_param st do params := parse_param st :: !params done;
      if eat st COLON then ignore (parse_type st);
      if eat st EQ then begin
        let body = parse_expr st in
        items := OMeth (m, List.rev !params, body) :: !items
      end
    | IDENT "initializer" ->
      ignore (bump st);
      items := OInit (parse_expr st) :: !items
    | IDENT "inherit" ->
      let ips = pos st in
      ignore (bump st);
      let c = match bump st with IDENT c -> c | _ -> err st "sınıf adı bekleniyordu" in
      let args = ref [] in
      while starts_atom st do args := parse_atom st :: !args done;
      if eat st AS then ignore (bump st);
      (match Hashtbl.find_opt class_tbl c with
       | None -> err st (Printf.sprintf "`%s` sınıfı tanımlı değil" c)
       | Some (cparams, citems, cvals) ->
         let args = List.rev !args in
         let binds =
           List.mapi
             (fun i (_, _, p, _) ->
               match List.nth_opt args i with
               | Some a -> OBind (p, a)
               | None -> OBind (p, mk Unit ips))
             cparams
         in
         items := List.rev_append (binds @ citems) !items;
         vals := List.rev_append cvals !vals;
         obj_inst_vars := cvals @ !obj_inst_vars)
    | t -> err st (Printf.sprintf "nesne gövdesinde beklenmeyen %s" (token_text t))
  done;
  obj_inst_vars := saved;
  (self, List.rev !items, List.rev !vals)

and build_object self items ps =
  let v n = mk (Var (sym n)) ps in
  let rec go = function
    | [] -> v self
    | OBind (p, e) :: r -> mk (Let (p, e, go r)) ps
    | OVal (x, e) :: r -> mk (Let (PVar (sym x), mk (App (v "ref", e)) ps, go r)) ps
    | OMeth (m, params, body) :: r ->
      let f = if params = [] then mk (Fun (PWild, body)) ps else wrap_params params body ps in
      let add = mk (App (mk (App (mk (App (v "Object.add", v self)) ps, mk (Str m) ps)) ps, f)) ps in
      mk (Seq (add, go r)) ps
    | OInit e :: r -> mk (Seq (e, go r)) ps
  in
  mk (Let (PVar (sym self), mk (App (v "Object.make", mk Unit ps)) ps, go items)) ps

and parse_arms st =
  ignore (eat st BAR);
  let arms = ref [] in
  let go = ref true in
  while !go do
    let pat = parse_pattern st in
    let guard = if eat st WHEN then Some (parse_expr st) else None in
    expect st ARROW "`->`";
    let body = parse_expr st in
    arms := { pat; guard; body } :: !arms;
    if not (eat st BAR) then go := false
  done;
  List.rev !arms

and parse_assign st =
  let lhs = parse_tuple st in
  match peek st with
  | OP ":=" ->
    ignore (bump st);
    let rhs = parse_nonseq st in
    app2 ":=" lhs rhs
  | OP "<-" -> (
    ignore (bump st);
    let rhs = parse_nonseq st in
    match lhs.e with
    | App ({ e = Var b; _ }, { e = Var x; _ }) when name b = "!" && List.mem (name x) !obj_inst_vars ->
      app2 ":=" (mk (Var x) lhs.pos) rhs
    | EField (r, f) -> mk (ESetField (r, f, rhs)) lhs.pos
    | App ({ e = App ({ e = Var g; _ }, a); _ }, i) when name g = "Array.get" ->
      (* a.(i) <- v  ==>  Array.set a i v *)
      let p = lhs.pos in
      mk (App (mk (App (mk (App (mk (Var (sym "Array.set")) p, a)) p, i)) p, rhs)) p
    | _ -> err st "`<-` işaretinin solunda `kayıt.alan` ya da `dizi.(i)` bekleniyordu")
  | _ -> lhs

and parse_tuple st =
  let first = parse_or st in
  if peek st = COMMA then begin
    let es = ref [ first ] in
    while eat st COMMA do
      es := parse_or st :: !es
    done;
    mk (Tuple (List.rev !es)) first.pos
  end
  else first

and parse_or st =
  let lhs = parse_and st in
  match peek st with
  | OP "||" ->
    ignore (bump st);
    let rhs = parse_or st in
    mk (If (lhs, mk (Bool true) lhs.pos, rhs)) lhs.pos
  | _ -> lhs

and parse_and st =
  let lhs = parse_cmp st in
  match peek st with
  | OP "&&" ->
    ignore (bump st);
    let rhs = parse_and st in
    mk (If (lhs, rhs, mk (Bool false) lhs.pos)) lhs.pos
  | _ -> lhs

and parse_cmp st =
  let lhs = ref (parse_concat st) in
  let go = ref true in
  while !go do
    let op =
      match peek st with
      | EQ -> Some "="
      | OP (("<>" | "<" | ">" | "<=" | ">=" | "|>") as s) -> Some s
      | _ -> None
    in
    match op with
    | None -> go := false
    | Some op ->
      ignore (bump st);
      let rhs = parse_concat st in
      lhs := app2 op !lhs rhs
  done;
  !lhs

and parse_concat st =
  let lhs = parse_cons st in
  match peek st with
  | OP (("++" | "@" | "@@") as s) ->
    ignore (bump st);
    let rhs = parse_concat st in
    app2 s lhs rhs
  | _ -> lhs

and parse_cons st =
  let lhs = parse_add st in
  if peek st = COLONCOLON then begin
    ignore (bump st);
    let rhs = parse_cons st in
    cons_expr lhs rhs
  end
  else lhs

and parse_add st =
  let lhs = ref (parse_mul st) in
  let go = ref true in
  while !go do
    match peek st with
    | OP (("+" | "-" | "+." | "-.") as s) ->
      ignore (bump st);
      let rhs = parse_mul st in
      lhs := app2 s !lhs rhs
    | _ -> go := false
  done;
  !lhs

(* `**`, `lsl`, `lsr`, `asr`: sağa birleşir, `*`dan sıkı, önek `-`den gevşek bağlanır *)
and parse_pow st =
  let lhs = parse_unary st in
  match peek st with
  | OP (("**" | "lsl" | "lsr" | "asr") as s) ->
    ignore (bump st);
    let rhs = parse_pow st in
    app2 s lhs rhs
  | _ -> lhs

and parse_mul st =
  let lhs = ref (parse_pow st) in
  let go = ref true in
  while !go do
    let op =
      match peek st with
      | STAR -> Some "*"
      | OP (("/" | "mod" | "*." | "/." | "land" | "lor" | "lxor") as s) -> Some s
      | _ -> None
    in
    match op with
    | None -> go := false
    | Some op ->
      ignore (bump st);
      let rhs = parse_pow st in
      lhs := app2 op !lhs rhs
  done;
  !lhs

and parse_unary st =
  let ps = pos st in
  match peek st with
  | OP (("-" | "-.") as s) -> (
    ignore (bump st);
    let e = parse_unary st in
    match e.e with
    | Int n when s = "-" -> mk (Int (-n)) ps
    | Float f -> mk (Float (-.f)) ps
    | _ ->
      let f = if s = "-" then "~-" else "~-." in
      mk (App (mk (Var (sym f)) ps, e)) ps)
  | ASSERT ->
    (* assert e  ==>  if e then () else raise (Assert_failure "(satır L, sütun C)") *)
    ignore (bump st);
    let e = parse_app st in
    let msg = Printf.sprintf "(satır %d, sütun %d)" ps.line ps.col in
    mk (If (e, mk Unit ps,
            mk (App (mk (Var (sym "raise")) ps, mk (App (mk (Con (sym "Assert_failure")) ps, mk (Str msg) ps)) ps)) ps)) ps
  | LAZY ->
    (* lazy e  ==>  Lazy.from_fun (fun _ -> e) *)
    ignore (bump st);
    let e = parse_app st in
    mk (App (mk (Var (sym "Lazy.from_fun")) ps, mk (Fun (PWild, e)) ps)) ps
  | _ -> parse_app st

and parse_param st =
  match peek st with
  | IDENT s when String.length s > 1 && s.[0] = '~' ->
    ignore (bump st);
    let n = String.length s in
    if s.[n - 1] = ':' then begin
      let lbl = String.sub s 1 (n - 2) in
      let p = parse_pat_atom st in
      (1, lbl, p, None)
    end
    else (1, String.sub s 1 (n - 1), PVar (sym (String.sub s 1 (n - 1))), None)
  | IDENT s when String.length s > 1 && s.[0] = '?' ->
    ignore (bump st);
    let n = String.length s in
    if s.[n - 1] = ':' then err st "`?x:desen` parametresi desteklenmiyor; `?(x = varsayılan)` yazın"
    else (2, String.sub s 1 (n - 1), PVar (sym (String.sub s 1 (n - 1))), None)
  | OP "~" ->
    ignore (bump st);
    expect st LPAREN "`(`";
    let x = match bump st with IDENT x -> x | _ -> err st "etiketli parametre adı bekleniyordu" in
    if eat st COLON then ignore (parse_type st);
    expect st RPAREN "`)`";
    (1, x, PVar (sym x), None)
  | OP "?" ->
    ignore (bump st);
    expect st LPAREN "`(`";
    let x = match bump st with IDENT x -> x | _ -> err st "isteğe bağlı parametre adı bekleniyordu" in
    if eat st COLON then ignore (parse_type st);
    let d = if eat st EQ then Some (parse_nonseq st) else None in
    expect st RPAREN "`)`";
    (2, x, PVar (sym x), d)
  | _ -> (0, "", parse_pat_atom st, None)

and parse_arg st =
  match peek st with
  | IDENT s when String.length s > 1 && (s.[0] = '~' || s.[0] = '?') ->
    let ps = pos st in
    ignore (bump st);
    let n = String.length s in
    let kind = if s.[0] = '~' then 1 else 2 in
    if s.[n - 1] = ':' then (kind, String.sub s 1 (n - 2), parse_atom st)
    else begin
      let l = String.sub s 1 (n - 1) in
      (kind, l, mk (Var (sym l)) ps)
    end
  | _ -> (0, "", parse_atom st)

and parse_app st =
  let f = parse_atom st in
  let args = ref [] in
  while starts_atom st do
    args := parse_arg st :: !args
  done;
  let args = List.rev !args in
  (* `A e  ==>  PV_A e (etiket başta ise ilk argüman yüküdür) *)
  let f, args =
    match (f.e, args) with
    | App ({ e = Con c; _ } as ce, { e = Unit; _ }), (0, _, a) :: rest when is_pv (Syntax.name c) ->
      (mk (App (ce, a)) f.pos, rest)
    | _ -> (f, args)
  in
  let sg =
    match f.e with
    | Var v ->
      let nm = Syntax.name v in
      (* önce kendi modül önekleriyle (A.B.f, A.f), sonra yazıldığı gibi *)
      let rec try_prefix path =
        match path with
        | [] -> None
        | _ -> (
          match Hashtbl.find_opt label_sigs (String.concat "." (List.rev path) ^ "." ^ nm) with
          | Some sg -> Some sg
          | None -> try_prefix (List.tl path))
      in
      let prefixed = if String.contains nm '.' then None else try_prefix !module_path in
      (match (match prefixed with Some sg -> Some sg | None -> Hashtbl.find_opt label_sigs nm) with
       | Some sg -> Some sg
       | None -> (
         match String.rindex_opt nm '.' with
         | Some i -> Hashtbl.find_opt label_sigs (String.sub nm (i + 1) (String.length nm - i - 1))
         | None -> None))
    | _ -> None
  in
  let labeled = List.exists (fun (k, _, _) -> k <> 0) args in
  match sg with
  | None ->
    if labeled then err st "etiketli argümanlar yalnızca tanımı görünen (etiketli parametreli) işlevlere uygulanabilir";
    List.fold_left (fun f (_, _, a) -> mk (App (f, a)) f.pos) f args
  | Some sg ->
    let p = f.pos in
    let pos_args = ref (List.filter_map (fun (k, _, e) -> if k = 0 then Some e else None) args) in
    let lab = ref (List.filter_map (fun (k, l, e) -> if k <> 0 then Some (l, (k, e)) else None) args) in
    let out = ref [] in
    let stop = ref false in
    let rec go sgl =
      match sgl with
      | [] -> ()
      | (k, l) :: later ->
        if not !stop then begin
          (match k with
           | 0 -> (match !pos_args with e :: r -> out := e :: !out; pos_args := r | [] -> stop := true)
           | 1 -> (
             match List.assoc_opt l !lab with
             | Some (_, e) -> out := e :: !out; lab := List.remove_assoc l !lab
             | None -> stop := true)
           | _ -> (
             match List.assoc_opt l !lab with
             | Some (kk, e) ->
               out := (if kk = 1 then mk (App (mk (Con (sym "Some")) p, e)) p else e) :: !out;
               lab := List.remove_assoc l !lab
             | None ->
               if !pos_args <> [] || List.exists (fun (l2, _) -> List.exists (fun (_, l3) -> l3 = l2) later) !lab then
                 out := mk (Con (sym "None")) p :: !out
               else stop := true));
          go later
        end
    in
    go sg;
    (match !lab with
     | (l, _) :: _ -> err st (Printf.sprintf "`%s` etiketi bu işlevde yok ya da sırası uygun değil" l)
     | [] -> ());
    List.fold_left (fun f a -> mk (App (f, a)) f.pos) f (List.rev !out @ !pos_args)

(* önek `!`: uygulamadan da `.` alan erişiminden de sıkı bağlanır (`f !x`, `!r.a` = `(!r).a`) *)
and parse_bang st =
  if peek st = OP "!" then begin
    let ps = pos st in
    ignore (bump st);
    let a = parse_bang st in
    mk (App (mk (Var (sym "!")) ps, a)) ps
  end
  else parse_atom0 st

and parse_atom st =
  let e = ref (parse_bang st) in
  while peek st = DOT || peek st = OP "#" do
    if peek st = OP "#" then begin
      ignore (bump st);
      match bump st with
      | IDENT m ->
        let p = !e.pos in
        let send = mk (App (mk (App (mk (Var (sym "Object.send")) p, !e)) p, mk (Str m) p)) p in
        let zero = match Hashtbl.find_opt method_arity m with Some k -> k = 0 | None -> true in
        e := if zero then mk (App (send, mk Unit p)) p else send
      | _ -> err st "`#` sonrasında yöntem adı bekleniyordu"
    end else begin
    ignore (bump st);
    if peek st = LPAREN then begin
      (* dizi erişimi: e.(i)  ==>  Array.get e i *)
      ignore (bump st);
      let i = parse_expr st in
      expect st RPAREN "`)`";
      let p = !e.pos in
      e := mk (App (mk (App (mk (Var (sym "Array.get")) p, !e)) p, i)) p
    end
    else
    match bump st with
    | IDENT f -> e := mk (EField (!e, sym f)) !e.pos
    | _ -> err st "`.` sonrasında alan adı bekleniyordu"
    end
  done;
  !e

and parse_record_fields st =
  let fields = ref [] in
  let go = ref true in
  while !go do
    (match bump st with
     | IDENT f ->
       let fp = pos st in
       let v =
         if eat st EQ then parse_nonseq st else mk (Var (sym f)) fp
       in
       fields := (sym f, v) :: !fields
     | _ -> err st "alan adı bekleniyordu");
    if not (eat st SEMI) then go := false
    else if peek st = RBRACE then go := false
  done;
  expect st RBRACE "`}`";
  List.rev !fields

and parse_atom0 st =
  let ps = pos st in
  match bump st with
  | LBRACE -> (
    match (peek st, peek_at st 1) with
    | IDENT _, (EQ | SEMI | RBRACE) -> mk (ERecord (parse_record_fields st)) ps
    | _ ->
      let base = parse_or st in
      expect st WITH "`with`";
      let fs = parse_record_fields st in
      mk (EWith (base, fs)) ps)
  | INT n -> mk (Int n) ps
  | FLOAT f -> mk (Float f) ps
  | STR s -> mk (Str s) ps
  | CHAR c -> mk (Char c) ps
  | TRUE -> mk (Bool true) ps
  | FALSE -> mk (Bool false) ps
  | IDENT "new" when (match peek st with IDENT _ -> true | _ -> false) -> (
    match bump st with IDENT c -> mk (Var (sym ("new_" ^ c))) ps | _ -> assert false)
  | IDENT "object" ->
    let self, items, _ = parse_object st in
    expect st END "`end`";
    build_object self items ps
  | IDENT s when List.mem s !obj_inst_vars -> mk (App (mk (Var (sym "!")) ps, mk (Var (sym s)) ps)) ps
  | IDENT s -> mk (Var (sym s)) ps
  | UIDENT s -> if is_pv s then mk (App (mk (Con (sym s)) ps, mk Unit ps)) ps else mk (Con (sym s)) ps
  | BEGIN ->
    let e = parse_expr st in
    expect st END "`end`";
    e
  | LPAREN when peek st = MODULE ->
    (* paketleme: (module M : S) *)
    ignore (bump st);
    let m = match bump st with UIDENT p -> p | _ -> err st "modül adı bekleniyordu" in
    expect st COLON "`:`";
    let sg = parse_pksig st in
    expect st RPAREN "`)`";
    mk (Pack (m, sg)) ps
  | LPAREN ->
    if eat st RPAREN then mk Unit ps
    else begin
      match peek st, peek_at st 1 with
      | (OP _ | STAR | EQ), RPAREN ->
        let s =
          match bump st with
          | OP s -> s
          | STAR -> "*"
          | _ -> "="
        in
        ignore (bump st);
        mk (Var (sym s)) ps
      | _ ->
        let e = parse_expr st in
        let e =
          if eat st COLON then mk (Annot (e, parse_type st)) ps else e
        in
        expect st RPAREN "`)`";
        e
    end
  | LBRACKET when peek st = BAR || peek st = OP "||" ->
    (* dizi sabiti: [| e1; e2 |] / [||]  ==>  Array.of_list [e1; e2] *)
    let elems = ref [] in
    if eat st (OP "||") then expect st RBRACKET "`]`"
    else begin
      ignore (bump st);
      let go = ref true in
      while !go do
        elems := parse_nonseq st :: !elems;
        if not (eat st SEMI) then go := false
        else if peek st = BAR then go := false
      done;
      expect st BAR "`|`";
      expect st RBRACKET "`]`"
    end;
    let lst = List.fold_left (fun acc e -> cons_expr e acc) (mk (Con (sym "[]")) ps) !elems in
    mk (App (mk (Var (sym "Array.of_list")) ps, lst)) ps
  | LBRACKET ->
    let elems = ref [] in
    if not (eat st RBRACKET) then begin
      let go = ref true in
      while !go do
        elems := parse_nonseq st :: !elems;
        if not (eat st SEMI) then go := false
        else if peek st = RBRACKET then go := false
      done;
      expect st RBRACKET "`]`"
    end;
    List.fold_left
      (fun acc e -> cons_expr e acc)
      (mk (Con (sym "[]")) ps)
      !elems
  | other ->
    st.i <- max 0 (st.i - 1);
    err st
      (Printf.sprintf "ifade bekleniyordu ama %s bulundu" (token_text other))

(* ------------------------------------------------------------ let *)

and parse_let_header st =
  ignore (bump st);
  (* let *)
  let rec_ = eat st REC in
  let binds = ref [ parse_binding st rec_ ] in
  while eat st AND do
    binds := parse_binding st rec_ :: !binds
  done;
  (rec_, List.rev !binds)

and parse_binding st rec_ =
  let save = st.i in
  let ps = pos st in
  let name =
    match peek st with
    | IDENT s -> ignore (bump st); Some (sym s)
    | _ -> if is_op_paren st then Some (take_op_paren st) else None
  in
  let result =
    match name with
    | Some name ->
      let params = ref [] in
      while starts_param st do
        params := parse_param st :: !params
      done;
      let key = qual_name (Syntax.name name) in
      if List.exists (fun (k, _, _, _) -> k <> 0) !params then
        Hashtbl.replace label_sigs key (List.rev_map (fun (k, l, _, _) -> (k, l)) !params)
      else Hashtbl.remove label_sigs key;
      let locabs =
        if peek st = COLON && peek_at st 1 = TYPE then begin
          ignore (bump st);
          ignore (bump st);
          let names = ref [] in
          let go = ref true in
          while !go do
            match peek st with
            | IDENT v -> ignore (bump st); names := v :: !names
            | DOT -> ignore (bump st); go := false
            | _ -> err st "`type a b. T` biçiminde yerel soyut tip adları bekleniyordu"
          done;
          Some (List.rev !names, parse_type st)
        end
        else None
      in
      let ret =
        if locabs = None && eat st COLON then begin
          let t = parse_type st in
          if !params = [] then register_type_sig (qual_name (Syntax.name name));
          Some t
        end
        else None
      in
      if peek st = EQ then begin
        ignore (bump st);
        let body = parse_expr st in
        let body =
          match (locabs, ret) with
          | Some (names, t), _ -> mk (LocAbs (names, t, body)) ps
          | None, Some t -> mk (Annot (body, t)) ps
          | None, None -> body
        in
        let body = wrap_params (List.rev !params) body ps in
        Some (PVar name, body)
      end
      else begin
        (* `let x, y = ...` gibi: geri sar, desen olarak oku *)
        st.i <- save;
        None
      end
    | None -> None
  in
  match result with
  | Some r -> r
  | None ->
    if rec_ then err st "`let rec` için bir isim bekleniyordu";
    let p = parse_pattern st in
    expect st EQ "`=`";
    let body = parse_expr st in
    (p, body)

and rec_binds st binds =
  List.map
    (fun (p, e) ->
      match p with
      | PVar x -> (x, e)
      | _ -> err st "`let rec` yalnızca isimler bağlayabilir")
    binds

and build_let st rec_ binds body ps =
  if rec_ then mk (LetRec (rec_binds st binds, body)) ps
  else begin
    match binds with
    | [ (p, e) ] -> build_let1 p e body ps
    | _ :: _ :: _ ->
      (* `let p1 = e1 and p2 = e2 in b`: sağ yanlar önce, sonra desenler *)
      let tmps = List.mapi (fun i (_, e) -> ("%and" ^ string_of_int (i + 1), e)) binds in
      let inner =
        List.fold_right2
          (fun (t, _) (p, _) acc -> build_let1 p (mk (Var (sym t)) ps) acc ps)
          tmps binds body
      in
      List.fold_right
        (fun (t, e) acc -> mk (Let (PVar (sym t), e, acc)) ps)
        tmps inner
    | [] -> assert false
  end

and build_let1 p e body ps =
  match pkg_marker_of p with
  | Some (m, sg, _) -> mk (LetModVal (m, e, Some sg, body)) ps
  | None -> mk (Let (p, e, body)) ps

(* üst düzey `let p1 = e1 and p2 = e2` bildirimleri *)
and let_items ps binds =
  match binds with
  | [ (p, e) ] -> [ ILet (p, e) ]
  | _ ->
    let tmps = List.mapi (fun i (_, e) -> ("%and" ^ string_of_int (i + 1), e)) binds in
    List.map (fun (t, e) -> ILet (PVar (sym t), e)) tmps
    @ List.map2
        (fun (t, _) (p, _) -> ILet (p, mk (Var (sym t)) ps))
        tmps binds

(* ------------------------------------------------------------ tip bildirimleri *)

(* `(val e : S)` ya da `(val e)` *)
and parse_val_modexpr st =
  expect st LPAREN "`(`";
  expect st VAL "`val`";
  let e = parse_expr st in
  let sg = if eat st COLON then Some (parse_pksig st) else None in
  expect st RPAREN "`)`";
  (e, sg)

let parse_type_decl_gen st ~sig_ : type_decl * bool =
  let ps = pos st in
  ignore (bump st);
  (* type *)
  let params = ref [] in
  let anon = ref 0 in
  let anon_name () = incr anon; Printf.sprintf "_%d" !anon in
  (match peek st with
   | TYVAR v -> ignore (bump st); params := [ v ]
   | UNDERSCORE -> ignore (bump st); params := [ anon_name () ]
   | LPAREN ->
     ignore (bump st);
     let go = ref true in
     while !go do
       (match bump st with
        | TYVAR v -> params := v :: !params
        | UNDERSCORE -> params := anon_name () :: !params
        | _ -> err st "tip parametresi ('a gibi) bekleniyordu");
       if not (eat st COMMA) then go := false
     done;
     params := List.rev !params;
     expect st RPAREN "`)`"
   | _ -> ());
  let tname =
    match bump st with IDENT s -> s | _ -> err st "tip adı bekleniyordu"
  in
  let abstract = sig_ && peek st <> EQ in
  if not abstract then expect st EQ "`=`";
  let tbody =
    if abstract then Alias (TEVar "_") else
    match peek st with
    | BAR | UIDENT _ ->
      ignore (eat st BAR);
      let ctors = ref [] in
      let gctors = ref [] in
      let go = ref true in
      while !go do
        let c =
          match bump st with
          | UIDENT s -> sym s
          | _ -> err st "yapıcı adı (büyük harfle başlayan) bekleniyordu"
        in
        if peek st = COLON then begin
          ignore (bump st);
          let te = parse_type st in
          let arg, res = match te with TEArrow (a, r) -> (Some a, r) | r -> (None, r) in
          gctors := (c, arg, res) :: !gctors
        end
        else begin
          let arg = if eat st OF then Some (parse_type st) else None in
          ctors := (c, arg) :: !ctors
        end;
        if not (eat st BAR) then go := false
      done;
      if !gctors <> [] then begin
        if !ctors <> [] then err st "GADT ve sade yapıcılar aynı tipte karıştırılamaz";
        GVariant (List.rev !gctors)
      end
      else Variant (List.rev !ctors)
    | LBRACE ->
      ignore (bump st);
      let fields = ref [] in
      let go = ref true in
      while !go do
        let mut =
          match peek st with
          | IDENT "mutable" -> ignore (bump st); true
          | _ -> false
        in
        let f =
          match bump st with
          | IDENT s -> sym s
          | _ -> err st "alan adı bekleniyordu"
        in
        expect st COLON "`:`";
        let t = parse_type st in
        fields := (f, mut, t) :: !fields;
        if not (eat st SEMI) then go := false
        else if peek st = RBRACE then go := false
      done;
      expect st RBRACE "`}`";
      Record (List.rev !fields)
    | _ -> Alias (parse_type st)
  in
  ({ tname; params = !params; tbody; tpos = ps }, abstract)

(* `type a = ... and b = ...`: karşılıklı özyineleme için önce her tipin adı (ve
   parametre sayısı) boş bir kalıpla bildirilir; konumu (-1) bu kalıpları belirtir. *)
let parse_type_decls st : item list =
  let first = fst (parse_type_decl_gen st ~sig_:false) in
  let ds = ref [ first ] in
  while peek st = AND do
    ds := fst (parse_type_decl_gen st ~sig_:false) :: !ds
  done;
  match List.rev !ds with
  | [ d ] -> [ IType d ]
  | ds ->
    List.map (fun d -> IType { d with tbody = Variant []; tpos = { line = -1; col = 0 } }) ds
    @ List.map (fun d -> IType d) ds

(* ------------------------------------------------------------ program *)

let rec parse_item st : item list =
  match peek st with
  | TYPE -> parse_type_decls st
  | LET when peek_at st 1 <> OPEN && peek_at st 1 <> MODULE -> parse_let_item st
  | _ -> [ parse_item1 st ]

and parse_let_item st =
  let ps = pos st in
  let rec_, binds = parse_let_header st in
  if peek st = IN then begin
    ignore (bump st);
    let body = parse_expr st in
    [ IExpr (build_let st rec_ binds body ps) ]
  end
  else if rec_ then [ ILetRec (rec_binds st binds) ]
  else let_items ps binds

and parse_item1 st =
  match peek st with
  | IDENT "class" ->
    let ps = pos st in
    ignore (bump st);
    if peek st = IDENT "virtual" then ignore (bump st);
    let cname = match bump st with IDENT c -> c | _ -> err st "sınıf adı bekleniyordu" in
    let params = ref [] in
    while starts_param st do params := parse_param st :: !params done;
    let params = List.rev !params in
    if eat st COLON then ignore (parse_type st);
    expect st EQ "`=`";
    (match bump st with IDENT "object" -> () | _ -> err st "yalnızca `class ad = object ... end` biçimi desteklenir");
    let self, items, vals = parse_object st in
    expect st END "`end`";
    Hashtbl.replace class_tbl cname (params, items, vals);
    ILet (PVar (sym ("new_" ^ cname)), wrap_params params (build_object self items ps) ps)
  | EXCEPTION ->
    let ps = pos st in
    ignore (bump st);
    let c =
      match bump st with
      | UIDENT s -> sym s
      | _ -> err st "istisna adı (büyük harfle başlayan) bekleniyordu"
    in
    let arg = if eat st OF then Some (parse_type st) else None in
    IException (c, arg, ps)
  | MODULE -> parse_module st
  | OPEN -> (
    let ps = pos st in
    ignore (bump st);
    match bump st with
    | UIDENT p -> IOpen (p, ps)
    | _ -> err st "modül adı bekleniyordu")
  | INCLUDE -> (
    let ps = pos st in
    ignore (bump st);
    match bump st with
    | UIDENT p -> IInclude (p, ps)
    | _ -> err st "modül adı bekleniyordu")
  | LET when peek_at st 1 = OPEN || peek_at st 1 = MODULE -> IExpr (parse_expr st)
  | LET ->
    let ps = pos st in
    let rec_, binds = parse_let_header st in
    if peek st = IN then begin
      ignore (bump st);
      let body = parse_expr st in
      IExpr (build_let st rec_ binds body ps)
    end
    else if rec_ then ILetRec (rec_binds st binds)
    else begin
      match binds with
      | (p, e) :: _ -> ILet (p, e)
      | [] -> assert false
    end
  | _ -> IExpr (parse_expr st)

and parse_module st =
  let ps = pos st in
  ignore (bump st);
  if peek st = TYPE then begin
    ignore (bump st);
    let name =
      match bump st with UIDENT n -> n | _ -> err st "modül tipi adı bekleniyordu"
    in
    expect st EQ "`=`";
    IModType (name, parse_sigexpr st, ps)
  end
  else begin
    let name =
      match bump st with UIDENT n -> n | _ -> err st "modül adı bekleniyordu"
    in
    let params = ref [] in
    while peek st = LPAREN do
      ignore (bump st);
      let x =
        match bump st with UIDENT n -> n | _ -> err st "functor parametre adı bekleniyordu"
      in
      expect st COLON "`:`";
      let sg = parse_sigexpr st in
      expect st RPAREN "`)`";
      params := (x, Some sg) :: !params
    done;
    module_path := name :: !module_path;
    let msig = (try if eat st COLON then Some (parse_sigexpr st) else None with e -> module_path := List.tl !module_path; raise e) in
    expect st EQ "`=`";
    let body = (try parse_modexpr st with e -> module_path := List.tl !module_path; raise e) in
    module_path := List.tl !module_path;
    IModule { mname = name; mparams = List.rev !params; msig; mbody = body; mpos = ps }
  end

and parse_modexpr st =
  let ps = pos st in
  match peek st with
  | STRUCT ->
    ignore (bump st);
    let items = ref [] in
    while peek st <> END do
      while eat st SEMISEMI do () done;
      if peek st = END then ()
      else begin
        if peek st = EOF then err st "`end` bekleniyordu";
        List.iter
          (function
            | IExpr e ->
              raise
                (Syntax_error
                   ( "modül gövdesinde çıplak ifade olamaz; `let _ = ...` kullanın",
                     e.pos ))
            | it -> items := it :: !items)
          (parse_item st)
      end
    done;
    expect st END "`end`";
    { m = MStruct (List.rev !items); mepos = ps }
  | LPAREN when peek_at st 1 = VAL ->
    let e, sg = parse_val_modexpr st in
    { m = MVal (e, sg); mepos = ps }
  | UIDENT p ->
    ignore (bump st);
    let base = ref { m = MPath p; mepos = ps } in
    while peek st = LPAREN do
      ignore (bump st);
      let arg = parse_modexpr st in
      expect st RPAREN "`)`";
      base := { m = MApp (!base, arg); mepos = ps }
    done;
    !base
  | LPAREN ->
    ignore (bump st);
    let me = parse_modexpr st in
    let me =
      if eat st COLON then { m = MConstraint (me, parse_sigexpr st); mepos = ps }
      else me
    in
    expect st RPAREN "`)`";
    me
  | t ->
    err st (Printf.sprintf "modül ifadesi bekleniyordu ama %s bulundu" (token_text t))

(* `S with type 'a t = ... and type u = ...` kısıtları *)
and parse_with st (base : sigexpr) : sigexpr =
  let cs = parse_with_cs st in
  if cs = [] then base else SigWith (base, cs)

and parse_sigexpr st =
  match peek st with
  | SIG ->
    ignore (bump st);
    let items = ref [] in
    while peek st <> END do
      if peek st = EOF then err st "`end` bekleniyordu";
      let ps = pos st in
      (match peek st with
       | VAL ->
         ignore (bump st);
         let name =
           match bump st with
           | IDENT s -> s
           | LPAREN -> (
             let s =
               match bump st with
               | OP s -> s
               | STAR -> "*"
               | EQ -> "="
               | _ -> err st "işleç bekleniyordu"
             in
             expect st RPAREN "`)`";
             s)
           | _ -> err st "değer adı bekleniyordu"
         in
         expect st COLON "`:`";
         let t = parse_type st in
         register_type_sig (qual_name name);
         items := SVal (name, t, ps) :: !items
       | TYPE ->
         let d, abs = parse_type_decl_gen st ~sig_:true in
         items := SType (d, abs) :: !items
       | EXCEPTION -> (
         ignore (bump st);
         match bump st with
         | UIDENT s ->
           let arg = if eat st OF then Some (parse_type st) else None in
           items := SExn (sym s, arg, ps) :: !items
         | _ -> err st "istisna adı bekleniyordu")
       | INCLUDE -> (
         ignore (bump st);
         match bump st with
         | UIDENT s -> items := SInclude s :: !items
         | _ -> err st "modül tipi adı bekleniyordu")
       | MODULE -> (
         ignore (bump st);
         match bump st with
         | UIDENT s ->
           expect st COLON "`:`";
           items := SMod (s, parse_sigexpr st) :: !items
         | _ -> err st "modül adı bekleniyordu")
       | t ->
         err st
           (Printf.sprintf "imza öğesi (val/type/exception/module) bekleniyordu ama %s bulundu"
              (token_text t)))
    done;
    expect st END "`end`";
    parse_with st (SigBody (List.rev !items))
  | UIDENT p ->
    ignore (bump st);
    parse_with st (SigPath p)
  | t -> err st (Printf.sprintf "imza bekleniyordu ama %s bulundu" (token_text t))

let parse_program (src : string) : item list =
  let st = { toks = Lexer.lex src; i = 0 } in
  module_path := [];
  (* kullanılan polimorfik varyant etiketleri (ilk görünme sırasıyla) tek bir tipte toplanır *)
  let tags = ref [] in
  Array.iter (fun (t, _) -> match t with UIDENT s when is_pv s && not (List.mem s !tags) -> tags := s :: !tags | _ -> ()) st.toks;
  let tags = List.rev !tags in
  let items = ref [] in
  let fin = ref false in
  while not !fin do
    while eat st SEMISEMI do () done;
    if peek st = EOF then fin := true
    else begin
      items := List.rev_append (parse_item st) !items;
      match peek st with
      | SEMISEMI | EOF | LET | TYPE | EXCEPTION | MODULE | OPEN | INCLUDE | IDENT "class" -> ()
      | t ->
        err st
          (Printf.sprintf
             "beklenmeyen %s; bir önceki tanımın sonunda `;;` eksik olabilir"
             (token_text t))
    end
  done;
  let body = List.rev !items in
  if tags = [] then body
  else
    IType
      { tname = "polyvar"; params = [];
        tbody = Variant (List.map (fun t -> (sym t, Some (TECon ("unit", [])))) tags);
        tpos = { line = 1; col = 1 } }
    :: body
