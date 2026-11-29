(* AST'nin değişmez, tek satırlık metin dökümü (bootstrap karşılaştırması için).
   Konumlar dökümde yoktur; Atac'taki ayrıştırıcı aynı biçimi üretmelidir. *)

open Syntax

let q s = "\"" ^ Lexer.dump_escape s ^ "\""
let par l = "(" ^ String.concat " " l ^ ")"
let opt f = function None -> "-" | Some x -> f x
let sy s = name s

let rec ty = function
  | TEVar v -> par [ "TEVar"; v ]
  | TECon (n, ts) -> par ("TECon" :: n :: List.map ty ts)
  | TEArrow (a, b) -> par [ "TEArrow"; ty a; ty b ]
  | TETuple ts -> par ("TETuple" :: List.map ty ts)
  | TEPack (n, cs) -> par ("TEPack" :: n :: List.map wcons cs)

and wcons (n, ps, t) = par [ n; par ps; ty t ]

let psg ((n, cs) : pksig) = if cs = [] then n else par ("PkgWith" :: n :: List.map wcons cs)

let rec pat = function
  | PWild -> "PWild"
  | PVar x -> par [ "PVar"; sy x ]
  | PInt n -> par [ "PInt"; string_of_int n ]
  | PStr s -> par [ "PStr"; q s ]
  | PChar c -> par [ "PChar"; string_of_int c ]
  | PCharRange (a, b) -> par [ "PRange"; string_of_int a; string_of_int b ]
  | PBool b -> par [ "PBool"; string_of_bool b ]
  | PUnit -> "PUnit"
  | PTuple ps -> par ("PTuple" :: List.map pat ps)
  | PCon (c, a, _) -> par [ "PCon"; sy c; opt pat a ]
  | PAnnot (p, t) -> par [ "PAnnot"; pat p; ty t ]
  | PAs (p, x) -> par [ "PAs"; pat p; sy x ]
  | POr (a, b) -> par [ "POr"; pat a; pat b ]
  | PRecord (fs, _) -> par ("PRecord" :: List.map (fun (f, p) -> par [ sy f; pat p ]) fs)

let rec expr (e : expr) =
  match e.e with
  | Int n -> par [ "Int"; string_of_int n ]
  | Float f -> par [ "Float"; Eval.fmt_float f ]
  | Str s -> par [ "Str"; q s ]
  | Char c -> par [ "Char"; string_of_int c ]
  | Bool b -> par [ "Bool"; string_of_bool b ]
  | Unit -> "Unit"
  | Var x -> par [ "Var"; sy x ]
  | Con c -> par [ "Con"; sy c ]
  | Tuple es -> par ("Tuple" :: List.map expr es)
  | App (f, a) -> par [ "App"; expr f; expr a ]
  | Fun (p, b) -> par [ "Fun"; pat p; expr b ]
  | Let (p, a, b) -> par [ "Let"; pat p; expr a; expr b ]
  | LetRec (bs, b) -> par [ "LetRec"; binds bs; expr b ]
  | If (a, b, c) -> par [ "If"; expr a; expr b; expr c ]
  | Match (s, arms) -> par [ "Match"; expr s; par (List.map arm arms) ]
  | Seq (a, b) -> par [ "Seq"; expr a; expr b ]
  | Annot (a, t) -> par [ "Annot"; expr a; ty t ]
  | Try (s, arms) -> par [ "Try"; expr s; par (List.map arm arms) ]
  | ERecord fs -> par ("ERecord" :: List.map (fun (f, v) -> par [ sy f; expr v ]) fs)
  | EField (a, f) -> par [ "EField"; expr a; sy f ]
  | EWith (a, fs) ->
    par ("EWith" :: expr a :: List.map (fun (f, v) -> par [ sy f; expr v ]) fs)
  | ESetField (a, f, v) -> par [ "ESetField"; expr a; sy f; expr v ]
  | LetOpen (m, b) -> par [ "LetOpen"; m; expr b ]
  | Pack (m, sg) -> par [ "Pack"; m; psg sg ]
  | LetModVal (x, e, sg, b) -> par [ "LetModVal"; x; expr e; opt psg sg; expr b ]
  | LetModAlias (x, p, b) -> par [ "LetModAlias"; x; p; expr b ]
  | LocAbs (ns, t, b) -> par [ "LocAbs"; par ns; ty t; expr b ]
  | LFun (k, l, p, b) -> par [ "LFun"; string_of_int k; l; pat p; expr b ]
  | LApp (f, args, _) ->
    par ("LApp" :: expr f :: List.map (fun (k, l, a) -> par [ string_of_int k; l; expr a ]) args)

and binds bs = par (List.map (fun (x, e) -> par [ sy x; expr e ]) bs)
and arm a = par [ "Arm"; pat a.pat; opt expr a.guard; expr a.body ]

let tdecl d =
  let body =
    match d.tbody with
    | Variant cs -> par ("Variant" :: List.map (fun (c, a) -> par [ sy c; opt ty a ]) cs)
    | GVariant cs ->
      par ("GVariant" :: List.map (fun (c, a, r) -> par [ sy c; opt ty a; ty r ]) cs)
    | Alias t -> par [ "Alias"; ty t ]
    | Record fs ->
      par ("Record" :: List.map (fun (f, m, t) -> par [ sy f; string_of_bool m; ty t ]) fs)
  in
  par [ "TypeDecl"; d.tname; par d.params; body; string_of_bool (d.tpos.line < 0) ]

let rec sigexpr = function
  | SigPath p -> par [ "SigPath"; p ]
  | SigBody its -> par ("SigBody" :: List.map sig_item its)
  | SigWith (s, cs) ->
    par ("SigWith" :: sigexpr s :: List.map wcons cs)

and sig_item = function
  | SVal (n, t, _) -> par [ "SVal"; n; ty t ]
  | SType (d, abs) -> par [ "SType"; tdecl d; string_of_bool abs ]
  | STypeR d -> par [ "STypeR"; tdecl d ]
  | SExn (c, a, _) -> par [ "SExn"; sy c; opt ty a ]
  | SMod (n, s) -> par [ "SMod"; n; sigexpr s ]
  | SInclude s -> par [ "SInclude"; s ]

let rec item = function
  | IModule m ->
    par
      [ "IModule"; m.mname;
        par (List.map (fun (x, s) -> par [ x; opt sigexpr s ]) m.mparams);
        opt sigexpr m.msig; modexpr m.mbody ]
  | IModType (n, s, _) -> par [ "IModType"; n; sigexpr s ]
  | IOpen (m, _) -> par [ "IOpen"; m ]
  | IInclude (m, _) -> par [ "IInclude"; m ]
  | ICoerce (n, o, t1, t2, _) -> par [ "ICoerce"; opt sy n; sy o; ty t1; ty t2 ]
  | IExpr e -> par [ "IExpr"; expr e ]
  | ILet (p, e) -> par [ "ILet"; pat p; expr e ]
  | ILetRec bs -> par [ "ILetRec"; binds bs ]
  | IType d -> par [ "IType"; tdecl d ]
  | IException (c, a, _) -> par [ "IException"; sy c; opt ty a ]

and modexpr m =
  match m.m with
  | MStruct its -> par ("MStruct" :: List.map item its)
  | MPath p -> par [ "MPath"; p ]
  | MApp (a, b) -> par [ "MApp"; modexpr a; modexpr b ]
  | MConstraint (a, s) -> par [ "MConstraint"; modexpr a; sigexpr s ]
  | MVal (e, sg) -> par [ "MVal"; expr e; opt psg sg ]

let dump (src : string) : string =
  try
    String.concat "" (List.map (fun it -> item it ^ "\n") (Parser.parse_program src))
  with Syntax_error (m, p) -> Printf.sprintf "ERROR %d:%d %s\n" p.line p.col m
