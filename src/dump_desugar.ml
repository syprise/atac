(* desugar dökümü: Kernel IR'nin KARARLI, tek satırlık s-ifade biçimi (bootstrap karşılaştırması için).
   Başlangıç durumu main.ml ile aynı: yerleşikler (Desugar.add_prim, yuvalar 0..n-1), sonra prelude'un
   her öğesi Desugar.desugar_item ile indirilir (yuva sayacı sürer). Hedef dosyanın her öğesi sırayla
   denetlenir ve indirilir; her öğe tek satırdır; hata olursa `ERROR satır:sütun <tür> mesaj`
   (tür: Sözdizimi hatası | Modül hatası | Tip hatası | Derleme hatası) ve durulur.
   
   Biçim:  ifade  (int 3) (float 1.5) (str "a") (char 97) (bool true) unit
                  (local i) (global s) (con0 "C" tag) (confn "C" tag) (conapp "C" tag e)
                  (tuple e..) (fun e) (app f a) (prim1 "p" a) (prim2 "p" a b) (let a b)
                  (letrec (r..) b) (if c t f) (match s (arm..) "msg") (seq a b)
                  (record ("f" e)..) (field e i) (setfield r i v) (with r (i e)..) (try b (arm..))
           kol    (arm pat nvars guard|- body)
           desen  pwild (pvar k) (pint n) (pstr "s") (pchar n) (prange a b) (pbool b) punit
                  (ptuple p..) (pcon "C" tag p|-) (por a b) (pas p k) (prec (i p)..)
           öğe    (expr e) (let e pat nvars (("x" slot)..)) (letrec (("x" slot e)..)) (type "t") (exception "E") *)

open Syntax
open Kernel

let q s = "\"" ^ Lexer.dump_escape s ^ "\""
let par l = "(" ^ String.concat " " l ^ ")"
let qn s = q (name s)

let d_value = function
  | VInt n -> par [ "int"; string_of_int n ]
  | VFloat f -> par [ "float"; Eval.fmt_float f ]
  | VStr s -> par [ "str"; q s ]
  | VChar c -> par [ "char"; string_of_int c ]
  | VBool b -> par [ "bool"; string_of_bool b ]
  | VUnit -> "unit"
  | _ -> "<?>"

let opt f = function None -> "-" | Some x -> f x

let rec d_pat = function
  | KPWild -> "pwild"
  | KPVar k -> par [ "pvar"; string_of_int k ]
  | KPInt n -> par [ "pint"; string_of_int n ]
  | KPStr s -> par [ "pstr"; q s ]
  | KPChar c -> par [ "pchar"; string_of_int c ]
  | KPCharRange (a, b) -> par [ "prange"; string_of_int a; string_of_int b ]
  | KPBool b -> par [ "pbool"; string_of_bool b ]
  | KPUnit -> "punit"
  | KPTuple ps -> par ("ptuple" :: List.map d_pat ps)
  | KPCon (c, t, a) -> par [ "pcon"; qn c; string_of_int t; opt d_pat a ]
  | KPOr (a, b) -> par [ "por"; d_pat a; d_pat b ]
  | KPAs (p, k) -> par [ "pas"; d_pat p; string_of_int k ]
  | KPRecord fs -> par ("prec" :: List.map (fun (i, p) -> par [ string_of_int i; d_pat p ]) fs)

let rec d_expr (e : kexpr) =
  match e with
  | KConst v -> d_value v
  | KLocal i -> par [ "local"; string_of_int i ]
  | KGlobal s -> par [ "global"; string_of_int s ]
  | KCon0 (c, t) -> par [ "con0"; qn c; string_of_int t ]
  | KConFn (c, t) -> par [ "confn"; qn c; string_of_int t ]
  | KConApp (c, t, a) -> par [ "conapp"; qn c; string_of_int t; d_expr a ]
  | KTuple es -> par ("tuple" :: List.map d_expr (Array.to_list es))
  | KFun b -> par [ "fun"; d_expr b ]
  | KApp (f, a) -> par [ "app"; d_expr f; d_expr a ]
  | KPrim1 (p, a) -> par [ "prim1"; q p.pname; d_expr a ]
  | KPrim2 (p, a, b) -> par [ "prim2"; q p.pname; d_expr a; d_expr b ]
  | KLet (a, b) -> par [ "let"; d_expr a; d_expr b ]
  | KLetRec (rs, b) -> par [ "letrec"; par (List.map d_expr rs); d_expr b ]
  | KIf (c, t, f) -> par [ "if"; d_expr c; d_expr t; d_expr f ]
  | KMatch (s, arms, msg) -> par [ "match"; d_expr s; par (List.map d_arm arms); q msg ]
  | KSeq (a, b) -> par [ "seq"; d_expr a; d_expr b ]
  | KRecord (names, es) ->
    par
      ("record"
       :: List.map2 (fun n x -> par [ qn n; d_expr x ]) (Array.to_list names) (Array.to_list es))
  | KField (r, i) -> par [ "field"; d_expr r; string_of_int i ]
  | KSetField (r, i, v) -> par [ "setfield"; d_expr r; string_of_int i; d_expr v ]
  | KWith (r, fs) ->
    par ("with" :: d_expr r :: List.map (fun (i, x) -> par [ string_of_int i; d_expr x ]) fs)
  | KTry (b, arms) -> par [ "try"; d_expr b; par (List.map d_arm arms) ]

and d_arm (a : karm) =
  par [ "arm"; d_pat a.kpat; string_of_int a.nvars; opt d_expr a.kguard; d_expr a.kbody ]

let d_item = function
  | KIExpr e -> par [ "expr"; d_expr e ]
  | KILet (e, p, n, binds) ->
    par
      [ "let"; d_expr e; d_pat p; string_of_int n;
        par (List.map (fun (x, s) -> par [ qn x; string_of_int s ]) binds) ]
  | KILetRec binds ->
    par
      [ "letrec";
        par (List.map (fun (x, s, e) -> par [ qn x; string_of_int s; d_expr e ]) binds) ]
  | KIType n -> par [ "type"; q n ]
  | KIException n -> par [ "exception"; q n ]

let run (src : string) : string =
  begin
    let ts = Types.create () in
    List.iter
      (fun (n, sg, ar, f) ->
        Types.add_builtin ts n sg;
        Desugar.add_prim { Kernel.pname = n; arity = ar; fn = f })
      Eval.prim_defs;
    Modules.register_prim_modules (List.map (fun (n, _, _, _) -> n) Eval.prim_defs);
    List.iter
      (fun it ->
        ignore (Types.check_item ts it);
        ignore (Desugar.desugar_item it))
      (Modules.elab_program (Parser.parse_program Prelude_src.source));
    let b = Buffer.create 1024 in
    let err kind m (p : pos) = Printf.bprintf b "ERROR %d:%d %s %s\n" p.line p.col kind m in
    (match Parser.parse_program src with
     | exception Syntax_error (m, p) -> err "Sözdizimi hatası" m p
     | items -> (
       match Modules.elab_program items with
       | exception Compile_error (m, p) -> err "Modül hatası" m p
       | items -> (
         try
           List.iter
             (fun item ->
               (match Types.check_item ts item with
                | exception Type_error (m, p) ->
                  err "Tip hatası" m p;
                  raise Exit
                | _ -> ());
               match Desugar.desugar_item item with
               | exception Compile_error (m, p) ->
                 err "Derleme hatası" m p;
                 raise Exit
               | k -> Buffer.add_string b (d_item k ^ "\n"))
             items
         with Exit -> ())));
    Buffer.contents b
  end
