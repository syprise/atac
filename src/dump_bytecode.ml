(* bayt kodu dökümü (bootstrap): Kernel IR'dan Bytecode.compile_toplevel ile üretilen kodların KARARLI s-ifade biçimi.
   Çıktı: önce prelude'un öğeleri, ardından `;target` satırı, sonra hedef dosyanın öğeleri (öğe başına bir satır).
   Hata olursa `ERROR satır:sütun <tür> mesaj` (hedef öğelerinde) ve durulur. Başlangıç durumu Dump_desugar.run ile aynıdır.

   öğe     (expr CODE) (let CODE pat nvars (("x" slot)..)) (letrec (("x" slot CODE)..)) (type "t") (exception "E")
           (pat biçimi Dump_desugar'daki gibi)
   kod     (code "ad" nparams maxstack (instr..) WRAP|-)        ; WRAP de bir kod
           (up n)   ; wrap zincirinin sonunda sahibi olan koda geri başvuru: n = çevreleyen kod yığınında yukarı kaç seviye
                    ; (0 = hemen çevreleyen kod). (up n) yalnızca (enter ..) ve (pap ..) içinde, wrap zincirinde görünür.
   değer   (int n) (float f) (str "s") (char n) (bool b) unit (tuple v..) (con "C" tag v|-) (confn "C" tag) (prim "ad")
   loc     (s n) (c n) dead          opd   stk (l n) (c n) (k değer) (g n)
   komut   (const v) (local n) (cap n) (global n) pop (slide n) (drop n) (con "C" tag) (tuple n)
           (closure CODE (loc..)) (mkrec ((CODE (loc..))..)) call tailcall ret (prim1 "p") (prim2 "p")
           (arith k "p" opd opd) (jmpcmp k "p" opd opd target) (pap CODE) (enter CODE nparams ncaps)
           (calln n opd) (tailcalln n opd) (callo opd) (tailcallo opd) (jmp t) (jmpnot t) (record ("f"..)) (field i)
           (setfield i) withcopy (withset i) match (switch (t..) def) (reserve n) (storeslot n) dup (ptag a b) (pargstore n)
           (pnthstore i s) (pfieldstore i s) parg (pnth i) (pfield i) (pint n t) (pstr "s" t) (pchar n t) (pcharrange a b t)
           (pbool b t) (fail "msg") (try t) poptry reraise *)

open Syntax
open Kernel

let q = Dump_desugar.q
let par = Dump_desugar.par
let qn = Dump_desugar.qn
let opt = Dump_desugar.opt
let i = string_of_int

let rec d_val = function
  | VInt n -> par [ "int"; i n ]
  | VFloat f -> par [ "float"; Eval.fmt_float f ]
  | VStr s -> par [ "str"; q s ]
  | VChar c -> par [ "char"; i c ]
  | VBool b -> par [ "bool"; string_of_bool b ]
  | VUnit -> "unit"
  | VTuple vs -> par ("tuple" :: List.map d_val (Array.to_list vs))
  | VCon (c, t, a) -> par [ "con"; qn c; i t; opt d_val a ]
  | VConFn (c, t) -> par [ "confn"; qn c; i t ]
  | VPrim (p, []) -> par [ "prim"; q p.pname ]
  | _ -> "<?>"

let d_loc = function
  | LSlot n -> par [ "s"; i n ]
  | LCap n -> par [ "c"; i n ]
  | LDead -> "dead"

let d_opd = function
  | OStk -> "stk"
  | OLoc n -> par [ "l"; i n ]
  | OCap n -> par [ "c"; i n ]
  | OConst v -> par [ "k"; d_val v ]
  | OGlobal n -> par [ "g"; i n ]

let locs a = par (List.map d_loc (Array.to_list a))

(* `wrap` zinciri sonunda sahibi olan koda IEnterDirect ile geri döner (döngü): iç içe kodların yığını tutulur;
   daha önce açılmış bir kod `(up n)` ile yazılır (n = o koda kadar yukarı kaç kod seviyesi, 0 = hemen çevreleyen). *)
let stack : code list ref = ref []

let rec d_code (c : code) =
  let rec find k = function
    | [] -> None
    | x :: r -> if x == c then Some k else find (k + 1) r
  in
  match find 0 !stack with
  | Some k -> par [ "up"; i k ]
  | None ->
    let saved = !stack in
    stack := c :: saved;
    let r =
      par
        [ "code"; q c.cname; i c.nparams; i c.maxstack;
          par (List.map d_instr (Array.to_list c.instrs));
          opt d_code c.wrap ]
    in
    stack := saved;
    r

and d_instr = function
  | IConst v -> par [ "const"; d_val v ]
  | ILocal n -> par [ "local"; i n ]
  | ICap n -> par [ "cap"; i n ]
  | IGlobal n -> par [ "global"; i n ]
  | IPop -> "pop"
  | ISlide n -> par [ "slide"; i n ]
  | IDrop n -> par [ "drop"; i n ]
  | ICon (c, t) -> par [ "con"; qn c; i t ]
  | ITuple n -> par [ "tuple"; i n ]
  | IClosure (c, l) -> par [ "closure"; d_code c; locs l ]
  | IMkRec cs -> par [ "mkrec"; par (List.map (fun (c, l) -> par [ d_code c; locs l ]) (Array.to_list cs)) ]
  | ICall -> "call"
  | ITailCall -> "tailcall"
  | IRet -> "ret"
  | IPrim1 p -> par [ "prim1"; q p.pname ]
  | IPrim2 p -> par [ "prim2"; q p.pname ]
  | IArithO (k, p, a, b) -> par [ "arith"; i k; q p.pname; d_opd a; d_opd b ]
  | IJmpCmpO (k, p, a, b, t) -> par [ "jmpcmp"; i k; q p.pname; d_opd a; d_opd b; i t ]
  | IPap c -> par [ "pap"; d_code c ]
  | IEnterDirect (c, n, m) -> par [ "enter"; d_code c; i n; i m ]
  | ICallN (n, o) -> par [ "calln"; i n; d_opd o ]
  | ITailCallN (n, o) -> par [ "tailcalln"; i n; d_opd o ]
  | ICallO o -> par [ "callo"; d_opd o ]
  | ITailCallO o -> par [ "tailcallo"; d_opd o ]
  | IJmp t -> par [ "jmp"; i t ]
  | IJmpNot t -> par [ "jmpnot"; i t ]
  | IRecord fs -> par [ "record"; par (List.map qn (Array.to_list fs)) ]
  | IField n -> par [ "field"; i n ]
  | ISetField n -> par [ "setfield"; i n ]
  | IWithCopy -> "withcopy"
  | IWithSet n -> par [ "withset"; i n ]
  | IMatch _ -> "match"
  | ISwitch (t, d) -> par [ "switch"; par (List.map i (Array.to_list t)); i d ]
  | IReserve n -> par [ "reserve"; i n ]
  | IStoreSlot n -> par [ "storeslot"; i n ]
  | IDup -> "dup"
  | IPTag (a, b) -> par [ "ptag"; i a; i b ]
  | IPArgStore n -> par [ "pargstore"; i n ]
  | IPNthStore (a, b) -> par [ "pnthstore"; i a; i b ]
  | IPFieldStore (a, b) -> par [ "pfieldstore"; i a; i b ]
  | IPArg -> "parg"
  | IPNth n -> par [ "pnth"; i n ]
  | IPField n -> par [ "pfield"; i n ]
  | IPInt (n, t) -> par [ "pint"; i n; i t ]
  | IPStr (s, t) -> par [ "pstr"; q s; i t ]
  | IPChar (n, t) -> par [ "pchar"; i n; i t ]
  | IPCharRange (a, b, t) -> par [ "pcharrange"; i a; i b; i t ]
  | IPBool (b, t) -> par [ "pbool"; string_of_bool b; i t ]
  | IFail m -> par [ "fail"; q m ]
  | ITry t -> par [ "try"; i t ]
  | IPopTry -> "poptry"
  | IReraise -> "reraise"

let d_item = function
  | KIExpr e -> par [ "expr"; d_code (Bytecode.compile_toplevel e) ]
  | KILet (e, p, n, binds) ->
    par
      [ "let"; d_code (Bytecode.compile_toplevel e); Dump_desugar.d_pat p; i n;
        par (List.map (fun (x, s) -> par [ qn x; i s ]) binds) ]
  | KILetRec binds ->
    par
      [ "letrec";
        par (List.map (fun (x, s, e) -> par [ qn x; i s; d_code (Bytecode.compile_toplevel e) ]) binds) ]
  | KIType n -> par [ "type"; q n ]
  | KIException n -> par [ "exception"; q n ]

let run (src : string) : string =
  let ts = Types.create () in
  List.iter
    (fun (n, sg, ar, f) ->
      Types.add_builtin ts n sg;
      Desugar.add_prim { Kernel.pname = n; arity = ar; fn = f })
    Eval.prim_defs;
  Modules.register_prim_modules (List.map (fun (n, _, _, _) -> n) Eval.prim_defs);
  let b = Buffer.create 4096 in
  List.iter
    (fun it ->
      ignore (Types.check_item ts it);
      Buffer.add_string b (d_item (Desugar.desugar_item it) ^ "\n"))
    (Modules.elab_program (Parser.parse_program Prelude_src.source));
  Buffer.add_string b ";target\n";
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
