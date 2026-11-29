(* Yerel kod üretimi: bayt kodunu (prelude + hedef öğeler) tek dosyalık C programına çevirir.

   Her kod birimi (code) büyük bir C işlevinin içinde etiketlenmiş düz bir bloktur; yığın makinesinin
   komutları C deyimlerine açılır (yığın derinliği derleme zamanında bilindiği için yuvalar sabit ofsettir),
   atlamalar `goto`, çağrılar/kuyruk çağrıları/dönüşler açık çerçeve yığını üzerinde dağıtıcı döngüsüyle yapılır
   (derin özyineleme C yığınını kullanmaz). İstisna: statik olarak bilinen üst düzey işlevlere (global hücre, doğru arite)
   yapılan çağrılar doğrudan C çağrısıdır (derinlik sayacı ATAC_DD_MAX'a ulaşınca dağıtıcıya geri düşer); kendine bilinen
   kuyruk çağrıları döngü (`goto`) olur. Değer gösterimi, yerleşikler, GC: runtime_*.c. *)

open Syntax
open Kernel

let sprintf = Printf.sprintf
let bprintf = Printf.bprintf

(* pname -> C tanımlayıcısı (runtime_c.c'deki PRIMS listesiyle aynı) *)
let prim_ids =
  [ ("+", "add"); ("-", "sub"); ("*", "mul"); ("/", "div"); ("mod", "mod"); ("~-", "neg");
    ("+.", "fadd"); ("-.", "fsub"); ("*.", "fmul"); ("/.", "fdiv"); ("~-.", "fneg"); ("sqrt", "sqrt");
    ("++", "cat"); ("=", "eq"); ("<>", "ne"); ("<", "lt"); (">", "gt"); ("<=", "le"); (">=", "ge");
    ("compare", "compare"); ("not", "not"); ("print_string", "print_string"); ("print_endline", "print_endline");
    ("print_int", "print_int"); ("print_float", "print_float"); ("print_newline", "print_newline");
    ("string_of_int", "string_of_int"); ("string_of_float", "string_of_float");
    ("int_of_string", "int_of_string"); ("float_of_int", "float_of_int"); ("int_of_float", "int_of_float");
    ("Char.code", "char_code"); ("Char.chr", "char_chr"); ("Char.to_string", "char_to_string");
    ("print_char", "print_char"); ("String.get", "str_get"); ("String.make", "str_make");
    ("String.length", "str_length"); ("String.sub", "str_sub"); ("String.concat", "str_concat");
    ("float_of_string", "float_of_string"); ("read_file", "read_file"); ("Sys.args", "sys_args");
    ("String.to_list", "str_to_list"); ("String.of_list", "str_of_list"); ("ref", "ref"); ("!", "deref");
    (":=", "assign"); ("raise", "raise"); ("failwith", "failwith"); ("exit", "exit");
    ("write_file", "write_file"); ("Obj.magic", "obj_magic"); ("Sys.command", "sys_command"); ("floor", "floor"); ("ceil", "ceil"); ("sin", "sin"); ("cos", "cos"); ("tan", "tan"); ("atan", "atan"); ("atan2", "atan2"); ("exp", "exp"); ("log", "log"); ("**", "pow"); ("land", "land"); ("lor", "lor"); ("lxor", "lxor"); ("lsl", "lsl"); ("lsr", "lsr"); ("asr", "asr"); ("input_line_raw", "input_line"); ("Array.make", "arr_make"); ("Array.length", "arr_length"); ("Array.get", "arr_get"); ("Array.set", "arr_set"); ("Hashtbl.hash", "hash"); ("Printf.format_int", "fmt_int"); ("Printf.format_float", "fmt_float"); ("String.byte_length", "str_byte_length"); ("prerr_string", "prerr_string"); ("Sys.time", "sys_time"); ("Sys.getenv_list", "sys_getenv_list"); ("Tty.isatty", "tty_isatty"); ("Tty.raw", "tty_raw"); ("Tty.read_byte", "tty_read_byte"); ("Tty.byte_ready", "tty_byte_ready"); ("Tty.width", "tty_width"); ("Sys.time_of_day", "sys_time_of_day"); ("Effect.run_raw", "effect_run_raw"); ("Effect.perform_raw", "effect_perform_raw"); ("Effect.continue_raw", "effect_continue_raw");
    ("Domain.native", "domain_native"); ("Domain.spawn_raw", "domain_spawn_raw"); ("Domain.poll_raw", "domain_poll_raw"); ("Domain.take_raw", "domain_take_raw"); ("Domain.relax_raw", "domain_relax_raw"); ("Domain.dls_get", "domain_dls_get"); ("Domain.dls_set", "domain_dls_set"); ("Atomic.load_raw", "atomic_load_raw"); ("Atomic.store_raw", "atomic_store_raw"); ("Atomic.cas_raw", "atomic_cas_raw") ]

let prim_id (p : prim) =
  match List.assoc_opt p.pname prim_ids with
  | Some i -> i
  | None -> failwith ("emit-c: bilinmeyen yerleşik: " ^ p.pname)

(* çok alanlı mod bayrağı (ayrıntı: iter_g'nin üstündeki not) *)
let mt = ref false

(* ---------------------------------------------------------------- tablolar *)

let ci_tbl : (string * int, int) Hashtbl.t = Hashtbl.create 64
let ci_list : (string * int) list ref = ref []
let ci_n = ref 0

let ci_of (nm : string) (tag : int) : int =
  let nm = Eval.base_name nm in
  match Hashtbl.find_opt ci_tbl (nm, tag) with
  | Some i -> i
  | None ->
    let i = !ci_n in
    incr ci_n;
    Hashtbl.add ci_tbl (nm, tag) i;
    ci_list := (nm, tag) :: !ci_list;
    i

let ri_tbl : (string list, int) Hashtbl.t = Hashtbl.create 16
let ri_list : string list list ref = ref []
let ri_n = ref 0

let ri_of (names : sym array) : int =
  let l = List.map (fun s -> Eval.base_name (name s)) (Array.to_list names) in
  match Hashtbl.find_opt ri_tbl l with
  | Some i -> i
  | None ->
    let i = !ri_n in
    incr ri_n;
    Hashtbl.add ri_tbl l i;
    ri_list := l :: !ri_list;
    i

let c_escape s =
  let b = Buffer.create (String.length s + 8) in
  String.iter
    (fun ch ->
      let c = Char.code ch in
      if c >= 32 && c < 127 && ch <> '"' && ch <> '\\' && ch <> '?' then Buffer.add_char b ch
      else bprintf b "\\%03o" c)
    s;
  Buffer.contents b

let u64 (n : int64) = sprintf "0x%LxULL" n
let tag_int n = u64 (Int64.logor (Int64.shift_left (Int64.of_int n) 1) 1L)

let consts = Buffer.create 4096
let nconst = ref 0
let str_tbl : (string, string) Hashtbl.t = Hashtbl.create 64

let fresh pre =
  incr nconst;
  sprintf "%s_%d" pre !nconst

let str_const s =
  match Hashtbl.find_opt str_tbl s with
  | Some e -> e
  | None ->
    let nm = fresh "str" in
    bprintf consts
      "static struct { uint64_t h; uint64_t len; char s[%d]; } %s = { MKH(K_STR | H_STATIC, 0, 0), %d, \"%s\" };\n"
      (String.length s + 1) nm (String.length s) (c_escape s);
    let e = sprintf "((Val)&%s)" nm in
    Hashtbl.add str_tbl s e;
    e

let static_obj pre kind aux (words : string list) =
  let nm = fresh pre in
  let n = List.length words in
  bprintf consts "static struct { uint64_t h; Val w[%d]; } %s = { MKH(%s | H_STATIC, %d, %d), { %s } };\n" n nm kind
    aux n (String.concat ", " words);
  sprintf "((Val)&%s)" nm

let rec const_val (v : value) : string =
  match v with
  | VInt n -> tag_int n
  | VBool b -> if b then "V_TRUE" else "V_FALSE"
  | VUnit -> "V_UNIT"
  | VChar c -> sprintf "CHAR(%d)" c
  | VStr s -> str_const s
  | VFloat f -> static_obj "flt" "K_FLOAT" 0 [ u64 (Int64.bits_of_float f) ]
  | VTuple vs -> static_obj "tup" "K_TUPLE" 0 (List.map const_val (Array.to_list vs))
  | VCon (c, t, None) -> sprintf "NULLCON(%d)" (ci_of (name c) t)
  | VCon (c, t, Some a) ->
    let e = const_val a in
    let ci = ci_of (name c) t in
    static_obj "con" "K_CON" t [ sprintf "INT(%d)" ci; e ]
  | VConFn (c, t) ->
    let ci = ci_of (name c) t in
    static_obj "cfn" "K_CONFN" t [ sprintf "INT(%d)" ci ]
  | VPrim (p, []) -> static_obj "prm" "K_PRIM" 0 [ sprintf "INT(PID_%s)" (prim_id p) ]
  | _ -> failwith "emit-c: sabit olarak gösterilemeyen değer"

(* ---------------------------------------------------------------- kod birimleri *)

type cinfo = { cid : int; code : code; d0 : int; tg : int (* üst düzey kodsa tanımladığı global (yoksa -1) *) }

let code_buckets : (string * int, cinfo list) Hashtbl.t = Hashtbl.create 256
let code_all : cinfo list ref = ref []
let ncodes = ref 0
let pending : cinfo Queue.t = Queue.create ()

let reg ?(top = false) ?(tg = -1) (c : code) : int =
  let key = (c.cname, Array.length c.instrs) in
  let bucket = try Hashtbl.find code_buckets key with Not_found -> [] in
  match List.find_opt (fun ci -> ci.code == c) bucket with
  | Some ci -> ci.cid
  | None ->
    let ci = { cid = !ncodes; code = c; d0 = (if top then 0 else c.nparams); tg } in
    incr ncodes;
    Hashtbl.replace code_buckets key (ci :: bucket);
    code_all := ci :: !code_all;
    Queue.add ci pending;
    ci.cid

let apply_stubs : (int, int) Hashtbl.t = Hashtbl.create 4

(* Statik olarak bilinen üst düzey işlevler: global -> (kod kimliği, parametre sayısı). Üst düzey kod birimi
   yayımlanırken (içindeki IClosure görülünce) doldurulur; iç kodlar hepsinden sonra yayımlandığından çağrı
   noktalarında hazırdır. *)
let known : (int, int * int) Hashtbl.t = Hashtbl.create 64

(* global g, k argümanla çağrılan bilinen bir işlev mi? -> kod kimliği *)
let known_fn o k =
  match o with
  | OGlobal g -> (match Hashtbl.find_opt known g with Some (x, np) when np = k -> Some x | _ -> None)
  | _ -> None

let is_call = function
  | ICall | ITailCall | ICallN _ | ITailCallN _ | ICallO _ | ITailCallO _ | IEnterDirect _ -> true
  | _ -> false

let allocs = function
  | ICon _ | ITuple _ | IMkRec _ | IPap _ | IRecord _ | IWithCopy | IPrim1 _ | IPrim2 _ -> true
  | IClosure (_, caps) -> Array.length caps > 0
  | _ -> false

let int_const = function OConst (VInt _) -> true | _ -> false

(* n argümanlı yavaş uygulama kalıbı: yuvalar [f; a1..an], sırayla ICall *)
let apply_stub n : int =
  match Hashtbl.find_opt apply_stubs n with
  | Some i -> i
  | None ->
    let ins = ref [ ILocal 0; ILocal 1; ICall ] in
    for k = 2 to n do
      ins := !ins @ [ ILocal k; ICall ]
    done;
    let c =
      { instrs = Array.of_list (!ins @ [ IRet ]); maxstack = n + 6; cname = "apply" ^ string_of_int n;
        nparams = n + 1; wrap = None }
    in
    let i = reg c in
    Hashtbl.replace apply_stubs n i;
    i

let body = Buffer.create (1 lsl 20)
let ret_n = ref 0

let loc_expr = function
  | LSlot k -> sprintf "S(%d)" k
  | LCap k -> sprintf "ENV(%d)" k
  | LDead -> "V_UNIT"

let int_lit n = tag_int n

(* bilinen işleve doğrudan C çağrısı (derinlik sayacı sınırı aşılınca dağıtıcıya geri düşer) *)
let direct_call_text ci fb lean d k x ent =
  let pr fmt = bprintf fb fmt in
  pr "  if (LIKELY(dd < ATAC_DD_MAX)) {\n";
  pr "    uint64_t t; Frame *f0 = fsp;\n";
  if lean then pr "    PUSH_DFRAME(V_UNIT); self = V_UNIT;\n" else pr "    PUSH_DFRAME(self);\n";
  pr "    t = c%d(0, fp + %d, fsp, V_UNIT, dd + 1);\n" x (d - k);
  pr "    if (UNLIKELY(t != RT(DIRECT_CID, 0))) { t = drive(t, dd + 1); if (t != RT(DIRECT_CID, 0)) return t; }\n";
  if lean then pr "    fsp = f0;\n" else pr "    fsp = f0; self = f0->self;\n";
  pr "  }\n";
  if x = ci.cid then pr "  else { PUSH_FRAME(%d, %d); fp += %d; self = V_UNIT; goto E; }\n" ci.cid ent (d - k)
  else pr "  else { PUSH_FRAME(%d, %d); fp += %d; self = V_UNIT; RETURN_TO(%d); }\n" ci.cid ent (d - k) x;
  pr "R%d:;\n" ent

(* kod öz değerini (self: kapanış ortamı) okuyor mu? Okumayan ("yalın") kodlarda doğrudan çağrı self'i kaydetmez/yeniden yüklemez *)
let opd_cap = function OCap _ -> true | _ -> false
let loc_cap = function LCap _ -> true | _ -> false

let uses_self_instr = function
  | ICap _ | IPap _ | IEnterDirect _ -> true
  | IClosure (_, caps) -> Array.exists loc_cap caps
  | IMkRec arr -> Array.exists (fun (_, caps) -> Array.exists loc_cap caps) arr
  | IArithO (_, _, a, b) | IJmpCmpO (_, _, a, b, _) -> opd_cap a || opd_cap b
  | ICallN (_, o) | ITailCallN (_, o) | ICallO o | ITailCallO o -> opd_cap o
  | _ -> false

let emit_code (ci : cinfo) =
  let c = ci.code in
  let n = Array.length c.instrs in
  let depth = Array.make (n + 2) (-1) in
  let is_target = Array.make (n + 2) false in
  let set_depth pc d =
    if depth.(pc) = -1 then depth.(pc) <- d
    else if depth.(pc) <> d then
      failwith (sprintf "emit-c: yığın derinliği uyuşmazlığı (kod %s #%d, pc %d: %d <> %d)" c.cname ci.cid pc depth.(pc) d)
  in
  let target pc t d =
    if t <= pc then failwith "emit-c: geri atlama desteklenmiyor";
    is_target.(t) <- true;
    set_depth t d
  in
  let lbl t = sprintf "C%d_%d" ci.cid t in
  let fb = Buffer.create 4096 in
  let pr fmt = bprintf fb fmt in
  let ents : (int * string) list ref = ref [] in
  let nent = ref 0 in
  let new_ent label = incr nent; ents := (!nent, label) :: !ents; !nent in
  (match c.wrap with Some w -> ignore (reg w) | None -> ());
  (* GC yoklaması yalnızca çağrı içeren (döngü/özyineleme olabilen) kodlarda; her döngü/özyineleme çevrimi bir çağrı
     komutundan geçtiği için yaprak kodlarda yoklama gereksizdir. Kendine bilinen kuyruk çağrısı (döngü) ayırma ya da başka
     çağrı yapmıyorsa geri kenarda yoklanmaz (B), yoksa yalnızca yoklama yinelenir (P); yığın denetimi giriştedir (E). *)
  let leaf = not (Array.exists is_call c.instrs) in
  let self_tail = function
    | ITailCallN (k, o) -> known_fn o k = Some ci.cid
    | ITailCallO o -> known_fn o 1 = Some ci.cid
    | _ -> false
  in
  let lean = not (Array.exists uses_self_instr c.instrs) in
  let quiet = Array.for_all (fun i -> (not (allocs i)) && ((not (is_call i)) || self_tail i)) c.instrs in
  pr "E: /* %s */\n" c.cname;
  pr "  if (UNLIKELY(fp + %d > STK_END)) goto L_stackovf;\n" (c.maxstack + 16);
  if not leaf then begin
    pr "P:;\n";
    pr "  if (UNLIKELY(gc_flag)) { g_fp = fp; g_fsp = fsp; g_self = self; gc_collect(fp + %d, fsp); self = g_self; if (UNLIKELY(g_intr)) { g_intr = 0; rt_fail(\"Failure: \\001break\"); goto L_raise; } }\n" ci.d0;
    pr "B:;\n"
  end;
  depth.(0) <- ci.d0;
  let next = ref ci.d0 in
  ignore next;
  for pc = 0 to n - 1 do
    let d = depth.(pc) in
    if d >= 0 then begin
      if is_target.(pc) then pr "%s:;\n" (lbl pc);
      let fall d' = if d' >= 0 then set_depth (pc + 1) d' in
      match c.instrs.(pc) with
      | IConst v -> pr "  S(%d) = %s;\n" d (const_val v); fall (d + 1)
      | ILocal k -> pr "  S(%d) = S(%d);\n" d k; fall (d + 1)
      | ICap k -> pr "  S(%d) = ENV(%d);\n" d k; fall (d + 1)
      | IGlobal g -> pr "  S(%d) = G[%d];\n" d g; fall (d + 1)
      | IPop -> fall (d - 1)
      | ISlide k -> pr "  S(%d) = S(%d);\n" (d - 1 - k) (d - 1); fall (d - k)
      | IDrop k -> fall (d - k)
      | ICon (cn, t) ->
        pr "  S(%d) = mk_con(%d, S(%d));\n" (d - 1) (ci_of (name cn) t) (d - 1);
        fall d
      | ITuple k ->
        pr "  S(%d) = mk_tuple(%d, &S(%d));\n" (d - k) k (d - k);
        fall (d - k + 1)
      | IClosure (cd, caps) ->
        let id = reg cd in
        if ci.tg >= 0 && Array.length caps = 0 then Hashtbl.replace known ci.tg (id, cd.nparams);
        if Array.length caps = 0 then
          pr "  S(%d) = %s;\n" d (static_obj "clo" "K_CLOS" 0 [ sprintf "INT(%d)" id ])
        else begin
          pr "  { Obj *o = mk_clos_raw(%d, %d);" id (Array.length caps);
          Array.iteri (fun j l -> pr " o->w[%d] = %s;" (j + 1) (loc_expr l)) caps;
          pr " S(%d) = (Val)o; }\n" d
        end;
        fall (d + 1)
      | IMkRec arr ->
        let m = Array.length arr in
        pr "  {";
        Array.iteri
          (fun i (cd, caps) ->
            pr " Obj *o%d = mk_clos_raw(%d, %d); S(%d) = (Val)o%d;" i (reg cd) (Array.length caps) (d + i) i)
          arr;
        Array.iteri
          (fun i (_, caps) -> Array.iteri (fun j l -> pr " o%d->w[%d] = %s;" i (j + 1) (loc_expr l)) caps)
          arr;
        pr " }\n";
        fall (d + m)
      | ICall ->
        let ent = new_ent "" in
        let r = sprintf "R%d" ent in
        ents := (ent, r) :: List.tl !ents;
        pr "  { Val f = S(%d), a = S(%d);\n" (d - 2) (d - 1);
        pr "    if (LIKELY(IS_CLOS(f))) { int cid = CLOS_CID(f);\n";
        pr "      if (LIKELY(CODEINFO[cid].np == 1)) { PUSH_FRAME(%d, %d); fp += %d; fp[0] = a; self = f; GOTO_CODE(cid, %d); }\n" ci.cid ent (d - 2) ci.cid;
        pr "      S(%d) = pap_of(f, a); }\n" (d - 2);
        pr "    else { Val r = apply_other(f, a); if (UNLIKELY(!(r & ~V_EFF))) { if (!r) goto L_raise; PUSH_FRAME(%d, %d); fp += %d; g_fp = fp; g_fsp = fsp; g_self = self; return eff_go(); } S(%d) = r; } }\n" ci.cid ent (d - 2) (d - 2);
        pr "%s:;\n" r;
        fall (d - 1)
      | ITailCall ->
        pr "  { Val f = S(%d), a = S(%d);\n" (d - 2) (d - 1);
        pr "    if (LIKELY(IS_CLOS(f))) { int cid = CLOS_CID(f);\n";
        pr "      if (LIKELY(CODEINFO[cid].np == 1)) { S(0) = a; self = f; GOTO_CODE(cid, %d); }\n" ci.cid;
        pr "      S(%d) = pap_of(f, a); }\n" (d - 2);
        pr "    else { Val r = apply_other(f, a); if (UNLIKELY(!(r & ~V_EFF))) { if (!r) goto L_raise; g_fp = fp; g_fsp = fsp; g_self = self; return eff_go(); } S(%d) = r; } }\n" (d - 2);
        fall (d - 1)
      | IRet ->
        pr "  { Val v = S(%d); uint64_t r; fp[0] = v; fsp--; r = fsp->ret;\n" (d - 1);
        pr "    if (r != RT(DIRECT_CID, 0)) { g_fp = fsp->fp; g_self = fsp->self; g_fsp = fsp; }\n";
        pr "    return r; }\n"
      | IPrim1 p when p.pname = "Effect.perform_raw" ->
        let ent = new_ent "" in
        let r = sprintf "R%d" ent in
        ents := (ent, r) :: List.tl !ents;
        pr "  { g_eff_kind = 2; g_eff_a[0] = S(%d); PUSH_FRAME(%d, %d); fp += %d; g_fp = fp; g_fsp = fsp; g_self = self; return eff_go(); }\n" (d - 1) ci.cid ent (d - 1);
        pr "%s:;\n" r;
        fall d
      | IPrim1 p ->
        pr "  { Val r = p_%s(&S(%d)); if (UNLIKELY(!r)) goto L_raise; S(%d) = r; }\n" (prim_id p) (d - 1) (d - 1);
        fall d
      | IPrim2 p ->
        pr "  { Val r = p_%s(&S(%d)); if (UNLIKELY(!r)) goto L_raise; S(%d) = r; }\n" (prim_id p) (d - 2) (d - 2);
        fall (d - 1)
      | IArithO (op, p, oa, ob) ->
        let dd = ref d in
        let rd o =
          match o with
          | OStk -> decr dd; sprintf "S(%d)" !dd
          | OLoc k -> sprintf "S(%d)" k
          | OCap k -> sprintf "ENV(%d)" k
          | OConst v -> const_val v
          | OGlobal g -> sprintf "G[%d]" g
        in
        let eb = rd ob in
        let ea = rd oa in
        pr "  { Val a = %s, b = %s, r;\n" ea eb;
        (match op with
         | 0 -> pr "    r = a + b - 1;\n"
         | 1 -> pr "    r = a - b + 1;\n"
         | 2 -> pr "    r = (a - 1) * (Val)TO_INT(b) + 1;\n"
         | _ ->
           let cop = match op with 3 -> "<" | 4 -> "<=" | 5 -> ">" | 6 -> ">=" | 7 -> "==" | _ -> "!=" in
           if int_const oa || int_const ob then pr "    r = BOOL((int64_t)a %s (int64_t)b);\n" cop
           else begin
             pr "    if (LIKELY(a & b & 1)) r = BOOL((int64_t)a %s (int64_t)b);\n" cop;
             pr "    else { Val t[2] = { a, b }; r = p_%s(t); if (UNLIKELY(!r)) goto L_raise; }\n" (prim_id p)
           end);
        pr "    S(%d) = r; }\n" !dd;
        fall (!dd + 1)
      | IJmpCmpO (op, p, oa, ob, t) ->
        let dd = ref d in
        let rd o =
          match o with
          | OStk -> decr dd; sprintf "S(%d)" !dd
          | OLoc k -> sprintf "S(%d)" k
          | OCap k -> sprintf "ENV(%d)" k
          | OConst v -> const_val v
          | OGlobal g -> sprintf "G[%d]" g
        in
        let eb = rd ob in
        let ea = rd oa in
        let cop = match op with 3 -> "<" | 4 -> "<=" | 5 -> ">" | 6 -> ">=" | 7 -> "==" | _ -> "!=" in
        target pc t !dd;
        pr "  { Val a = %s, b = %s;\n" ea eb;
        if int_const oa || int_const ob then pr "    if (!((int64_t)a %s (int64_t)b)) goto %s; }\n" cop (lbl t)
        else begin
          pr "    if (LIKELY(a & b & 1)) { if (!((int64_t)a %s (int64_t)b)) goto %s; }\n" cop (lbl t);
          pr "    else { Val t2[2] = { a, b }; Val r = p_%s(t2); if (UNLIKELY(!r)) goto L_raise; if (r != V_TRUE) goto %s; } }\n"
            (prim_id p) (lbl t)
        end;
        fall !dd
      | IPap cd ->
        let id = reg cd in
        pr "  { size_t n = HSIZE(OBJ(self)->h) - 1; Obj *o = mk_clos_raw(%d, n + 1);\n" id;
        pr "    for (size_t i = 0; i < n; i++) o->w[1 + i] = OBJ(self)->w[1 + i];\n";
        pr "    o->w[1 + n] = S(0); S(%d) = (Val)o; }\n" d;
        fall (d + 1)
      | IEnterDirect (dc, k, m) ->
        let id = reg dc in
        pr "  { Val x = S(0);";
        for i = 0 to k - 2 do
          pr " S(%d) = ENV(%d);" i (m + i)
        done;
        pr " S(%d) = x; }\n" (k - 1);
        pr "  RETURN_TO(%d);\n" id
      | ICallN (k, o) when known_fn o k <> None ->
        let x = match known_fn o k with Some x -> x | None -> assert false in
        let ent = new_ent "" in
        let r = sprintf "R%d" ent in
        ents := (ent, r) :: List.tl !ents;
        direct_call_text ci fb lean d k x ent;
        fall (d - k + 1)
      | ITailCallN (k, o) when known_fn o k <> None ->
        let x = match known_fn o k with Some x -> x | None -> assert false in
        for i = 0 to k - 1 do
          if d - k + i <> i then pr "  S(%d) = S(%d);\n" i (d - k + i)
        done;
        if x = ci.cid then pr "  goto %s;\n" (if quiet && not !mt then "B" else "P")
        else pr "  self = V_UNIT; RETURN_TO(%d);\n" x
      | ICallO o when known_fn o 1 <> None ->
        let x = match known_fn o 1 with Some x -> x | None -> assert false in
        let ent = new_ent "" in
        let r = sprintf "R%d" ent in
        ents := (ent, r) :: List.tl !ents;
        direct_call_text ci fb lean d 1 x ent;
        fall d
      | ITailCallO o when known_fn o 1 <> None ->
        let x = match known_fn o 1 with Some x -> x | None -> assert false in
        if d - 1 <> 0 then pr "  S(0) = S(%d);\n" (d - 1);
        if x = ci.cid then pr "  goto %s;\n" (if quiet && not !mt then "B" else "P")
        else pr "  self = V_UNIT; RETURN_TO(%d);\n" x
      | ICallN (k, o) ->
        let ent = new_ent "" in
        let r = sprintf "R%d" ent in
        ents := (ent, r) :: List.tl !ents;
        let stub = apply_stub k in
        let fe = match o with
          | OLoc j -> sprintf "S(%d)" j | OCap j -> sprintf "ENV(%d)" j | OConst v -> const_val v
          | OGlobal g -> sprintf "G[%d]" g | OStk -> failwith "emit-c: ICallN OStk" in
        pr "  { Val f = %s;\n" fe;
        pr "    if (LIKELY(IS_CLOS(f) && CODEINFO[CLOS_CID(f)].np == %d)) { int cid = CLOS_CID(f); PUSH_FRAME(%d, %d); fp += %d; self = f; GOTO_CODE(cid, %d); }\n" k ci.cid ent (d - k) ci.cid;
        pr "    memmove(&S(%d), &S(%d), %d * sizeof(Val)); S(%d) = f; PUSH_FRAME(%d, %d); fp += %d; self = V_UNIT; RETURN_TO(%d); }\n"
          (d - k + 1) (d - k) k (d - k) ci.cid ent (d - k) stub;
        pr "%s:;\n" r;
        fall (d - k + 1)
      | ITailCallN (k, o) ->
        let stub = apply_stub k in
        let fe = match o with
          | OLoc j -> sprintf "S(%d)" j | OCap j -> sprintf "ENV(%d)" j | OConst v -> const_val v
          | OGlobal g -> sprintf "G[%d]" g | OStk -> failwith "emit-c: ITailCallN OStk" in
        pr "  { Val f = %s;\n" fe;
        pr "    if (LIKELY(IS_CLOS(f) && CODEINFO[CLOS_CID(f)].np == %d)) { int cid = CLOS_CID(f); memmove(&S(0), &S(%d), %d * sizeof(Val)); self = f; GOTO_CODE(cid, %d); }\n" k (d - k) k ci.cid;
        pr "    memmove(&S(1), &S(%d), %d * sizeof(Val)); S(0) = f; self = V_UNIT; RETURN_TO(%d); }\n" (d - k) k stub;
        (* sonraki IRet ulaşılamaz; derinlik bilinmiyor *)
        ()
      | ICallO o ->
        let ent = new_ent "" in
        let r = sprintf "R%d" ent in
        ents := (ent, r) :: List.tl !ents;
        let fe = match o with
          | OLoc j -> sprintf "S(%d)" j | OCap j -> sprintf "ENV(%d)" j | OConst v -> const_val v
          | OGlobal g -> sprintf "G[%d]" g | OStk -> failwith "emit-c: ICallO OStk" in
        pr "  { Val f = %s, a = S(%d);\n" fe (d - 1);
        pr "    if (LIKELY(IS_CLOS(f))) { int cid = CLOS_CID(f);\n";
        pr "      if (LIKELY(CODEINFO[cid].np == 1)) { PUSH_FRAME(%d, %d); fp += %d; self = f; GOTO_CODE(cid, %d); }\n" ci.cid ent (d - 1) ci.cid;
        pr "      S(%d) = pap_of(f, a); }\n" (d - 1);
        pr "    else { Val r = apply_other(f, a); if (UNLIKELY(!(r & ~V_EFF))) { if (!r) goto L_raise; PUSH_FRAME(%d, %d); fp += %d; g_fp = fp; g_fsp = fsp; g_self = self; return eff_go(); } S(%d) = r; } }\n" ci.cid ent (d - 1) (d - 1);
        pr "%s:;\n" r;
        fall d
      | ITailCallO o ->
        let fe = match o with
          | OLoc j -> sprintf "S(%d)" j | OCap j -> sprintf "ENV(%d)" j | OConst v -> const_val v
          | OGlobal g -> sprintf "G[%d]" g | OStk -> failwith "emit-c: ITailCallO OStk" in
        pr "  { Val f = %s, a = S(%d);\n" fe (d - 1);
        pr "    if (LIKELY(IS_CLOS(f))) { int cid = CLOS_CID(f);\n";
        pr "      if (LIKELY(CODEINFO[cid].np == 1)) { S(0) = a; self = f; GOTO_CODE(cid, %d); }\n" ci.cid;
        pr "      S(%d) = pap_of(f, a); }\n" (d - 1);
        pr "    else { Val r = apply_other(f, a); if (UNLIKELY(!(r & ~V_EFF))) { if (!r) goto L_raise; g_fp = fp; g_fsp = fsp; g_self = self; return eff_go(); } S(%d) = r; } }\n" (d - 1);
        fall d
      | IJmp t -> target pc t d; pr "  goto %s;\n" (lbl t)
      | IJmpNot t ->
        target pc t (d - 1);
        pr "  if (S(%d) != V_TRUE) goto %s;\n" (d - 1) (lbl t);
        fall (d - 1)
      | IRecord names ->
        let k = Array.length names in
        pr "  { Obj *o = alloc_words(%d); o->h = MKH(K_RECORD, 0, %d); o->w[0] = INT(%d);\n" (k + 2) (k + 1) (ri_of names);
        pr "    for (int i = 0; i < %d; i++) o->w[1 + i] = S(%d + i); S(%d) = (Val)o; }\n" k (d - k) (d - k);
        fall (d - k + 1)
      | IField i -> pr "  S(%d) = REC_F(S(%d), %d);\n" (d - 1) (d - 1) i; fall d
      | ISetField i ->
        pr "  REC_F(S(%d), %d) = S(%d); S(%d) = V_UNIT;\n" (d - 2) i (d - 1) (d - 2);
        fall (d - 1)
      | IWithCopy ->
        pr "  { Obj *s = OBJ(S(%d)); size_t nw = 1 + HSIZE(s->h); Obj *o = alloc_words(nw); memcpy(o, s, nw * sizeof(Val)); S(%d) = (Val)o; }\n"
          (d - 1) (d - 1);
        fall d
      | IWithSet i ->
        pr "  REC_F(S(%d), %d) = S(%d);\n" (d - 2) i (d - 1);
        fall (d - 1)
      | IMatch _ -> failwith "emit-c: IMatch desteklenmiyor"
      | ISwitch (tbl, def) ->
        Array.iter (fun t -> target pc t d) tbl;
        target pc def d;
        pr "  switch (CON_TAG(S(%d))) {" (d - 1);
        Array.iteri (fun tg t -> pr " case %d: goto %s;" tg (lbl t)) tbl;
        pr " default: goto %s; }\n" (lbl def)
      | IReserve k ->
        for i = 0 to k - 1 do
          pr "  S(%d) = V_UNIT;\n" (d + i)
        done;
        fall (d + k)
      | IStoreSlot k -> pr "  S(%d) = S(%d);\n" k (d - 1); fall (d - 1)
      | IDup -> pr "  S(%d) = S(%d);\n" d (d - 1); fall (d + 1)
      | IPTag (tag, t) ->
        target pc t d;
        pr "  if (CON_TAG(S(%d)) != %d) goto %s;\n" (d - 1) tag (lbl t);
        fall d
      | IPArgStore k -> pr "  S(%d) = CON_ARG(S(%d));\n" k (d - 1); fall (d - 1)
      | IPNthStore (i, k) -> pr "  S(%d) = TUP(S(%d), %d);\n" k (d - 1) i; fall d
      | IPFieldStore (i, k) -> pr "  S(%d) = REC_F(S(%d), %d);\n" k (d - 1) i; fall d
      | IPArg -> pr "  S(%d) = CON_ARG(S(%d));\n" (d - 1) (d - 1); fall d
      | IPNth i -> pr "  S(%d) = TUP(S(%d), %d);\n" d (d - 1) i; fall (d + 1)
      | IPField i -> pr "  S(%d) = REC_F(S(%d), %d);\n" d (d - 1) i; fall (d + 1)
      | IPInt (k, t) ->
        target pc t d;
        pr "  if (S(%d) != %s) goto %s;\n" (d - 1) (int_lit k) (lbl t);
        fall d
      | IPStr (s, t) ->
        target pc t d;
        pr "  if (!str_eq(S(%d), %s)) goto %s;\n" (d - 1) (str_const s) (lbl t);
        fall d
      | IPChar (x, t) ->
        target pc t d;
        pr "  if (S(%d) != CHAR(%d)) goto %s;\n" (d - 1) x (lbl t);
        fall d
      | IPCharRange (x, y, t) ->
        target pc t d;
        pr "  { Val v = S(%d); if (!IS_CHAR(v) || CHAR_CP(v) < %d || CHAR_CP(v) > %d) goto %s; }\n" (d - 1) x y (lbl t);
        fall d
      | IPBool (b, t) ->
        target pc t d;
        pr "  if (S(%d) != %s) goto %s;\n" (d - 1) (if b then "V_TRUE" else "V_FALSE") (lbl t);
        fall d
      | IFail m ->
        pr "  rt_fail(\"%s\"); goto L_raise;\n" (c_escape m)
      | ITry h ->
        target pc h (d + 2);
        let ent = new_ent (lbl h) in
        pr "  push_handler(fsp, fp + %d, fp, self, RT(%d, %d), dd);\n" d ci.cid ent;
        fall d
      | IPopTry -> pr "  hs_n--;\n"; fall d
      | IReraise ->
        pr "  set_reraise(S(%d), S(%d)); goto L_raise;\n" (d - 2) (d - 1)
    end
  done;
  pr "L_raise:\n  g_fp = fp; g_fsp = fsp; g_self = self;\n  return do_raise();\n";
  pr "L_stackovf:\n  stack_overflow();\n  return 0;\n";
  bprintf body "static uint64_t c%d(uint32_t entry, Val *fp, Frame *fsp, Val self, int dd) {\n  switch (entry) {\n" ci.cid;
  List.iter (fun (e, l) -> bprintf body "  case %d: goto %s;\n" e l) (List.rev !ents);
  bprintf body "  default: break;\n  }\n";
  Buffer.add_buffer body fb;
  bprintf body "}\n\n"

(* ---------------------------------------------------------------- desenler (üst düzey let) *)

let pat_fns = Buffer.create 1024
let npat = ref 0

let rec gen_pat (p : kpat) (v : string) : string =
  match p with
  | KPWild | KPUnit -> "1"
  | KPVar k -> sprintf "(slots[%d] = %s, 1)" k v
  | KPInt n -> sprintf "(%s == %s)" v (int_lit n)
  | KPStr s -> sprintf "str_eq(%s, %s)" v (str_const s)
  | KPChar x -> sprintf "(%s == CHAR(%d))" v x
  | KPCharRange (x, y) -> sprintf "(IS_CHAR(%s) && CHAR_CP(%s) >= %d && CHAR_CP(%s) <= %d)" v v x v y
  | KPBool b -> sprintf "(%s == %s)" v (if b then "V_TRUE" else "V_FALSE")
  | KPTuple ps ->
    "(" ^ String.concat " && " (List.mapi (fun i sp -> gen_pat sp (sprintf "TUP(%s, %d)" v i)) ps @ [ "1" ]) ^ ")"
  | KPCon (_, tag, None) -> sprintf "(CON_TAG(%s) == %d)" v tag
  | KPCon (_, tag, Some sp) -> sprintf "(CON_TAG(%s) == %d && %s)" v tag (gen_pat sp (sprintf "CON_ARG(%s)" v))
  | KPRecord fs ->
    "(" ^ String.concat " && " (List.map (fun (i, sp) -> gen_pat sp (sprintf "REC_F(%s, %d)" v i)) fs @ [ "1" ]) ^ ")"
  | KPAs (sp, k) -> sprintf "((slots[%d] = %s, 1) && %s)" k v (gen_pat sp v)
  | KPOr (l, r) -> sprintf "(%s || %s)" (gen_pat l v) (gen_pat r v)

let pat_fn (p : kpat) : string =
  incr npat;
  let nm = sprintf "pat_%d" !npat in
  bprintf pat_fns "static int %s(Val v, Val *slots) { return %s; }\n" nm (gen_pat p "v");
  nm

(* ---------------------------------------------------------------- boru hattı *)

let report_text src (pos : pos) kind msg =
  let b = Buffer.create 128 in
  bprintf b "%s (satır %d, sütun %d): %s\n" kind pos.line pos.col msg;
  (match List.nth_opt (String.split_on_char '\n' src) (pos.line - 1) with
   | Some line -> bprintf b "  %s\n  %s^\n" line (String.make (max 0 (pos.col - 1)) ' ')
   | None -> ());
  Buffer.contents b

let collect (src : string) : kitem list * kitem list * string option =
  let ts = Types.create () in
  List.iter
    (fun (n, sg, ar, f) ->
      Types.add_builtin ts n sg;
      Desugar.add_prim { Kernel.pname = n; arity = ar; fn = f })
    Eval.prim_defs;
  Modules.register_prim_modules (List.map (fun (n, _, _, _) -> n) Eval.prim_defs);
  List.iter
    (fun (n, _, ar, _) ->
      match List.assoc_opt n prim_ids with
      | Some _ -> ignore ar
      | None -> failwith ("emit-c: yerleşik eşlemesi yok: " ^ n))
    Eval.prim_defs;
  let items = ref [] in
  List.iter
    (fun it ->
      ignore (Types.check_item ts it);
      items := Desugar.desugar_item it :: !items)
    (Modules.elab_program (Parser.parse_program Prelude_src.source));
  let prelude = List.rev !items in
  items := [];
  let err = ref None in
  (match Parser.parse_program src with
   | exception Syntax_error (m, p) -> err := Some (report_text src p "Sözdizimi hatası" m)
   | pitems -> (
     match Modules.elab_program pitems with
     | exception Compile_error (m, p) -> err := Some (report_text src p "Modül hatası" m)
     | pitems -> (
       try
         List.iter
           (fun item ->
             (match Types.check_item ts item with
              | exception Type_error (m, p) ->
                err := Some (report_text src p "Tip hatası" m);
                raise Exit
              | _ -> ());
             match Desugar.desugar_item item with
             | exception Compile_error (m, p) ->
               err := Some (report_text src p "Derleme hatası" m);
               raise Exit
             | k -> items := k :: !items)
           pitems
       with Exit -> ())));
  (prelude, List.rev !items, !err)

(* ---- ölü prelude öğelerinin ayıklanması (derleme süresini kısaltır) ---- *)
(* Çok alanlı mod: program (budanmış) Domain.spawn_raw yerleşiğini çağırıyorsa üretilen C'ye #define ATAC_MT yazılır ve
   (kod üretiminden önce) bu bayrak kurulur: iç içe döngü geri kenarlarında da GC yoklaması yapılır. *)
let note_prim (p : prim) = if p.pname = "Domain.spawn_raw" then mt := true

let rec iter_g (f : int -> unit) (e : kexpr) : unit =
  let go = iter_g f in
  let arm (a : karm) = (match a.kguard with Some g -> go g | None -> ()); go a.kbody in
  match e with
  | KGlobal g -> f g
  | KConst _ | KLocal _ | KCon0 _ | KConFn _ -> ()
  | KPrim1 (p, a) -> note_prim p; go a
  | KPrim2 (p, a, b) -> note_prim p; go a; go b
  | KConApp (_, _, a) | KFun a | KField (a, _) -> go a
  | KTuple es | KRecord (_, es) -> Array.iter go es
  | KApp (a, b) | KLet (a, b) | KSeq (a, b) | KSetField (a, _, b) -> go a; go b
  | KLetRec (rs, b) -> List.iter go rs; go b
  | KIf (c, t, e) -> go c; go t; go e
  | KMatch (s, arms, _) -> go s; List.iter arm arms
  | KWith (r, fs) -> go r; List.iter (fun (_, x) -> go x) fs
  | KTry (b, arms) -> go b; List.iter arm arms

let rec pure_expr = function
  | KFun _ | KConst _ | KCon0 _ | KConFn _ | KGlobal _ -> true
  | KTuple es -> Array.for_all pure_expr es
  | KConApp (_, _, a) -> pure_expr a
  | _ -> false

let item_defs = function
  | KILet (_, _, _, binds) -> List.map snd binds
  | KILetRec binds -> List.map (fun (_, g, _) -> g) binds
  | _ -> []

let item_iter_uses f = function
  | KIExpr e | KILet (e, _, _, _) -> iter_g f e
  | KILetRec binds -> List.iter (fun (_, _, e) -> iter_g f e) binds
  | _ -> ()

let item_pure = function
  | KILet (e, (KPVar _ | KPWild), _, _) -> pure_expr e
  | KILetRec _ -> true
  | KIType _ | KIException _ -> true
  | _ -> false

let prune prelude target =
  let needed = Hashtbl.create 256 in
  let mark g = Hashtbl.replace needed g () in
  List.iter (item_iter_uses mark) target;
  let kept =
    List.fold_left
      (fun acc it ->
        if (not (item_pure it)) || List.exists (Hashtbl.mem needed) (item_defs it) then begin
          item_iter_uses mark it;
          it :: acc
        end
        else acc)
      [] (List.rev prelude)
  in
  kept @ target

let run (src : string) : string =
  let prelude, target, err = collect src in
  let items = if Sys.getenv_opt "ATAC_NO_PRUNE" <> None then prelude @ target else prune prelude target in
  mt := false;
  List.iter (item_iter_uses (fun _ -> ())) items;
  (* sabit yapıcılar *)
  let ci_nil = ci_of "[]" 0 and ci_cons = ci_of "::" 1 in
  let ctor_ci nm =
    match Hashtbl.find_opt ctors (sym nm) with
    | Some (tag, _) -> ci_of nm tag
    | None -> ci_of nm 0
  in
  let ci_fail = ctor_ci "Failure" and ci_inv = ctor_ci "Invalid_argument" and ci_mf = ctor_ci "Match_failure"
  and ci_dz = ctor_ci "Division_by_zero" in
  (* öğe sürücüsü *)
  let drv = Buffer.create 4096 in
  let dp fmt = bprintf drv fmt in
  let nitem = ref 0 in
  let run_top ?(g = -1) (e : kexpr) : string =
    (* dönüş: öğe sonrası etiketi *)
    incr nitem;
    let id = reg ~top:true ~tg:g (Bytecode.compile_toplevel e) in
    dp "  g_fp = STK; g_fsp = FR; hs_n = 0; g_self = V_UNIT;\n  g_fsp->fp = STK; g_fsp->self = V_UNIT; g_fsp->ret = RT(HALT_CID, 0); g_fsp++;\n  run_from(RT(%d, 0));\n" id;
    ""
  in
  for g = 0 to !Kernel.nglobals - 1 do
    match (!Kernel.globals).(g) with
    | VPrim (p, []) -> dp "  G[%d] = %s;\n" g (const_val (VPrim (p, [])))
    | _ -> ()
  done;
  List.iter
    (fun item ->
      match item with
      | KIExpr e -> ignore (run_top e)
      | KILet (e, p, n, binds) ->
        let g = match (e, p, binds) with KFun _, KPVar _, [ (_, g) ] -> g | _ -> -1 in
        ignore (run_top ~g e);
        let pf = pat_fn p in
        dp "  { Val slots[%d]; for (int i = 0; i < %d; i++) slots[i] = V_UNIT;\n" (max n 1) (max n 1);
        dp "    if (!%s(STK[0], slots)) { rt_fail(\"Match_failure: let deseni değerle eşleşmedi\"); do_raise(); }\n" pf;
        List.iteri (fun i (_, g) -> dp "    G[%d] = slots[%d];\n" g i) binds;
        dp "  }\n"
      | KILetRec binds ->
        List.iter
          (fun (_, g, f) ->
            match f with
            | KFun _ ->
              ignore (run_top ~g f);
              dp "  G[%d] = STK[0];\n" g
            | _ -> failwith "emit-c: let rec sağ tarafı fonksiyon değil")
          binds
      | KIType _ | KIException _ -> ())
    items;
  (match err with
   | Some m -> dp "  rt_fatal_msg(\"%s\");\n" (c_escape m)
   | None -> ());
  dp "  fflush(stdout);\n  return 0;\n";
  (* kod birimleri (kuyruk, yeni birimler eklendikçe büyür) *)
  while not (Queue.is_empty pending) do
    emit_code (Queue.pop pending)
  done;
  let codes = List.rev !code_all in
  let out = Buffer.create (1 lsl 21) in
  let po fmt = bprintf out fmt in
  if !mt then po "#define ATAC_MT 1\n";
  Buffer.add_string out Cruntime.a;
  po "\n/* ---- üretilen tablolar ---- */\n";
  po "static const ConInfo CITAB[] = {\n";
  List.iter (fun (nm, tag) -> po "  { \"%s\", %d },\n" (c_escape nm) tag) (List.rev !ci_list);
  po "};\n";
  po "#define CI_NIL %d\n#define CI_CONS %d\n#define CI_FAILURE %d\n#define CI_INVALID_ARG %d\n" ci_nil ci_cons ci_fail ci_inv;
  po "#define CI_MATCH_FAILURE %d\n#define CI_DIVZERO %d\n" ci_mf ci_dz;
  List.iteri
    (fun i l ->
      po "static const char *const RI_%d[] = { %s };\n" i (String.concat ", " (List.map (fun s -> "\"" ^ c_escape s ^ "\"") l)))
    (List.rev !ri_list);
  po "static const char *const *const RITAB[] = { %s };\n"
    (String.concat ", " (List.init (max !ri_n 0) (fun i -> sprintf "RI_%d" i) @ (if !ri_n = 0 then [ "0" ] else [])));
  po "static const struct { int np; int wrap; } CODEINFO[] = {\n";
  List.iter
    (fun ci ->
      let w = match ci.code.wrap with Some w -> reg w | None -> -1 in
      po "  { %d, %d },\n" ci.code.nparams w)
    codes;
  po "};\n";
  po "#define EFFEND_CID %d\n" (!ncodes + 2);
  po "\n/* ---- sabitler ---- */\n";
  Buffer.add_buffer out consts;
  Buffer.add_string out Cruntime.b;
  po "\n/* ---- üst düzey desenler ---- */\n";
  Buffer.add_buffer out pat_fns;
  po "\n/* ---- program ---- */\n";
  po "#define HALT_CID %d\n#define DIRECT_CID %d\n" !ncodes (!ncodes + 1);
  List.iter (fun ci -> po "static uint64_t c%d(uint32_t entry, Val *fp, Frame *fsp, Val self, int dd);\n" ci.cid) codes;
  po "static uint64_t drive(uint64_t t, int L);\n";
  Buffer.add_buffer out body;
  po "static uint64_t (*const FN[])(uint32_t, Val *, Frame *, Val, int) = {\n";
  List.iter (fun ci -> po "  c%d,\n" ci.cid) codes;
  po "  0 };\n";
  po "static uint64_t drive(uint64_t t, int L) {\n  for (;;) {\n    if (t == RT(DIRECT_CID, 0)) return t;\n    if (UNLIKELY(g_unw != G_NOUNW)) { if (g_unw < L) return t; g_unw = G_NOUNW; }\n    if ((uint32_t)(t >> 32) == EFFEND_CID) { t = eff_end(); continue; }\n    t = FN[(uint32_t)(t >> 32)]((uint32_t)t, g_fp, g_fsp, g_self, g_cur_fiber ? ATAC_DD_MAX : L);\n  }\n}\n";
  po "static void run_from(uint64_t t) {\n  for (;;) {\n    uint32_t c = (uint32_t)(t >> 32);\n    if (c == HALT_CID) return;\n    g_unw = G_NOUNW;\n    if (c == EFFEND_CID) { t = eff_end(); continue; }\n    t = FN[c]((uint32_t)t, g_fp, g_fsp, g_self, g_cur_fiber ? ATAC_DD_MAX : 0);\n  }\n}\n";
  po "static void run_closure(Val f) {\n  g_fp = STK; g_fsp = FR; hs_n = 0; g_self = V_UNIT; g_unw = G_NOUNW;\n  g_fsp->fp = STK; g_fsp->self = V_UNIT; g_fsp->ret = RT(HALT_CID, 0); g_fsp++;\n  run_from(eff_enter(f, V_UNIT, STK, g_fsp));\n}\n\n";
  po "static int vm_main(void) {\n";
  Buffer.add_buffer out drv;
  po "}\n";
  po "\nint main(int argc, char **argv) {\n  rt_init(argc, argv, %d);\n  int r = vm_main();\n  fflush(stdout);\n  return r;\n}\n"
    (!Kernel.nglobals + 1);
  Buffer.contents out
