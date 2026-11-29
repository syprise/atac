(* Bayt kodu sanal makinesi.

   Değer yığını + çerçeve yığını kullanır; Atac çağrıları OCaml yığınını
   büyütmez (derin özyineleme yığın sınırına kadar çalışır). Kuyruk çağrıları
   çerçeveyi yeniden kullanır. İstisnalar için işleyici listesi tutulur. *)

open Syntax
open Kernel

let max_stack = 1 lsl 24
let max_frames = 1 lsl 22

let stack : value array ref = ref (Array.make 4096 VUnit)

let empty_code = { instrs = [||]; maxstack = 0; cname = ""; nparams = 1; wrap = None }
let f_self : value array ref = ref (Array.make 1024 VUnit)
let f_pc : int array ref = ref (Array.make 1024 0)
let f_fp : int array ref = ref (Array.make 1024 0)

type handler = { hfsp : int; hsp : int; hfp : int; hself : value; hpc : int }

let grow_stack need =
  let cur = Array.length !stack in
  if need > max_stack then raise Stack_overflow;
  if need > cur then begin
    let n = ref cur in
    while !n < need do n := 2 * !n done;
    let s = Array.make !n VUnit in
    Array.blit !stack 0 s 0 cur;
    stack := s
  end

let grow_frames need =
  let cur = Array.length !f_pc in
  if need > max_frames then raise Stack_overflow;
  if need >= cur then begin
    let n = 2 * cur in
    let c = Array.make n VUnit and p = Array.make n 0 and f = Array.make n 0 in
    Array.blit !f_self 0 c 0 cur;
    Array.blit !f_pc 0 p 0 cur;
    Array.blit !f_fp 0 f 0 cur;
    f_self := c; f_pc := p; f_fp := f
  end

(* Aktif sp dışarıdan görünmez; her [run_code] çağrısı kendi tabanını kullanır. *)
let sp_top = ref 0
let fsp_top = ref 0

let rt msg = raise (Runtime_error msg)

let pap_of (cd : code) (cenv : value array) (a : value) : value =
  match cd.wrap with
  | Some w -> VBClosure (w, Array.append cenv [| a |])
  | None -> rt "iç hata: çok parametreli kodun sarmalayıcısı yok"

let vtrue = VBool true
let vfalse = VBool false

let cmp_int op (x : int) (y : int) =
  match op with
  | 3 -> x < y | 4 -> x <= y | 5 -> x > y | 6 -> x >= y | 7 -> x = y | _ -> x <> y

let[@inline] rd (o : opd) (stk : value array) (fp : int) (env : value array) : value =
  match o with
  | OLoc k -> Array.unsafe_get stk (fp + k)
  | OCap k -> Array.unsafe_get env k
  | OConst v -> v
  | OGlobal g -> Array.unsafe_get !globals g
  | OStk -> VUnit

let rec run_code (c : code) : value =
  let base_sp = !sp_top and base_fsp = !fsp_top in
  let sp = ref base_sp and fsp = ref base_fsp in
  let fp = ref base_sp in
  let self = ref (VBClosure (c, [||])) in
  let instrs = ref c.instrs in
  let pc = ref 0 in
  let env = ref [||] in
  let stk = ref !stack in
  let hs : handler list ref = ref [] in
  let result = ref VUnit in
  let fin = ref false in
  if !fp + c.maxstack >= Array.length !stk then begin
    grow_stack (!fp + c.maxstack + 16);
    stk := !stack
  end;
  (try
     while not !fin do
       try
         while not !fin do
           let ins = Array.unsafe_get !instrs !pc in
           incr pc;
           match ins with
           | IConst v ->
             Array.unsafe_set !stk !sp v;
             incr sp
           | ILocal k ->
             Array.unsafe_set !stk !sp (Array.unsafe_get !stk (!fp + k));
             incr sp
           | ICap k ->
             Array.unsafe_set !stk !sp (Array.unsafe_get !env k);
             incr sp
           | IGlobal g ->
             Array.unsafe_set !stk !sp (Array.unsafe_get !globals g);
             incr sp
           | IPop -> decr sp
           | ISlide n ->
             let v = Array.unsafe_get !stk (!sp - 1) in
             sp := !sp - n;
             Array.unsafe_set !stk (!sp - 1) v
           | IDrop n -> sp := !sp - n
           | ICon (cn, t) ->
             Array.unsafe_set !stk (!sp - 1) (VCon (cn, t, Some (Array.unsafe_get !stk (!sp - 1))))
           | ITuple n ->
             let a = Array.sub !stk (!sp - n) n in
             sp := !sp - n + 1;
             Array.unsafe_set !stk (!sp - 1) (VTuple a)
           | IClosure (cd, caps) ->
             let n = Array.length caps in
             let cenv = if n = 0 then [||] else Array.make n VUnit in
             for j = 0 to n - 1 do
               Array.unsafe_set cenv j
                 (match Array.unsafe_get caps j with
                  | LSlot k -> Array.unsafe_get !stk (!fp + k)
                  | LCap k -> Array.unsafe_get !env k
                  | LDead -> VUnit)
             done;
             Array.unsafe_set !stk !sp (VBClosure (cd, cenv));
             incr sp
           | IMkRec arr ->
             let m = Array.length arr in
             let envs = Array.make m [||] in
             for i = 0 to m - 1 do
               let cd, caps = arr.(i) in
               let e = Array.make (Array.length caps) VUnit in
               envs.(i) <- e;
               !stk.(!sp) <- VBClosure (cd, e);
               incr sp
             done;
             for i = 0 to m - 1 do
               let _, caps = arr.(i) in
               let e = envs.(i) in
               for j = 0 to Array.length caps - 1 do
                 e.(j) <-
                   (match caps.(j) with
                    | LSlot k -> !stk.(!fp + k)
                    | LCap k -> !env.(k)
                    | LDead -> VUnit)
               done
             done
           | ICall -> (
             let a = Array.unsafe_get !stk (!sp - 1) and f = Array.unsafe_get !stk (!sp - 2) in
             match f with
             | VBClosure (cd, cenv) when cd.nparams > 1 ->
               decr sp;
               Array.unsafe_set !stk (!sp - 1) (pap_of cd cenv a)

             | VBClosure (cd, cenv) ->
               if !fsp + 1 >= Array.length !f_pc then grow_frames (!fsp + 1);
               let i = !fsp in
               Array.unsafe_set !f_self i !self;
               Array.unsafe_set !f_pc i !pc;
               Array.unsafe_set !f_fp i !fp;
               incr fsp;
               fp := !sp - 2;
               Array.unsafe_set !stk !fp a;
               sp := !fp + 1;
               self := f;
               instrs := cd.instrs;
               env := cenv;
               pc := 0;
               if !fp + cd.maxstack >= Array.length !stk then begin
                 grow_stack (!fp + cd.maxstack + 16);
                 stk := !stack
               end
             | VPrim (p, args) ->
               let args = a :: args in
               sp := !sp - 1;
               !stk.(!sp - 1) <-
                 (if List.length args = p.arity then p.fn (Array.of_list (List.rev args))
                  else VPrim (p, args))
             | VConFn (cn, tag) ->
               sp := !sp - 1;
               !stk.(!sp - 1) <- VCon (cn, tag, Some a)
             | _ -> rt "iç hata: fonksiyon olmayan değer uygulandı")
           | ITailCall -> (
             let a = Array.unsafe_get !stk (!sp - 1) and f = Array.unsafe_get !stk (!sp - 2) in
             match f with
             | VBClosure (cd, cenv) when cd.nparams > 1 ->
               decr sp;
               Array.unsafe_set !stk (!sp - 1) (pap_of cd cenv a)

             | VBClosure (cd, cenv) ->
               Array.unsafe_set !stk !fp a;
               sp := !fp + 1;
               self := f;
               instrs := cd.instrs;
               env := cenv;
               pc := 0;
               if !fp + cd.maxstack >= Array.length !stk then begin
                 grow_stack (!fp + cd.maxstack + 16);
                 stk := !stack
               end
             | VPrim (p, args) ->
               (* sonucu tepeye koy; sıradaki IRet döndürür *)
               let args = a :: args in
               sp := !sp - 1;
               !stk.(!sp - 1) <-
                 (if List.length args = p.arity then p.fn (Array.of_list (List.rev args))
                  else VPrim (p, args))
             | VConFn (cn, tag) ->
               sp := !sp - 1;
               !stk.(!sp - 1) <- VCon (cn, tag, Some a)
             | _ -> rt "iç hata: fonksiyon olmayan değer uygulandı")
           | IRet ->
             let v = Array.unsafe_get !stk (!sp - 1) in
             if !fsp = base_fsp then begin
               result := v;
               fin := true
             end
             else begin
               sp := !fp;
               Array.unsafe_set !stk !sp v;
               incr sp;
               decr fsp;
               let i = !fsp in
               let sf = Array.unsafe_get !f_self i in
               self := sf;
               (match sf with
                | VBClosure (cd, e) ->
                  instrs := cd.instrs;
                  env := e
                | _ -> ());
               pc := Array.unsafe_get !f_pc i;
               fp := Array.unsafe_get !f_fp i
             end
           | IPrim1 p -> !stk.(!sp - 1) <- p.fn [| !stk.(!sp - 1) |]
           | IPrim2 p ->
             let v = p.fn [| !stk.(!sp - 2); !stk.(!sp - 1) |] in
             decr sp;
             !stk.(!sp - 1) <- v
           | IArithO (op, p, oa, ob) ->
             let b =
               match ob with
               | OStk -> decr sp; Array.unsafe_get !stk !sp
               | o -> rd o !stk !fp !env
             in
             let a =
               match oa with
               | OStk -> decr sp; Array.unsafe_get !stk !sp
               | o -> rd o !stk !fp !env
             in
             let v =
               match (a, b) with
               | VInt x, VInt y -> (
                 match op with
                 | 0 -> VInt (x + y)
                 | 1 -> VInt (x - y)
                 | 2 -> VInt (x * y)
                 | _ -> if cmp_int op x y then vtrue else vfalse)
               | _ -> p.fn [| a; b |]
             in
             Array.unsafe_set !stk !sp v;
             incr sp
           | IJmpCmpO (op, p, oa, ob, t) ->
             let b =
               match ob with
               | OStk -> decr sp; Array.unsafe_get !stk !sp
               | o -> rd o !stk !fp !env
             in
             let a =
               match oa with
               | OStk -> decr sp; Array.unsafe_get !stk !sp
               | o -> rd o !stk !fp !env
             in
             (match (a, b) with
              | VInt x, VInt y -> if not (cmp_int op x y) then pc := t
              | _ -> (match p.fn [| a; b |] with VBool true -> () | _ -> pc := t))
           | ICallO o -> (
             let f = rd o !stk !fp !env in
             match f with
             | VBClosure (cd, cenv) when cd.nparams > 1 ->
               Array.unsafe_set !stk (!sp - 1) (pap_of cd cenv (Array.unsafe_get !stk (!sp - 1)))

             | VBClosure (cd, cenv) ->
               if !fsp + 1 >= Array.length !f_pc then grow_frames (!fsp + 1);
               let i = !fsp in
               Array.unsafe_set !f_self i !self;
               Array.unsafe_set !f_pc i !pc;
               Array.unsafe_set !f_fp i !fp;
               incr fsp;
               fp := !sp - 1;
               self := f;
               instrs := cd.instrs;
               env := cenv;
               pc := 0;
               if !fp + cd.maxstack >= Array.length !stk then begin
                 grow_stack (!fp + cd.maxstack + 16);
                 stk := !stack
               end
             | VPrim (p, args) ->
               let args = Array.unsafe_get !stk (!sp - 1) :: args in
               !stk.(!sp - 1) <-
                 (if List.length args = p.arity then p.fn (Array.of_list (List.rev args))
                  else VPrim (p, args))
             | VConFn (cn, tag) ->
               !stk.(!sp - 1) <- VCon (cn, tag, Some !stk.(!sp - 1))
             | _ -> rt "iç hata: fonksiyon olmayan değer uygulandı")
           | ITailCallO o -> (
             let f = rd o !stk !fp !env in
             match f with
             | VBClosure (cd, cenv) when cd.nparams > 1 ->
               Array.unsafe_set !stk (!sp - 1) (pap_of cd cenv (Array.unsafe_get !stk (!sp - 1)))

             | VBClosure (cd, cenv) ->
               Array.unsafe_set !stk !fp (Array.unsafe_get !stk (!sp - 1));
               sp := !fp + 1;
               self := f;
               instrs := cd.instrs;
               env := cenv;
               pc := 0;
               if !fp + cd.maxstack >= Array.length !stk then begin
                 grow_stack (!fp + cd.maxstack + 16);
                 stk := !stack
               end
             | VPrim (p, args) ->
               let args = Array.unsafe_get !stk (!sp - 1) :: args in
               !stk.(!sp - 1) <-
                 (if List.length args = p.arity then p.fn (Array.of_list (List.rev args))
                  else VPrim (p, args))
             | VConFn (cn, tag) ->
               !stk.(!sp - 1) <- VCon (cn, tag, Some !stk.(!sp - 1))
             | _ -> rt "iç hata: fonksiyon olmayan değer uygulandı")
           | IJmp t -> pc := t
           | IJmpNot t ->
             decr sp;
             (match Array.unsafe_get !stk !sp with VBool true -> () | _ -> pc := t)
           | IRecord names ->
             let n = Array.length names in
             let a = Array.sub !stk (!sp - n) n in
             sp := !sp - n + 1;
             !stk.(!sp - 1) <- VRecord (names, a)
           | IField i -> (
             match !stk.(!sp - 1) with
             | VRecord (_, a) -> !stk.(!sp - 1) <- a.(i)
             | _ -> rt "iç hata: kayıt bekleniyordu")
           | ISetField i -> (
             let v = !stk.(!sp - 1) in
             match !stk.(!sp - 2) with
             | VRecord (_, a) ->
               a.(i) <- v;
               decr sp;
               !stk.(!sp - 1) <- VUnit
             | _ -> rt "iç hata: kayıt bekleniyordu")
           | IWithCopy -> (
             match !stk.(!sp - 1) with
             | VRecord (names, a) -> !stk.(!sp - 1) <- VRecord (names, Array.copy a)
             | _ -> rt "iç hata: kayıt bekleniyordu")
           | IWithSet i -> (
             let v = !stk.(!sp - 1) in
             match !stk.(!sp - 2) with
             | VRecord (_, a) ->
               a.(i) <- v;
               decr sp
             | _ -> rt "iç hata: kayıt bekleniyordu")
           | IMatch (pat, n, fail, slots) ->
             if Eval.match_pat pat (Array.unsafe_get !stk (!sp - 1)) slots then begin
               for k = 0 to n - 1 do
                 Array.unsafe_set !stk (!sp + k) (Array.unsafe_get slots k)
               done;
               sp := !sp + n
             end
             else pc := fail
           | ICallN (n, o) -> (
             let f = rd o !stk !fp !env in
             match f with
             | VBClosure (cd, cenv) when cd.nparams = n ->
               if !fsp + 1 >= Array.length !f_pc then grow_frames (!fsp + 1);
               let i = !fsp in
               Array.unsafe_set !f_self i !self;
               Array.unsafe_set !f_pc i !pc;
               Array.unsafe_set !f_fp i !fp;
               incr fsp;
               fp := !sp - n;
               self := f;
               instrs := cd.instrs;
               env := cenv;
               pc := 0;
               if !fp + cd.maxstack >= Array.length !stk then begin
                 grow_stack (!fp + cd.maxstack + 16);
                 stk := !stack
               end
             | _ ->
               let args = Array.sub !stk (!sp - n) n in
               sp := !sp - n;
               sp_top := !sp;
               fsp_top := !fsp;
               let v = apply_slow f args in
               stk := !stack;
               Array.unsafe_set !stk !sp v;
               incr sp)
           | ITailCallN (n, o) -> (
             let f = rd o !stk !fp !env in
             match f with
             | VBClosure (cd, cenv) when cd.nparams = n ->
               let base = !sp - n in
               for i = 0 to n - 1 do
                 Array.unsafe_set !stk (!fp + i) (Array.unsafe_get !stk (base + i))
               done;
               sp := !fp + n;
               self := f;
               instrs := cd.instrs;
               env := cenv;
               pc := 0;
               if !fp + cd.maxstack >= Array.length !stk then begin
                 grow_stack (!fp + cd.maxstack + 16);
                 stk := !stack
               end
             | _ ->
               let args = Array.sub !stk (!sp - n) n in
               sp := !sp - n;
               sp_top := !sp;
               fsp_top := !fsp;
               let v = apply_slow f args in
               stk := !stack;
               Array.unsafe_set !stk !sp v;
               incr sp)
           | IPap cd ->
             Array.unsafe_set !stk !sp
               (VBClosure (cd, Array.append !env [| Array.unsafe_get !stk !fp |]));
             incr sp
           | IEnterDirect (d, k, m) ->
             let x = Array.unsafe_get !stk !fp in
             for i = 0 to k - 2 do
               Array.unsafe_set !stk (!fp + i) (Array.unsafe_get !env (m + i))
             done;
             Array.unsafe_set !stk (!fp + k - 1) x;
             sp := !fp + k;
             self := VBClosure (d, !env);
             instrs := d.instrs;
             pc := 0;
             if !fp + d.maxstack >= Array.length !stk then begin
               grow_stack (!fp + d.maxstack + 16);
               stk := !stack
             end
           | ISwitch (tbl, def) -> (
             match Array.unsafe_get !stk (!sp - 1) with
             | VCon (_, tg, _) -> pc := if tg < Array.length tbl then Array.unsafe_get tbl tg else def
             | _ -> pc := def)
           | IReserve n ->
             for k = 0 to n - 1 do
               Array.unsafe_set !stk (!sp + k) VUnit
             done;
             sp := !sp + n
           | IStoreSlot k ->
             decr sp;
             Array.unsafe_set !stk (!fp + k) (Array.unsafe_get !stk !sp)
           | IDup ->
             Array.unsafe_set !stk !sp (Array.unsafe_get !stk (!sp - 1));
             incr sp
           | IPTag (tag, t) -> (
             match Array.unsafe_get !stk (!sp - 1) with
             | VCon (_, tg, _) -> if tg <> tag then pc := t
             | _ -> pc := t)
           | IPArgStore k -> (
             match Array.unsafe_get !stk (!sp - 1) with
             | VCon (_, _, Some a) ->
               Array.unsafe_set !stk (!fp + k) a;
               decr sp
             | _ -> rt "iç hata: yapıcı argümanı bekleniyordu")
           | IPNthStore (i, k) -> (
             match Array.unsafe_get !stk (!sp - 1) with
             | VTuple a -> Array.unsafe_set !stk (!fp + k) a.(i)
             | _ -> rt "iç hata: demet bekleniyordu")
           | IPFieldStore (i, k) -> (
             match Array.unsafe_get !stk (!sp - 1) with
             | VRecord (_, a) -> Array.unsafe_set !stk (!fp + k) a.(i)
             | _ -> rt "iç hata: kayıt bekleniyordu")
           | IPArg -> (
             match Array.unsafe_get !stk (!sp - 1) with
             | VCon (_, _, Some a) -> Array.unsafe_set !stk (!sp - 1) a
             | _ -> rt "iç hata: yapıcı argümanı bekleniyordu")
           | IPNth i -> (
             match Array.unsafe_get !stk (!sp - 1) with
             | VTuple a ->
               Array.unsafe_set !stk !sp a.(i);
               incr sp
             | _ -> rt "iç hata: demet bekleniyordu")
           | IPField i -> (
             match Array.unsafe_get !stk (!sp - 1) with
             | VRecord (_, a) ->
               Array.unsafe_set !stk !sp a.(i);
               incr sp
             | _ -> rt "iç hata: kayıt bekleniyordu")
           | IPInt (n, t) -> (
             match Array.unsafe_get !stk (!sp - 1) with
             | VInt m -> if m <> n then pc := t
             | _ -> pc := t)
           | IPStr (x, t) -> (
             match Array.unsafe_get !stk (!sp - 1) with
             | VStr y -> if not (String.equal x y) then pc := t
             | _ -> pc := t)
           | IPChar (x, t) -> (
             match Array.unsafe_get !stk (!sp - 1) with
             | VChar y -> if x <> y then pc := t
             | _ -> pc := t)
           | IPCharRange (x, z, t) -> (
             match Array.unsafe_get !stk (!sp - 1) with
             | VChar y -> if y < x || y > z then pc := t
             | _ -> pc := t)
           | IPBool (x, t) -> (
             match Array.unsafe_get !stk (!sp - 1) with
             | VBool y -> if x <> y then pc := t
             | _ -> pc := t)
           | IFail m -> rt m
           | ITry h ->
             hs :=
               { hfsp = !fsp; hsp = !sp; hfp = !fp; hself = !self; hpc = h }
               :: !hs
           | IPopTry -> hs := List.tl !hs
           | IReraise -> (
             match !stk.(!sp - 2) with
             | VStr m -> raise (Runtime_error m)
             | _ -> raise (Atac_raise !stk.(!sp - 1)))
         done
       with (Atac_raise _ | Runtime_error _) as ex ->
         let searching = ref true in
         while !searching do
           match !hs with
           | [] -> raise ex
           | h :: rest ->
             hs := rest;
             let x, marker, ok =
               match ex with
               | Atac_raise x -> (x, VUnit, true)
               | Runtime_error m -> (
                 match Eval.exn_of_runtime m with
                 | Some x -> (x, VStr m, true)
                 | None -> (VUnit, VUnit, false))
               | _ -> (VUnit, VUnit, false)
             in
             if ok then begin
               searching := false;
               fsp := h.hfsp;
               fp := h.hfp;
               self := h.hself;
               (match h.hself with
                | VBClosure (cd, e) ->
                  instrs := cd.instrs;
                  env := e
                | _ -> ());
               sp := h.hsp;
               !stk.(!sp) <- marker;
               !stk.(!sp + 1) <- x;
               sp := !sp + 2;
               pc := h.hpc
             end
         done
     done
   with e ->
     sp_top := base_sp;
     fsp_top := base_fsp;
     raise e);
  sp_top := base_sp;
  fsp_top := base_fsp;
  !result

(* Ayrık (uyuşmayan arity) uygulama: argümanları tek tek uygular. Çalıştırma gerektiren
   adımlar iç içe bir [run_code] ile yapılır; çağıran [sp_top]/[fsp_top]'u ayarlamış olmalı. *)
and apply_slow (f : value) (args : value array) : value =
  let v = ref f in
  Array.iter (fun a -> v := apply1 !v a) args;
  !v

and apply1 (f : value) (a : value) : value =
  match f with
  | VBClosure (cd, cenv) when cd.nparams > 1 -> pap_of cd cenv a
  | VBClosure _ ->
    run_code
      { instrs = [| IConst f; IConst a; ICall; IRet |]; maxstack = 4; cname = "apply"; nparams = 1; wrap = None }
  | VPrim (p, args) ->
    let args = a :: args in
    if List.length args = p.arity then p.fn (Array.of_list (List.rev args)) else VPrim (p, args)
  | VConFn (cn, tag) -> VCon (cn, tag, Some a)
  | _ -> rt "iç hata: fonksiyon olmayan değer uygulandı"

(* ---------------------------------------------------------------- üst düzey *)

let run_expr (e : kexpr) : value = run_code (Bytecode.compile_toplevel e)

let run_item (item : kitem) : Eval.item_value =
  match item with
  | KIExpr e -> Eval.VExpr (run_expr e)
  | KILet (e, p, n, binds) ->
    let v = run_expr e in
    let slots = Array.make n VUnit in
    if not (Eval.match_pat p v slots) then
      rt "Match_failure: let deseni değerle eşleşmedi";
    Eval.Vals
      (List.mapi
         (fun i (x, g) ->
           (!globals).(g) <- slots.(i);
           (x, slots.(i)))
         binds)
  | KILetRec binds ->
    List.iter
      (fun (_, g, f) ->
        match f with
        | KFun _ -> (!globals).(g) <- run_expr f
        | _ -> rt "iç hata: let rec sağ tarafı fonksiyon değil")
      binds;
    Eval.Vals (List.map (fun (x, g, _) -> (x, (!globals).(g))) binds)
  | KIType _ | KIException _ -> Eval.VType


(* ---------------------------------------------------------------- etkiler (Effect.run_raw/perform_raw/continue_raw)
   Her lif/işleyici kendi değer+çerçeve yığınında çalışır; bağlam geçişi küresel yığın dizilerini değiştirir. *)
type ctx = { c_stack : value array; c_self : value array; c_pc : int array; c_fp : int array; c_sp : int; c_fsp : int }

let install_effect_hooks () =
  Eval.apply_ref := apply1;
  Eval.ctx_save :=
    (fun () ->
      Obj.repr { c_stack = !stack; c_self = !f_self; c_pc = !f_pc; c_fp = !f_fp; c_sp = !sp_top; c_fsp = !fsp_top });
  Eval.ctx_fresh :=
    (fun () ->
      stack := Array.make 4096 VUnit;
      f_self := Array.make 1024 VUnit;
      f_pc := Array.make 1024 0;
      f_fp := Array.make 1024 0;
      sp_top := 0;
      fsp_top := 0);
  Eval.ctx_load :=
    (fun o ->
      let c : ctx = Obj.obj o in
      stack := c.c_stack;
      f_self := c.c_self;
      f_pc := c.c_pc;
      f_fp := c.c_fp;
      sp_top := c.c_sp;
      fsp_top := c.c_fsp)
