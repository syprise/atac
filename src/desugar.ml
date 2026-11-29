(* Yüzey AST -> çekirdek (Kernel).
   - isimleri çözer: yerel (de Bruijn indeksi) ya da global yuva
   - `Annot`, desen tip notlarını atar; `let`/`fun` desenlerini `KMatch`e indirger
   - doygun yerleşik çağrıları KPrim1/KPrim2 olarak işaretler
   - `let rec` sağ taraflarının fonksiyon olmasını zorunlu kılar *)

open Syntax
open Kernel

let cerr msg pos = raise (Compile_error (msg, pos))

(* ---------------------------------------------------------------- global durum *)

let next_exn_tag = ref 0
let gscope : (sym, int) Hashtbl.t = Hashtbl.create 256
let prim_slots : (int, prim) Hashtbl.t = Hashtbl.create 64

let () =
  Hashtbl.replace ctors (sym "[]") (0, false);
  Hashtbl.replace ctors (sym "::") (1, true)

(* Yerleşik fonksiyonu global yuvaya koyar. Üzerine tanım yapılırsa yuva değişir,
   dolayısıyla gölgeleme doğal olarak çalışır. *)
let add_prim (p : prim) =
  let s = new_global p.pname in
  (!globals).(s) <- VPrim (p, []);
  Hashtbl.replace gscope (sym p.pname) s;
  Hashtbl.replace prim_slots s p

(* ---------------------------------------------------------------- isim çözümü *)

type scope = sym list (* baş = indeks 0 *)

let anon = sym "%arg"

type res = Local of int | Global of int

let resolve (scope : scope) x pos : res =
  let rec go i = function
    | [] -> (
      match Hashtbl.find_opt gscope x with
      | Some s -> Global s
      | None -> cerr ("iç hata: `" ^ name x ^ "` çözümlenemedi") pos)
    | y :: r -> if y = x then Local i else go (i + 1) r
  in
  go 0 scope

(* Polimorfik varyant etiketleri (`A = PV_A) bildirimsizdir: çalışma zamanı etiket numarası, programda (ve REPL'de oturumda)
   ilk kullanıldıkları sırayla verilen küresel bir sayaçtır. Bütün etiketler yük taşır (etiketsiz olan birim taşır). *)
let next_pv_tag = ref 0

let ctor_info c pos =
  match Hashtbl.find_opt ctors c with
  | Some i -> i
  | None ->
    let n = name c in
    if String.length n > 3 && String.sub n 0 3 = "PV_" then begin
      let i = (!next_pv_tag, true) in
      incr next_pv_tag;
      Hashtbl.replace ctors c i;
      i
    end
    else cerr ("iç hata: yapıcı `" ^ n ^ "` bilinmiyor") pos

let field_idx f pos =
  match Hashtbl.find_opt fields f with
  | Some (i, _) -> i
  | None -> cerr ("iç hata: alan `" ^ name f ^ "` bilinmiyor") pos

let rec strip_pat = function PAnnot (p, _) -> strip_pat p | p -> p

let rec strip_expr (e : expr) = match e.e with Annot (x, _) | LocAbs (_, _, x) -> strip_expr x | _ -> e

(* ---------------------------------------------------------------- desenler *)

(* Deseni derler; değişkenlere ilk görülme sırasıyla yuva verir.
   Or-desenin iki yanı aynı adlar için aynı yuvayı kullanır. *)
let compile_pat (p : pat) : kpat * sym list =
  let tbl : (sym * int) list ref = ref [] in
  let n = ref 0 in
  let slot x =
    match List.assoc_opt x !tbl with
    | Some k -> k
    | None ->
      let k = !n in
      incr n;
      tbl := (x, k) :: !tbl;
      k
  in
  let rec go = function
    | PWild -> KPWild
    | PVar x -> KPVar (slot x)
    | PInt k -> KPInt k
    | PStr s -> KPStr s
    | PChar c -> KPChar c
    | PCharRange (a, b) -> KPCharRange (a, b)
    | PBool b -> KPBool b
    | PUnit -> KPUnit
    | PTuple ps -> KPTuple (List.map go ps)
    | PCon (c, ap, pos) ->
      let tag, _ = ctor_info c pos in
      KPCon (c, tag, Option.map go ap)
    | PAnnot (p, _) -> go p
    | PAs (p, x) ->
      let k = slot x in
      KPAs (go p, k)
    | PRecord (fs, pos) ->
      KPRecord
        (List.rev
           (List.fold_left
              (fun acc (f, p) ->
                let i = field_idx f pos in
                (i, go p) :: acc)
              [] fs))
    | POr (l, r) ->
      let l' = go l in
      let r' = go r in
      KPOr (l', r')
  in
  let kp = go p in
  (kp, List.rev_map fst !tbl)

let extend scope vars = List.fold_left (fun sc v -> v :: sc) scope vars

(* ---------------------------------------------------------------- ifadeler *)

let msg_match = "Match_failure: hiçbir desen eşleşmedi"
let msg_bind = "Match_failure: desen değerle eşleşmedi"

let rec ce (scope : scope) (e : expr) : kexpr =
  match e.e with
  | Int n -> KConst (VInt n)
  | Float f -> KConst (VFloat f)
  | Str s -> KConst (VStr s)
  | Char c -> KConst (VChar c)
  | Bool b -> KConst (VBool b)
  | Unit -> KConst VUnit
  | Var x -> (
    match resolve scope x e.pos with Local i -> KLocal i | Global s -> KGlobal s)
  | Con c ->
    let tag, has = ctor_info c e.pos in
    if has then KConFn (c, tag) else KCon0 (c, tag)
  | Tuple es -> KTuple (Array.of_list (List.map (ce scope) es))
  | Annot (x, _) | LocAbs (_, _, x) -> ce scope x
  | Seq (a, b) ->
    let a' = ce scope a in
    let b' = ce scope b in
    KSeq (a', b')
  | If (c, t, f) ->
    let c' = ce scope c in
    let t' = ce scope t in
    let f' = ce scope f in
    KIf (c', t', f')
  | Fun (p, body) -> (
    match strip_pat p with
    | PVar x -> KFun (ce (x :: scope) body)
    | PWild -> KFun (ce (anon :: scope) body)
    | p ->
      let sc = anon :: scope in
      let arm = carm_of_pat sc p None body in
      KFun (KMatch (KLocal 0, [ arm ], msg_bind)))
  | LFun (_, _, p, body) -> ce scope { e with e = Fun (p, body) }
  | LApp (f, args, res) -> (
    match !res with
    | Some r -> ce scope r
    | None -> ce scope (List.fold_left (fun f (_, _, a) -> { e = App (f, a); pos = f.pos }) f args))
  | Let (p, e1, e2) -> (
    let e1' = ce scope e1 in
    match strip_pat p with
    | PVar x -> KLet (e1', ce (x :: scope) e2)
    | p -> KMatch (e1', [ carm_of_pat scope p None e2 ], msg_bind))
  | LetRec (binds, body) ->
    let scope' = List.fold_left (fun sc (x, _) -> x :: sc) scope binds in
    let rhs = List.map (fun (_, r) -> rec_rhs scope' r) binds in
    KLetRec (rhs, ce scope' body)
  | ERecord fs ->
    let _, names = Hashtbl.find fields (fst (List.hd fs)) in
    let es =
      Array.map
        (fun n ->
          match List.assoc_opt n fs with
          | Some x -> ce scope x
          | None -> cerr ("iç hata: alan `" ^ name n ^ "` eksik") e.pos)
        names
    in
    KRecord (names, es)
  | EField (r, f) ->
    let r' = ce scope r in
    KField (r', field_idx f e.pos)
  | ESetField (r, f, v) ->
    let r' = ce scope r in
    let v' = ce scope v in
    KSetField (r', field_idx f e.pos, v')
  | EWith (r, fs) ->
    let r' = ce scope r in
    KWith (r', List.map (fun (f, x) -> (field_idx f x.pos, ce scope x)) fs)
  | LetOpen (_, x) -> ce scope x
  | Pack _ | LetModVal _ | LetModAlias _ -> failwith "Pack/LetModVal elaborasyondan sonra kalmamalı"
  | Try (b, arms) ->
    let b' = ce scope b in
    KTry (b', List.map (fun a -> carm_of_pat scope a.pat a.guard a.body) arms)
  | Match (s, arms) ->
    let s' = ce scope s in
    KMatch (s', List.map (fun a -> carm_of_pat scope a.pat a.guard a.body) arms, msg_match)
  | App (f, a) -> (
    let f0 = strip_expr f in
    match f0.e with
    | Con c when snd (ctor_info c f0.pos) ->
      KConApp (c, fst (ctor_info c f0.pos), ce scope a)
    | Var x -> (
      match resolve scope x f0.pos with
      | Global s -> (
        match Hashtbl.find_opt prim_slots s with
        | Some p when p.arity = 1 -> KPrim1 (p, ce scope a)
        | _ -> KApp (ce scope f, ce scope a))
      | Local _ -> KApp (ce scope f, ce scope a))
    | App (g, a1) -> (
      let g0 = strip_expr g in
      match g0.e with
      | Var x -> (
        match resolve scope x g0.pos with
        | Global s -> (
          match Hashtbl.find_opt prim_slots s with
          | Some p when p.arity = 2 ->
            let a1' = ce scope a1 in
            let a2' = ce scope a in
            KPrim2 (p, a1', a2')
          | _ -> KApp (ce scope f, ce scope a))
        | Local _ -> KApp (ce scope f, ce scope a))
      | _ -> KApp (ce scope f, ce scope a))
    | _ -> KApp (ce scope f, ce scope a))

and rec_rhs scope (r : expr) : kexpr =
  match (strip_expr r).e with
  | Fun _ | LFun _ -> ce scope r
  | _ ->
    cerr
      "`let rec` ifadesinin sağ tarafı bir fonksiyon olmalı (örn. `let rec f x = ...`)"
      r.pos

and carm_of_pat scope p guard body : karm =
  let kp, vars = compile_pat p in
  let sc = extend scope vars in
  let kg = Option.map (ce sc) guard in
  let kb = ce sc body in
  { kpat = kp; nvars = List.length vars; kguard = kg; kbody = kb }

(* ---------------------------------------------------------------- üst düzey *)

let desugar_item (item : item) : kitem =
  match item with
  | IExpr e -> KIExpr (ce [] e)
  | ILet (p, e) ->
    let ke = ce [] e in
    let kp, vars = compile_pat p in
    let binds = List.map (fun v -> (v, new_global (name v))) vars in
    List.iter (fun (v, s) -> Hashtbl.replace gscope v s) binds;
    KILet (ke, kp, List.length vars, binds)
  | ILetRec binds ->
    let slots = List.map (fun (x, _) -> (x, new_global (name x))) binds in
    List.iter (fun (x, s) -> Hashtbl.replace gscope x s) slots;
    KILetRec
      (List.map2 (fun (x, s) (_, r) -> (x, s, rec_rhs [] r)) slots binds)
  | IType d ->
    (match d.tbody with
     | Variant cs ->
       List.iteri
         (fun i (c, arg) -> Hashtbl.replace ctors c (i, arg <> None))
         cs
     | GVariant cs ->
       List.iteri
         (fun i (c, arg, _) -> Hashtbl.replace ctors c (i, arg <> None))
         cs
     | Record fs ->
       let names = Array.of_list (List.map (fun (f, _, _) -> f) fs) in
       List.iteri (fun i (f, _, _) -> Hashtbl.replace fields f (i, names)) fs
     | Alias _ -> ());
    KIType d.tname
  | IException (c, arg, _) ->
    let tag = !next_exn_tag in
    incr next_exn_tag;
    Hashtbl.replace ctors c (tag, arg <> None);
    KIException (name c)
  | ICoerce (None, _, _, _, _) -> KIType ""
  | ICoerce (Some nw, old, _, _, pos) ->
    let src =
      match Hashtbl.find_opt gscope old with
      | Some s -> s
      | None -> cerr ("iç hata: `" ^ name old ^ "` global yuvası yok") pos
    in
    let slot = new_global (name nw) in
    Hashtbl.replace gscope nw slot;
    KILet (KGlobal src, KPVar 0, 1, [ (nw, slot) ])
  | IModule _ | IModType _ | IOpen _ | IInclude _ -> cerr "iç hata: modül öğesi açılmamış" no_pos
