(* Atac çekirdeği (kernel): yüzey sözdiziminin indirgendiği küçük, çözümlenmiş ara dil.

   Yüzey AST'de isimler vardır; çekirdekte ise her değişken ya
     - bir yerel indeks (de Bruijn: 0 = en içteki bağlayıcı), ya da
     - bir global yuva (slot) numarasıdır.
   Çekirdeğin bağlayıcıları yalnızca şunlardır: [KFun], [KLet], [KLetRec] ve
   [KMatch] kolları. Her biri çalışma ortamının (value list) başına değer ekler.
   Bu yüzden çekirdek, ileride bayt kodu / yerel kod üretimi için doğrudan
   uygun bir temsildir (OCaml'ın Lambda katmanının karşılığı).

   Değerler ve çekirdek ifadeleri karşılıklı özyinelemelidir: kapanışlar
   çekirdek gövdesini, [KPrim] düğümleri yerleşik fonksiyonu taşır. *)

open Syntax

type value =
  | VInt of int
  | VFloat of float
  | VBool of bool
  | VStr of string
  | VChar of int (* Unicode kod noktası *)
  | VUnit
  | VTuple of value array
  | VArray of value array (* Array.make/get/set; gösterimde [|...|] *)
  | VCon of sym * int * value option (* yapıcı, bildirim sırası, argüman *)
  | VClosure of closure
  | VConFn of sym * int
  | VPrim of prim * value list (* biriken argümanlar (ters sırada) *)
  | VRef of value ref
  | VRecord of sym array * value array (* alan adları (paylaşılan), değerler (değiştirilebilir) *)
  | VBClosure of code * value array (* bayt kodu kapanışı: kod + yakalanan değerler *)
  | VExt of Obj.t (* opak ana makine nesnesi (süreklilikler) *)

and closure = { body : kexpr; mutable cenv : value list }
and prim = { pname : string; arity : int; fn : value array -> value }

and kexpr =
  | KConst of value
  | KLocal of int
  | KGlobal of int
  | KCon0 of sym * int (* argümansız yapıcı değeri *)
  | KConFn of sym * int (* argümanlı yapıcı, fonksiyon olarak *)
  | KConApp of sym * int * kexpr (* doygun yapıcı uygulaması *)
  | KTuple of kexpr array
  | KFun of kexpr (* tek parametre: gövde için 0 numaralı yerel *)
  | KApp of kexpr * kexpr
  | KPrim1 of prim * kexpr (* doygun tekli yerleşik çağrı *)
  | KPrim2 of prim * kexpr * kexpr (* doygun ikili yerleşik çağrı *)
  | KLet of kexpr * kexpr (* gövdede 0 = bağlanan değer *)
  | KLetRec of kexpr list * kexpr (* sağ taraflar KFun; n bağlayıcı eklenir *)
  | KIf of kexpr * kexpr * kexpr
  | KMatch of kexpr * karm list * string (* eşleşme olmazsa hata mesajı *)
  | KSeq of kexpr * kexpr
  | KRecord of sym array * kexpr array (* bildirim sırasıyla *)
  | KField of kexpr * int
  | KSetField of kexpr * int * kexpr
  | KWith of kexpr * (int * kexpr) list
  | KTry of kexpr * karm list (* işleyici kolları; eşleşmezse istisna yeniden fırlatılır *)

(* ---- Bayt kodu (yığın makinesi) ----
   Yerel değişkenler çerçevenin yığın yuvalarında (LSlot, çerçeve tabanına göre)
   ya da kapanışın yakaladığı dizide (LCap) durur. Her fonksiyon tek parametre
   alır; parametre çerçevenin 0 numaralı yuvasıdır. *)
and loc = LSlot of int | LCap of int | LDead

(* Operand: yığına itmeden doğrudan okunan basit değer; OStk yığın tepesinden çeker. *)
and opd = OStk | OLoc of int | OCap of int | OConst of value | OGlobal of int

and code = {
  mutable instrs : instr array;
  mutable maxstack : int;
  cname : string;
  nparams : int; (* doğrudan giriş parametre sayısı; 1'den büyükse [wrap] kısmi uygulamayı kurar *)
  mutable wrap : code option; (* ilk argümanı alan sarmalayıcı kod (nparams > 1) *)
}

and instr =
  | IConst of value
  | ILocal of int
  | ICap of int
  | IGlobal of int
  | IPop
  | ISlide of int (* tepe kalır, altındaki n değer atılır *)
  | IDrop of int
  | ICon of sym * int (* a'yı çek, VCon(c,t,Some a) it *)
  | ITuple of int
  | IClosure of code * loc array
  | IMkRec of (code * loc array) array
  | ICall
  | ITailCall
  | IRet
  | IPrim1 of prim
  | IPrim2 of prim
  | IArithO of int * prim * opd * opd (* int hızlı yolu: 0 + 1 - 2 * 3 < 4 <= 5 > 6 >= 7 = 8 <> *)
  | IJmpCmpO of int * prim * opd * opd * int (* karşılaştır; yanlışsa atla *)
  | IPap of code (* env ++ [argüman] ile yeni kapanış it (kısmi uygulama) *)
  | IEnterDirect of code * int * int (* doğrudan kod, parametre sayısı, yakalanan sayısı *)
  | ICallN of int * opd (* n argüman yığında, işlev operandı *)
  | ITailCallN of int * opd
  | ICallO of opd (* işlev operandı, argüman yığın tepesinde *)
  | ITailCallO of opd
  | IJmp of int
  | IJmpNot of int
  | IRecord of sym array
  | IField of int
  | ISetField of int
  | IWithCopy
  | IWithSet of int
  | IMatch of kpat * int * int * value array (* desen, nvars, başarısızlık hedefi, geçici yuvalar *)
  | ISwitch of int array * int (* tepe VCon etiketine göre ilk aday kola atla *)
  | IReserve of int (* n yuva ayır (VUnit) *)
  | IStoreSlot of int (* tepeyi çek, çerçeve yuvasına yaz *)
  | IDup
  | IPTag of int * int (* tepe VCon etiketi farklıysa atla *)
  | IPArgStore of int (* tepe VCon argümanını yuvaya yaz, tepeyi at *)
  | IPNthStore of int * int (* tepe demetin i. öğesini yuvaya yaz (demet kalır) *)
  | IPFieldStore of int * int
  | IPArg (* tepe VCon'un argümanıyla değişir *)
  | IPNth of int (* tepe demetin i. öğesini it (demet kalır) *)
  | IPField of int (* tepe kaydın i. alanını it (kayıt kalır) *)
  | IPInt of int * int
  | IPStr of string * int
  | IPChar of int * int
  | IPCharRange of int * int * int
  | IPBool of bool * int
  | IFail of string
  | ITry of int
  | IPopTry
  | IReraise

(* Kol: desen [nvars] yuvayı doldurur; gövde ortamına yuvalar sırayla eklenir
   (yuva 0 en dışta, yuva n-1 en içte = indeks 0). *)
and karm = { kpat : kpat; nvars : int; kguard : kexpr option; kbody : kexpr }

and kpat =
  | KPWild
  | KPVar of int (* yuva *)
  | KPInt of int
  | KPStr of string
  | KPChar of int
  | KPCharRange of int * int
  | KPBool of bool
  | KPUnit
  | KPTuple of kpat list
  | KPCon of sym * int * kpat option (* yapıcı, sıra, argüman deseni *)
  | KPOr of kpat * kpat
  | KPAs of kpat * int
  | KPRecord of (int * kpat) list (* alan indeksi, alt desen *)

(* Üst düzey öğeler: değişkenler global yuvalara yazılır. *)
type kitem =
  | KIExpr of kexpr
  | KILet of kexpr * kpat * int * (sym * int) list (* ifade, desen, nvars, (isim, global yuva) yuva sırasıyla *)
  | KILetRec of (sym * int * kexpr) list
  | KIType of string
  | KIException of string

(* ---------------------------------------------------------------- global tablo *)

(* Yapıcı tablosu (isim -> sıra, argümanlı mı); desugar yazar, eval okur. *)
let ctors : (sym, int * bool) Hashtbl.t = Hashtbl.create 64

(* Kayıt alanları: alan adı -> (indeks, kaydın tüm alan adları). *)
let fields : (sym, int * sym array) Hashtbl.t = Hashtbl.create 64

(* Atac istisnası: taşıdığı değer `exn` tipindedir. *)
exception Atac_raise of value

let globals : value array ref = ref (Array.make 256 VUnit)
let global_names : string array ref = ref (Array.make 256 "")
let nglobals = ref 0

let new_global (nm : string) : int =
  let i = !nglobals in
  if i >= Array.length !globals then begin
    let g = Array.make (2 * i) VUnit in
    Array.blit !globals 0 g 0 i;
    globals := g;
    let n = Array.make (2 * i) "" in
    Array.blit !global_names 0 n 0 i;
    global_names := n
  end;
  (!global_names).(i) <- nm;
  incr nglobals;
  i

(* ---------------------------------------------------------------- yazdırıcı *)

open Format

let pp_const ppf = function
  | VInt n -> fprintf ppf "%d" n
  | VFloat f -> fprintf ppf "%s" (string_of_float f)
  | VStr s -> fprintf ppf "%S" s
  | VChar c -> fprintf ppf "'\\u{%x}'" c
  | VBool b -> fprintf ppf "%b" b
  | VUnit -> fprintf ppf "()"
  | _ -> fprintf ppf "<?>"

let rec pp_pat ppf = function
  | KPWild -> fprintf ppf "_"
  | KPVar k -> fprintf ppf "$%d" k
  | KPInt n -> fprintf ppf "%d" n
  | KPStr s -> fprintf ppf "%S" s
  | KPChar c -> fprintf ppf "'\\u{%x}'" c
  | KPCharRange (a, b) -> fprintf ppf "'\\u{%x}'..'\\u{%x}'" a b
  | KPBool b -> fprintf ppf "%b" b
  | KPUnit -> fprintf ppf "()"
  | KPTuple ps ->
    fprintf ppf "(@[<hv>%a@])"
      (pp_print_list ~pp_sep:(fun f () -> fprintf f ",@ ") pp_pat) ps
  | KPCon (c, _, None) -> fprintf ppf "%s" (name c)
  | KPCon (c, _, Some p) -> fprintf ppf "(%s %a)" (name c) pp_pat p
  | KPRecord fs ->
    fprintf ppf "{@[<hv>%a@]}"
      (pp_print_list ~pp_sep:(fun f () -> fprintf f ";@ ")
         (fun f (i, p) -> fprintf f ".%d = %a" i pp_pat p))
      fs
  | KPAs (p, k) -> fprintf ppf "(%a as $%d)" pp_pat p k
  | KPOr (l, r) -> fprintf ppf "(@[<hv>%a@ | %a@])" pp_pat l pp_pat r

let rec pp ppf (e : kexpr) =
  match e with
  | KConst v -> pp_const ppf v
  | KLocal i -> fprintf ppf "#%d" i
  | KGlobal s -> fprintf ppf "@@%s" (!global_names).(s)
  | KCon0 (c, _) -> fprintf ppf "%s" (name c)
  | KConFn (c, _) -> fprintf ppf "%s" (name c)
  | KConApp (c, _, a) -> fprintf ppf "@[<hv 2>(%s@ %a)@]" (name c) pp a
  | KTuple es ->
    fprintf ppf "@[<hv 2>(tuple@ %a)@]"
      (pp_print_list ~pp_sep:pp_print_space pp) (Array.to_list es)
  | KFun b -> fprintf ppf "@[<hv 2>(fun@ %a)@]" pp b
  | KApp _ ->
    (* uygulama zincirini düzleştir: (f a b c) *)
    let rec spine e acc =
      match e with KApp (f, a) -> spine f (a :: acc) | f -> f :: acc
    in
    fprintf ppf "@[<hv 2>(%a)@]"
      (pp_print_list ~pp_sep:pp_print_space pp) (spine e [])
  | KPrim1 (p, a) -> fprintf ppf "@[<hv 2>(%%%s@ %a)@]" p.pname pp a
  | KPrim2 (p, a, b) -> fprintf ppf "@[<hv 2>(%%%s@ %a@ %a)@]" p.pname pp a pp b
  | KLet (a, b) -> fprintf ppf "@[<hv 2>(let@ %a@ %a)@]" pp a pp b
  | KLetRec (rs, b) ->
    fprintf ppf "@[<hv 2>(letrec@ (@[<hv>%a@])@ %a)@]"
      (pp_print_list ~pp_sep:pp_print_space pp) rs pp b
  | KIf (c, t, f) -> fprintf ppf "@[<hv 2>(if@ %a@ %a@ %a)@]" pp c pp t pp f
  | KMatch (s, arms, _) ->
    fprintf ppf "@[<hv 2>(match@ %a@ %a)@]" pp s
      (pp_print_list ~pp_sep:pp_print_space pp_arm) arms
  | KSeq (a, b) -> fprintf ppf "@[<hv 2>(seq@ %a@ %a)@]" pp a pp b
  | KRecord (names, es) ->
    fprintf ppf "@[<hv 2>(record@ %a)@]"
      (pp_print_list ~pp_sep:pp_print_space (fun f (n, x) ->
           fprintf f "(%s %a)" (name n) pp x))
      (List.combine (Array.to_list names) (Array.to_list es))
  | KField (r, i) -> fprintf ppf "@[<hv 2>(field.%d@ %a)@]" i pp r
  | KSetField (r, i, v) -> fprintf ppf "@[<hv 2>(setfield.%d@ %a@ %a)@]" i pp r pp v
  | KWith (r, fs) ->
    fprintf ppf "@[<hv 2>(with@ %a@ %a)@]" pp r
      (pp_print_list ~pp_sep:pp_print_space (fun f (i, x) ->
           fprintf f "(.%d %a)" i pp x))
      fs
  | KTry (b, arms) ->
    fprintf ppf "@[<hv 2>(try@ %a@ %a)@]" pp b
      (pp_print_list ~pp_sep:pp_print_space pp_arm) arms

and pp_arm ppf (a : karm) =
  match a.kguard with
  | None ->
    fprintf ppf "@[<hv 2>[%a /%d@ => %a]@]" pp_pat a.kpat a.nvars pp a.kbody
  | Some g ->
    fprintf ppf "@[<hv 2>[%a /%d@ when %a@ => %a]@]" pp_pat a.kpat a.nvars pp g
      pp a.kbody

let pp_item ppf = function
  | KIExpr e -> fprintf ppf "@[<hv 2>(expr@ %a)@]" pp e
  | KILet (e, p, _, binds) ->
    fprintf ppf "@[<hv 2>(global %a@ [%s]@ %a)@]" pp_pat p
      (String.concat " " (List.map (fun (x, _) -> name x) binds))
      pp e
  | KILetRec binds ->
    fprintf ppf "@[<v 2>(globalrec";
    List.iter (fun (x, _, e) -> fprintf ppf "@,@[<hv 2>(%s@ %a)@]" (name x) pp e) binds;
    fprintf ppf ")@]"
  | KIType n -> fprintf ppf "(type %s)" n
  | KIException n -> fprintf ppf "(exception %s)" n

let show_item (it : kitem) : string = asprintf "%a" pp_item it
