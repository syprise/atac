(* AST, konum bilgisi ve sembol (isim) internleme. *)

type pos = { line : int; col : int }

let no_pos = { line = 0; col = 0 }

(* ---------------------------------------------------------------- semboller *)

type sym = int

let tbl : (string, int) Hashtbl.t = Hashtbl.create 256
let names : string array ref = ref (Array.make 256 "")
let count = ref 0

let sym (s : string) : sym =
  match Hashtbl.find_opt tbl s with
  | Some i -> i
  | None ->
    let i = !count in
    if i >= Array.length !names then begin
      let n = Array.make (2 * i) "" in
      Array.blit !names 0 n 0 i;
      names := n
    end;
    (!names).(i) <- s;
    Hashtbl.add tbl s i;
    incr count;
    i

let name (s : sym) : string = (!names).(s)

(* ---------------------------------------------------------------- hatalar *)

exception Syntax_error of string * pos
exception Type_error of string * pos
exception Runtime_error of string
exception Compile_error of string * pos

(* ---------------------------------------------------------------- AST *)

type texpr =
  | TEVar of string
  | TECon of string * texpr list
  | TEArrow of texpr * texpr
  | TETuple of texpr list
  | TEPack of string * (string * string list * texpr) list
    (* (module S) ya da (module S with type t = ...): birinci sınıf modül paket tipi *)

(* etiketli ok tipi: `x:t -> r` = TEArrow (TECon ("~x", [t]), r); `?x:t -> r` = TEArrow (TECon ("?x", [t option]), r) *)
let is_label_con n = String.length n > 1 && (n.[0] = '~' || n.[0] = '?')

(* paket imzası: imza adı ve `with type` kısıtları (ad, parametreler, tip) *)
type pksig = string * (string * string list * texpr) list

type pat =
  | PWild
  | PVar of sym
  | PInt of int
  | PStr of string
  | PChar of int
  | PCharRange of int * int (* 'a'..'z' *)
  | PBool of bool
  | PUnit
  | PTuple of pat list
  | PCon of sym * pat option * pos
  | PAnnot of pat * texpr
  | PAs of pat * sym
  | POr of pat * pat
  | PRecord of (sym * pat) list * pos

type expr = { e : expr_desc; pos : pos }

and expr_desc =
  | Int of int
  | Float of float
  | Str of string
  | Char of int
  | Bool of bool
  | Unit
  | Var of sym
  | Con of sym
  | Tuple of expr list
  | App of expr * expr
  | Fun of pat * expr
  | Let of pat * expr * expr
  | LetRec of (sym * expr) list * expr
  | If of expr * expr * expr
  | Match of expr * arm list
  | Seq of expr * expr
  | Annot of expr * texpr
  | Try of expr * arm list
  | ERecord of (sym * expr) list
  | EField of expr * sym
  | EWith of expr * (sym * expr) list
  | ESetField of expr * sym * expr
  | LetOpen of string * expr (* let open M in e *)
  | LocAbs of string list * texpr * expr (* let f : type a b. T = e  — yerel soyut tipler *)
  | Pack of string * pksig (* (module M : S) — birinci sınıf modül paketleme *)
  | LetModVal of string * expr * pksig option * expr
    (* let module X = (val e : S) in body; imza yoksa `(val e)`: paket tipi yazımdan çıkarılır *)
  | LetModAlias of string * string * expr (* let module X = M in body *)
  | LFun of int * string * pat * expr
    (* etiketli parametre: tür 1 `~x`, 2 `?x`/`?(x = d)`; tip denetleyicisi etiketi ok tipine yazar, çalışma zamanında `Fun` gibidir *)
  | LApp of expr * (int * string * expr) list * expr option ref
    (* etiketli uygulama: argümanlar yazıldığı sırayla (tür 0 konumsal, 1 `~x:e`, 2 `?x:e`); tip denetleyicisi
       çözülmüş konumsal uygulamayı hücreye yazar, desugar yalnızca onu okur *)

and arm = { pat : pat; guard : expr option; body : expr }

type type_body =
  | Variant of (sym * texpr option) list
  | GVariant of (sym * texpr option * texpr) list (* GADT: yapıcı, argüman, sonuç tipi *)
  | Alias of texpr
  | Record of (sym * bool * texpr) list (* alan, mutable mı, tip *)

type type_decl = {
  tname : string;
  params : string list;
  tbody : type_body;
  tpos : pos;
}

type item =
  | IModule of module_decl
  | IModType of string * sigexpr * pos
  | IOpen of string * pos
  | IInclude of string * pos
  | ICoerce of sym option * sym * texpr * texpr * pos
    (* (yeni ad, eski ad, imza tipi [somut], imza tipi [soyut]): imza kısıtlaması *)
  | IExpr of expr
  | ILet of pat * expr
  | ILetRec of (sym * expr) list
  | IType of type_decl
  | IException of sym * texpr option * pos

and module_decl = {
  mname : string;
  mparams : (string * sigexpr option) list; (* functor parametreleri *)
  msig : sigexpr option; (* module M : S = ... *)
  mbody : modexpr;
  mpos : pos;
}

and modexpr = { m : modexpr_desc; mepos : pos }

and modexpr_desc =
  | MStruct of item list
  | MPath of string
  | MApp of modexpr * modexpr (* F(X) *)
  | MConstraint of modexpr * sigexpr
  | MVal of expr * pksig option (* (val e : S) ya da (val e) *)

and sigexpr =
  | SigPath of string
  | SigBody of sig_item list
  | SigWith of sigexpr * (string * string list * texpr) list (* S with type t = ... *)

and sig_item =
  | SVal of string * texpr * pos
  | SType of type_decl * bool (* true: soyut (gövdesiz) *)
  | STypeR of type_decl (* `with type` ile somutlaşmış; gövde çözümlenmiş *)
  | SExn of sym * texpr option * pos
  | SMod of string * sigexpr
  | SInclude of string (* sig içinde: include S *)

let mk e pos = { e; pos }
