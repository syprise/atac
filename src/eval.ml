(* Yorumlayıcı: çekirdek (Kernel) ifadelerini değerlendirir.
   Ortam, de Bruijn indeksiyle erişilen bir değer listesidir; üst düzey
   değişkenler Kernel.globals dizisinde durur. Kuyruk çağrıları OCaml'ın kendi
   kuyruk çağrısı optimizasyonuna dayanır. *)

open Syntax
open Kernel

let rt msg = raise (Runtime_error msg)

(* ---------------------------------------------------------------- yardımcılar *)

let vint = function VInt n -> n | _ -> rt "iç hata: int bekleniyordu"
let vflt = function VFloat f -> f | _ -> rt "iç hata: float bekleniyordu"
let vstr = function VStr s -> s | _ -> rt "iç hata: string bekleniyordu"
let vchar = function VChar c -> c | _ -> rt "iç hata: char bekleniyordu"

(* Unicode kod noktasını UTF-8 dizgiye çevirir. *)
let utf8_of_code c =
  if c < 0 || c > 0x10FFFF || (c >= 0xD800 && c <= 0xDFFF) then
    rt "Invalid_argument: Char.chr"
  else begin
    let b = Buffer.create 4 in
    Buffer.add_utf_8_uchar b (Uchar.of_int c);
    Buffer.contents b
  end

let vbool = function VBool b -> b | _ -> rt "iç hata: bool bekleniyordu"
let tty_saved : Unix.terminal_io option ref = ref None

let fmt_float f =
  if Float.is_nan f then "nan"
  else if f = infinity then "inf"
  else if f = neg_infinity then "-inf"
  else begin
    let s =
      let s15 = Printf.sprintf "%.15g" f in
      if float_of_string s15 = f then s15
      else begin
        let s16 = Printf.sprintf "%.16g" f in
        if float_of_string s16 = f then s16 else Printf.sprintf "%.17g" f
      end
    in
    if String.contains s '.' || String.contains s 'e' then s else s ^ "."
  end

(* Dizgi ASCII mi? Tek girişli önbellek (fiziksel eşitlik): aynı dizgi üzerinde yinelenen get/length O(1) olur. *)
let ascii_cache : (string * bool) ref = ref ("", true)
let is_ascii s =
  let n = String.length s in
  if n < 16 then begin
    let r = ref true and i = ref 0 in
    while !r && !i < n do (if Char.code (String.unsafe_get s !i) >= 0x80 then r := false); incr i done;
    !r
  end
  else if s == fst !ascii_cache then snd !ascii_cache
  else begin
    let r = ref true and i = ref 0 in
    while !r && !i < n do (if Char.code (String.unsafe_get s !i) >= 0x80 then r := false); incr i done;
    ascii_cache := (s, !r);
    !r
  end

let utf8_length s =
  if is_ascii s then String.length s
  else begin
    let n = ref 0 in
    String.iter (fun c -> if Char.code c land 0xC0 <> 0x80 then incr n) s;
    !n
  end

let utf8_sub s start len =
  if is_ascii s then begin
    if start < 0 || len < 0 || start + len > String.length s then rt "Invalid_argument: String.sub";
    String.sub s start len
  end
  else begin
  if start < 0 || len < 0 || start + len > utf8_length s then
    rt "Invalid_argument: String.sub";
  let n = String.length s in
  let byte_of k =
    let cnt = ref 0 and i = ref 0 in
    while !i < n && !cnt < k do
      incr i;
      while !i < n && Char.code s.[!i] land 0xC0 = 0x80 do incr i done;
      incr cnt
    done;
    !i
  in
  let b0 = byte_of start in
  let b1 = byte_of (start + len) in
  String.sub s b0 (b1 - b0)
  end

(* ieee: =, <>, <, ... için nan sırasızdır (yapısal olarak da, ilk sırasız çiftte durur); `compare` toplam sıradır *)
let ieee = ref false
let unord = ref false

let rec compare_values a b : int =
  match (a, b) with
  | VInt x, VInt y -> compare x y
  | VFloat x, VFloat y -> if !ieee && (x <> x || y <> y) then begin unord := true; 0 end else compare x y
  | VBool x, VBool y -> compare x y
  | VStr x, VStr y -> compare x y
  | VChar x, VChar y -> compare x y
  | VUnit, VUnit -> 0
  | (VTuple x, VTuple y | VArray x, VArray y) when Array.length x <> Array.length y -> compare (Array.length x) (Array.length y)
  | (VTuple x, VTuple y | VArray x, VArray y) ->
    let n = Array.length x in
    let rec go i =
      if i >= n then 0
      else begin
        let c = compare_values x.(i) y.(i) in
        if c <> 0 || !unord then c else go (i + 1)
      end
    in
    go 0
  | VCon (_, t1, a1), VCon (_, t2, a2) ->
    if t1 <> t2 then compare t1 t2
    else begin
      match (a1, a2) with
      | Some x, Some y -> compare_values x y
      | _ -> 0
    end
  | VRef x, VRef y -> compare_values !x !y
  | VRecord (_, x), VRecord (_, y) -> compare_values (VTuple x) (VTuple y)
  | _ -> rt "fonksiyon değerleri karşılaştırılamaz"

(* Yapısal özet (Hashtbl.hash): en çok 64 düğüm; eşit değerler eşit özet verir (-0.0 = 0.0, nan sabit) *)
let hash_value (v : value) : int =
  let budget = ref 64 in
  let mix h x = (h * 31) + x in
  let rec go h v =
    if !budget <= 0 then h
    else begin
      decr budget;
      match v with
      | VInt n -> mix h n
      | VBool b -> mix h (if b then 1 else 0)
      | VChar c -> mix h c
      | VUnit -> mix h 0
      | VStr s ->
        let r = ref h in
        String.iter (fun c -> r := mix !r (Char.code c)) s;
        !r
      | VFloat f -> if f = 0.0 then mix h 0 else if f <> f then mix h 1 else mix h (Int64.to_int (Int64.bits_of_float f))
      | VTuple a | VArray a -> Array.fold_left go (mix h (Array.length a)) a
      | VCon (_, t, None) -> mix h t
      | VCon (_, t, Some x) -> go (mix h t) x
      | VRecord (_, a) -> Array.fold_left go h a
      | VRef r -> go h !r
      | _ -> h
    end
  in
  (go 0 v) land 0x3FFFFFFF

let rec list_to_vec v =
  match v with
  | VCon (_, _, Some (VTuple [| h; t |])) -> h :: list_to_vec t
  | _ -> []

let nil_v = VCon (sym "[]", 0, None)
let cons_v h t = VCon (sym "::", 1, Some (VTuple [| h; t |]))
let vec_to_list l = List.fold_left (fun acc h -> cons_v h acc) nil_v (List.rev l)

(* Programa komut satırından verilen argümanlar (dosya adından sonrakiler). *)
let prog_args : string list ref = ref []

let escape_string s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\t' -> Buffer.add_string b "\\t"
      | '\r' -> Buffer.add_string b "\\r"
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

(* `M.Some` -> `Some`, `M.x` -> `x`: gösterimde modül ön eki yazılmaz *)
let base_name s =
  if String.length s > 0 && s.[0] >= 'A' && s.[0] <= 'Z' then
    match String.rindex_opt s '.' with
    | Some i -> String.sub s (i + 1) (String.length s - i - 1)
    | None -> s
  else s

let show_char c =
  match c with
  | 10 -> "'\\n'" | 9 -> "'\\t'" | 13 -> "'\\r'" | 39 -> "'\\''" | 92 -> "'\\\\'"
  | _ -> "'" ^ utf8_of_code c ^ "'"

let rec show_v atomic v =
  match v with
  | VInt n -> if n < 0 && atomic then Printf.sprintf "(%d)" n else string_of_int n
  | VFloat f ->
    if f < 0.0 && atomic then "(" ^ fmt_float f ^ ")" else fmt_float f
  | VBool b -> string_of_bool b
  | VStr s -> escape_string s
  | VChar c -> show_char c
  | VUnit -> "()"
  | VTuple vs ->
    "(" ^ String.concat ", " (List.map (show_v false) (Array.to_list vs)) ^ ")"
  | VArray vs -> "[|" ^ String.concat "; " (List.map (show_v false) (Array.to_list vs)) ^ "|]"
  | VCon (c, _, arg) -> (
    let nm = base_name (name c) in
    if nm = "[]" || nm = "::" then
      "[" ^ String.concat "; " (List.map (show_v false) (list_to_vec v)) ^ "]"
    else
      match arg with
      | None -> nm
      | Some a ->
        let s = nm ^ " " ^ show_v true a in
        if atomic then "(" ^ s ^ ")" else s)
  | VClosure _ | VBClosure _ | VPrim _ | VConFn _ -> "<fun>"
  | VExt _ -> "<cont>"
  | VRef r -> "{contents = " ^ show_v false !r ^ "}"
  | VRecord (names, vs) ->
    "{"
    ^ String.concat "; "
        (List.mapi (fun i v -> base_name (name names.(i)) ^ " = " ^ show_v false v) (Array.to_list vs))
    ^ "}"

let show_value v = show_v false v

(* ---------------------------------------------------------------- yerleşikler *)

type _ Stdlib.Effect.t += Perform_eff : (value * Obj.t) -> value Stdlib.Effect.t
let ctx_save : (unit -> Obj.t) ref = ref (fun () -> Obj.repr 0)
let ctx_fresh : (unit -> unit) ref = ref (fun () -> ())
let ctx_load : (Obj.t -> unit) ref = ref (fun _ -> ())
let apply_ref : (value -> value -> value) ref = ref (fun _ _ -> VUnit)

(* alan-yerel depo (Domain.dls_get ve set): yorumlayıcıda/VM de tek alan *)
let dls_cell : value ref = ref VUnit

let prim_defs : (string * string * int * (value array -> value)) list =
  let int2 f = fun a -> VInt (f (vint a.(0)) (vint a.(1))) in
  let flt2 f = fun a -> VFloat (f (vflt a.(0)) (vflt a.(1))) in
  let cmp ?(un = false) p =
    fun a ->
      ieee := true;
      unord := false;
      let c = (try compare_values a.(0) a.(1) with e -> ieee := false; raise e) in
      ieee := false;
      VBool (if !unord then un else p c)
  in
  [
    ("+", "int -> int -> int", 2, int2 ( + ));
    ("-", "int -> int -> int", 2, int2 ( - ));
    ("*", "int -> int -> int", 2, int2 ( * ));
    ( "/", "int -> int -> int", 2,
      fun a ->
        let d = vint a.(1) in
        if d = 0 then rt "Division_by_zero" else VInt (vint a.(0) / d) );
    ( "mod", "int -> int -> int", 2,
      fun a ->
        let d = vint a.(1) in
        if d = 0 then rt "Division_by_zero" else VInt (vint a.(0) mod d) );
    ("~-", "int -> int", 1, fun a -> VInt (- (vint a.(0))));
    ("+.", "float -> float -> float", 2, flt2 ( +. ));
    ("-.", "float -> float -> float", 2, flt2 ( -. ));
    ("*.", "float -> float -> float", 2, flt2 ( *. ));
    ("/.", "float -> float -> float", 2, flt2 ( /. ));
    ("~-.", "float -> float", 1, fun a -> VFloat (-. (vflt a.(0))));
    ("sqrt", "float -> float", 1, fun a -> VFloat (sqrt (vflt a.(0))));
    ("++", "string -> string -> string", 2, fun a -> VStr (vstr a.(0) ^ vstr a.(1)));
    ("=", "'a -> 'a -> bool", 2, cmp (fun c -> c = 0));
    ("<>", "'a -> 'a -> bool", 2, cmp ~un:true (fun c -> c <> 0));
    ("<", "'a -> 'a -> bool", 2, cmp (fun c -> c < 0));
    (">", "'a -> 'a -> bool", 2, cmp (fun c -> c > 0));
    ("<=", "'a -> 'a -> bool", 2, cmp (fun c -> c <= 0));
    (">=", "'a -> 'a -> bool", 2, cmp (fun c -> c >= 0));
    ( "compare", "'a -> 'a -> int", 2,
      fun a -> VInt (let c = compare_values a.(0) a.(1) in if c < 0 then -1 else if c > 0 then 1 else 0) );
    ("not", "bool -> bool", 1, fun a -> VBool (not (vbool a.(0))));
    ("print_string", "string -> unit", 1, fun a -> print_string (vstr a.(0)); VUnit);
    ("print_endline", "string -> unit", 1, fun a -> print_endline (vstr a.(0)); VUnit);
    ("print_int", "int -> unit", 1, fun a -> print_string (string_of_int (vint a.(0))); VUnit);
    ("print_float", "float -> unit", 1, fun a -> print_string (fmt_float (vflt a.(0))); VUnit);
    ("print_newline", "unit -> unit", 1, fun _ -> print_newline (); VUnit);
    ("string_of_int", "int -> string", 1, fun a -> VStr (string_of_int (vint a.(0))));
    ("string_of_float", "float -> string", 1, fun a -> VStr (fmt_float (vflt a.(0))));
    ( "int_of_string", "string -> int", 1,
      fun a ->
        match int_of_string_opt (String.trim (vstr a.(0))) with
        | Some n -> VInt n
        | None -> rt "Failure: int_of_string" );
    ("float_of_int", "int -> float", 1, fun a -> VFloat (float_of_int (vint a.(0))));
    ("int_of_float", "float -> int", 1, fun a -> (let f = vflt a.(0) in VInt (if f >= -4611686018427387904.0 && f < 4611686018427387904.0 then int_of_float f else 0)));
    ("Char.code", "char -> int", 1, fun a -> VInt (vchar a.(0)));
    ("Char.chr", "int -> char", 1, fun a ->
        let n = vint a.(0) in
        ignore (utf8_of_code n);
        VChar n);
    ("Char.to_string", "char -> string", 1, fun a -> VStr (utf8_of_code (vchar a.(0))));
    ("print_char", "char -> unit", 1, fun a -> print_string (utf8_of_code (vchar a.(0))); VUnit);
    ( "String.get", "string -> int -> char", 2,
      fun a ->
        let s = vstr a.(0) and i = vint a.(1) in
        if is_ascii s then begin
          if i < 0 || i >= String.length s then rt "Invalid_argument: index out of bounds"
          else VChar (Char.code (String.unsafe_get s i))
        end
        else if i < 0 || i >= utf8_length s then rt "Invalid_argument: index out of bounds"
        else begin
          let sub = utf8_sub s i 1 in
          VChar (Uchar.to_int (Uchar.utf_decode_uchar (String.get_utf_8_uchar sub 0)))
        end );
    ( "String.make", "int -> char -> string", 2,
      fun a ->
        let n = vint a.(0) in
        if n < 0 then rt "Invalid_argument: String.make"
        else begin
          let one = utf8_of_code (vchar a.(1)) in
          VStr (String.concat "" (List.init n (fun _ -> one)))
        end );
    ("String.length", "string -> int", 1, fun a -> VInt (utf8_length (vstr a.(0))));
    ( "String.sub", "string -> int -> int -> string", 3,
      fun a -> VStr (utf8_sub (vstr a.(0)) (vint a.(1)) (vint a.(2))) );
    ( "String.concat", "string -> string list -> string", 2,
      fun a ->
        VStr (String.concat (vstr a.(0)) (List.map vstr (list_to_vec a.(1)))) );
    ( "float_of_string", "string -> float", 1,
      fun a ->
        match float_of_string_opt (String.trim (vstr a.(0))) with
        | Some f -> VFloat f
        | None -> rt "Failure: float_of_string" );
    ( "read_file", "string -> string", 1,
      fun a ->
        try
          let ic = open_in_bin (vstr a.(0)) in
          let n = in_channel_length ic in
          let s = really_input_string ic n in
          close_in ic;
          VStr s
        with Sys_error m -> rt ("Failure: " ^ m) );
    ( "Sys.args", "unit -> string list", 1,
      fun _ -> vec_to_list (List.map (fun s -> VStr s) !prog_args) );
    ( "String.to_list", "string -> char list", 1,
      fun a ->
        let s = vstr a.(0) in
        let acc = ref [] in
        let i = ref 0 in
        let n = String.length s in
        while !i < n do
          let d = String.get_utf_8_uchar s !i in
          acc := VChar (Uchar.to_int (Uchar.utf_decode_uchar d)) :: !acc;
          i := !i + Uchar.utf_decode_length d
        done;
        vec_to_list (List.rev !acc) );
    ( "String.of_list", "char list -> string", 1,
      fun a ->
        let b = Buffer.create 64 in
        List.iter (fun c -> Buffer.add_string b (utf8_of_code (vchar c))) (list_to_vec a.(0));
        VStr (Buffer.contents b) );
    ("ref", "'a -> 'a ref", 1, fun a -> VRef (ref a.(0)));
    ("!", "'a ref -> 'a", 1, fun a -> match a.(0) with VRef r -> !r | _ -> rt "iç hata: ref bekleniyordu");
    ( ":=", "'a ref -> 'a -> unit", 2,
      fun a ->
        match a.(0) with
        | VRef r -> r := a.(1); VUnit
        | _ -> rt "iç hata: ref bekleniyordu" );
    ("raise", "exn -> 'a", 1, fun a -> raise (Atac_raise a.(0)));
    ("failwith", "string -> 'a", 1, fun a -> rt ("Failure: " ^ vstr a.(0)));
    ( "exit", "int -> 'a", 1,
      fun a -> flush stdout; exit (vint a.(0)) );
    ( "write_file", "string -> string -> unit", 2,
      fun a ->
        try
          let oc = open_out_bin (vstr a.(0)) in
          output_string oc (vstr a.(1));
          close_out oc;
          VUnit
        with Sys_error m -> rt ("Failure: " ^ m) );
    ( "Obj.magic", "'a -> 'b", 1, fun a -> a.(0) );
    ( "Sys.command", "string -> int", 1,
      fun a -> flush stdout; VInt (Sys.command (vstr a.(0))) );
    ("floor", "float -> float", 1, fun a -> VFloat (floor (vflt a.(0))));
    ("ceil", "float -> float", 1, fun a -> VFloat (ceil (vflt a.(0))));
    ("sin", "float -> float", 1, fun a -> VFloat (sin (vflt a.(0))));
    ("cos", "float -> float", 1, fun a -> VFloat (cos (vflt a.(0))));
    ("tan", "float -> float", 1, fun a -> VFloat (tan (vflt a.(0))));
    ("atan", "float -> float", 1, fun a -> VFloat (atan (vflt a.(0))));
    ("atan2", "float -> float -> float", 2, flt2 atan2);
    ("exp", "float -> float", 1, fun a -> VFloat (exp (vflt a.(0))));
    ("log", "float -> float", 1, fun a -> VFloat (log (vflt a.(0))));
    ("**", "float -> float -> float", 2, flt2 ( ** ));
    ("land", "int -> int -> int", 2, fun a -> VInt (vint a.(0) land vint a.(1)));
    ("lor", "int -> int -> int", 2, fun a -> VInt (vint a.(0) lor vint a.(1)));
    ("lxor", "int -> int -> int", 2, fun a -> VInt (vint a.(0) lxor vint a.(1)));
    (* kayma sayısı 0..62 dışındaysa: lsl/lsr 0, asr işaret (her gerçeklemede aynı) *)
    ("lsl", "int -> int -> int", 2, fun a -> let n = vint a.(1) in VInt (if n < 0 || n > 62 then 0 else vint a.(0) lsl n));
    ("lsr", "int -> int -> int", 2, fun a -> let n = vint a.(1) in VInt (if n < 0 || n > 62 then 0 else vint a.(0) lsr n));
    ("asr", "int -> int -> int", 2,
      fun a -> let n = vint a.(1) and x = vint a.(0) in VInt (if n < 0 || n > 62 then (if x < 0 then -1 else 0) else x asr n));
    ( "input_line_raw", "unit -> string", 1,
      fun _ ->
        flush stdout;
        let b = Buffer.create 80 in
        (try
           let go = ref true in
           while !go do
             let c = input_char stdin in
             Buffer.add_char b c;
             if c = '\n' then go := false
           done
         with End_of_file -> ());
        VStr (Buffer.contents b) );
    ( "Array.make", "int -> 'a -> 'a array", 2,
      fun a ->
        let n = vint a.(0) in
        if n < 0 then rt "Invalid_argument: Array.make" else VArray (Array.make n a.(1)) );
    ( "Array.length", "'a array -> int", 1,
      fun a -> match a.(0) with VArray x -> VInt (Array.length x) | _ -> rt "iç hata: dizi bekleniyordu" );
    ( "Array.get", "'a array -> int -> 'a", 2,
      fun a ->
        match a.(0) with
        | VArray x ->
          let i = vint a.(1) in
          if i < 0 || i >= Array.length x then rt "Invalid_argument: index out of bounds" else x.(i)
        | _ -> rt "iç hata: dizi bekleniyordu" );
    ( "Array.set", "'a array -> int -> 'a -> unit", 3,
      fun a ->
        match a.(0) with
        | VArray x ->
          let i = vint a.(1) in
          if i < 0 || i >= Array.length x then rt "Invalid_argument: index out of bounds"
          else begin x.(i) <- a.(2); VUnit end
        | _ -> rt "iç hata: dizi bekleniyordu" );
    ("Hashtbl.hash", "'a -> int", 1, fun a -> VInt (hash_value a.(0)));
    (* Printf biçim belirtimleri (ayrıştırıcıdan gelir: %[bayraklar][genişlik][.duyarlık]d|u|x|X|o ve f|e|E|g|G) *)
    ( "Printf.format_int", "string -> int -> string", 2,
      fun a ->
        let spec = vstr a.(0) in
        (try VStr (Printf.sprintf (Scanf.format_from_string spec "%d") (vint a.(1)))
         with _ -> rt "Invalid_argument: Printf.format_int") );
    ( "Printf.format_float", "string -> float -> string", 2,
      fun a ->
        let spec = vstr a.(0) in
        (try VStr (Printf.sprintf (Scanf.format_from_string spec "%f") (vflt a.(1)))
         with _ -> rt "Invalid_argument: Printf.format_float") );
    ("String.byte_length", "string -> int", 1, fun a -> VInt (String.length (vstr a.(0))));
    ("prerr_string", "string -> unit", 1, fun a -> flush stdout; prerr_string (vstr a.(0)); flush stderr; VUnit);
    ("Sys.time", "unit -> float", 1, fun _ -> VFloat (Sys.time ()));
    ( "Sys.getenv_list", "string -> string list", 1,
      fun a -> vec_to_list (match Sys.getenv_opt (vstr a.(0)) with Some v -> [ VStr v ] | None -> []) );
    ("Tty.isatty", "unit -> bool", 1, fun _ -> VBool (Unix.isatty Unix.stdin));
    ( "Tty.raw", "bool -> unit", 1,
      fun a ->
        (match vbool a.(0) with
         | true ->
           (try
              if !tty_saved = None then tty_saved := Some (Unix.tcgetattr Unix.stdin);
              (match !tty_saved with
               | Some t ->
                 Unix.tcsetattr Unix.stdin Unix.TCSANOW
                   { t with Unix.c_icanon = false; c_echo = false; c_isig = false; c_vmin = 1; c_vtime = 0 }
               | None -> ())
            with Unix.Unix_error _ -> ())
         | false -> (
           match !tty_saved with
           | Some t -> (try Unix.tcsetattr Unix.stdin Unix.TCSANOW t with Unix.Unix_error _ -> ())
           | None -> ()));
        VUnit );
    ( "Tty.read_byte", "unit -> int", 1,
      fun _ ->
        flush stdout;
        let b = Bytes.create 1 in
        let rec go () =
          match Unix.read Unix.stdin b 0 1 with
          | 1 -> VInt (Char.code (Bytes.get b 0))
          | _ -> VInt (-1)
          | exception Unix.Unix_error (Unix.EINTR, _, _) -> go ()
          | exception Unix.Unix_error _ -> VInt (-1)
        in
        go () );
    ( "Tty.byte_ready", "int -> bool", 1,
      fun a ->
        match Unix.select [ Unix.stdin ] [] [] (float_of_int (vint a.(0)) /. 1000.0) with
        | [], _, _ -> VBool false
        | _ -> VBool true
        | exception Unix.Unix_error _ -> VBool false );
    ( "Tty.width", "unit -> int", 1,
      fun _ ->
        try
          let ic = Unix.open_process_in "stty size 2>/dev/null" in
          let l = try input_line ic with End_of_file -> "" in
          ignore (Unix.close_process_in ic);
          match String.split_on_char ' ' l with [ _; c ] -> VInt (max 20 (int_of_string c)) | _ -> VInt 80
        with _ -> VInt 80 );
    ( "Sys.time_of_day", "unit -> int", 1,
      fun _ ->
        let t = Unix.localtime (Unix.time ()) in
        VInt ((t.Unix.tm_hour * 3600) + (t.Unix.tm_min * 60) + t.Unix.tm_sec) );
    ( "Effect.run_raw", "(unit -> 'a) -> ('a -> 'r) -> ('p * 'k -> 'r) -> 'r", 3,
      fun a ->
        let body = a.(0) and retc = a.(1) and h = a.(2) in
        (* cell: `run_raw`/`continue_raw` çağıranın bağlamı (işleyici bitince buraya dönülür) *)
        let outer = !ctx_save () in
        let guard f =
          try f () with e -> !ctx_load outer; raise e
        in
        let r =
          guard (fun () ->
            Stdlib.Effect.Deep.match_with
              (fun () -> !ctx_fresh (); !apply_ref body VUnit)
              ()
              { Stdlib.Effect.Deep.retc = (fun v -> !ctx_fresh (); !apply_ref retc v);
                exnc = (fun e -> raise e);
                effc =
                  (fun (type b) (e : b Stdlib.Effect.t) ->
                    match e with
                    | Perform_eff (payload, fctx) ->
                      Some
                        (fun (k : (b, value) Stdlib.Effect.Deep.continuation) ->
                          !ctx_fresh ();
                          !apply_ref h (VTuple [| payload; VExt (Obj.repr (k, fctx)) |]))
                    | _ -> None) })
        in
        !ctx_load outer;
        r );
    ( "Effect.perform_raw", "'p -> 'a", 1,
      fun a ->
        let fctx = !ctx_save () in
        try Stdlib.Effect.perform (Perform_eff (a.(0), fctx))
        with Stdlib.Effect.Unhandled _ -> rt "Failure: Effect.Unhandled" );
    ( "Effect.continue_raw", "'k -> int -> 'a -> 'r", 3,
      fun a ->
        match a.(0) with
        | VExt o -> (
          let (k, fctx) : (value, value) Stdlib.Effect.Deep.continuation * Obj.t = Obj.obj o in
          let mine = !ctx_save () in
          !ctx_load fctx;
          let r =
            try
              match a.(1) with
              | VInt 0 -> Stdlib.Effect.Deep.continue k a.(2)
              | _ -> Stdlib.Effect.Deep.discontinue k (Atac_raise a.(2))
            with
            | Stdlib.Effect.Continuation_already_resumed ->
              !ctx_load mine;
              rt "Failure: Effect.Continuation_already_resumed"
            | e -> !ctx_load mine; raise e
          in
          !ctx_load mine;
          r)
        | _ -> rt "iç hata: süreklilik bekleniyordu" );
    (* Çok alanlı yerel kodun yerleşikleri; yorumlayıcıda/VM de alan yok (Domain.native = 0: prelude yeşil iş parçacığına düşer) *)
    ("Domain.native", "unit -> int", 1, fun _ -> VInt 0);
    ("Domain.spawn_raw", "(unit -> 'a) -> int", 1, fun _ -> rt "Failure: Domain.spawn_raw: yalnızca yerel kodda");
    ("Domain.poll_raw", "int -> bool", 1, fun _ -> VBool true);
    ("Domain.take_raw", "int -> 'a", 1, fun _ -> rt "Failure: Domain.take_raw: yalnızca yerel kodda");
    ("Domain.relax_raw", "int -> unit", 1, fun _ -> VUnit);
    ( "Domain.dls_get", "unit -> 'a list", 1,
      fun _ -> match !dls_cell with VUnit -> vec_to_list [] | v -> v );
    ("Domain.dls_set", "'a list -> unit", 1, fun a -> dls_cell := a.(0); VUnit);
    ( "Atomic.load_raw", "'a ref -> 'a", 1,
      fun a -> match a.(0) with VRef r -> !r | _ -> rt "iç hata: ref bekleniyordu" );
    ( "Atomic.store_raw", "'a ref -> 'a -> unit", 2,
      fun a -> match a.(0) with VRef r -> r := a.(1); VUnit | _ -> rt "iç hata: ref bekleniyordu" );
    ( "Atomic.cas_raw", "'a ref -> 'a -> 'a -> bool", 3,
      fun a ->
        match a.(0) with
        | VRef r -> if compare_values !r a.(1) = 0 then (r := a.(2); VBool true) else VBool false
        | _ -> rt "iç hata: ref bekleniyordu" );
  ]

(* ---------------------------------------------------------------- eşleştirme *)

let rec match_pat (p : kpat) (v : value) (slots : value array) : bool =
  match (p, v) with
  | KPWild, _ -> true
  | KPVar k, _ -> slots.(k) <- v; true
  | KPInt n, VInt m -> n = m
  | KPStr s, VStr t -> s = t
  | KPChar a, VChar b -> a = b
  | KPCharRange (a, z), VChar b -> a <= b && b <= z
  | KPBool a, VBool b -> a = b
  | KPUnit, VUnit -> true
  | KPTuple ps, VTuple vs -> match_list ps vs 0 slots
  | KPCon (_, tag, ap), VCon (_, t, av) -> (
    tag = t
    &&
    match (ap, av) with
    | None, None -> true
    | Some p, Some v -> match_pat p v slots
    | _ -> false)
  | KPRecord fs, VRecord (_, vs) -> List.for_all (fun (i, p) -> match_pat p vs.(i) slots) fs
  | KPAs (p, k), _ -> slots.(k) <- v; match_pat p v slots
  | KPOr (l, r), _ -> match_pat l v slots || match_pat r v slots
  | _ -> false

and match_list ps vs i slots =
  match ps with
  | [] -> true
  | p :: rest -> match_pat p vs.(i) slots && match_list rest vs (i + 1) slots

let push_slots env slots =
  let r = ref env in
  Array.iter (fun v -> r := v :: !r) slots;
  !r

(* ---------------------------------------------------------------- değerlendirme *)

(* Yerleşiklerin Runtime_error ile bildirdiği hataları yakalanabilir `exn` değerine çevirir. *)
let exn_of_runtime (m : string) : value option =
  let mkc nm arg =
    match Hashtbl.find_opt ctors (sym nm) with
    | Some (tag, _) -> Some (VCon (sym nm, tag, arg))
    | None -> None
  in
  let strip pre =
    let lp = String.length pre in
    if String.length m >= lp && String.sub m 0 lp = pre then
      Some (String.sub m lp (String.length m - lp))
    else None
  in
  if m = "Division_by_zero" then mkc "Division_by_zero" None
  else
    match strip "Failure: " with
    | Some s -> mkc "Failure" (Some (VStr s))
    | None -> (
      match strip "Invalid_argument: " with
      | Some s -> mkc "Invalid_argument" (Some (VStr s))
      | None -> (
        match strip "Match_failure: " with
        | Some s -> mkc "Match_failure" (Some (VStr s))
        | None -> None))

let rec nth env i =
  match env with
  | x :: r -> if i = 0 then x else nth r (i - 1)
  | [] -> rt "iç hata: yerel indeks ortam dışında"

let rec eval (env : value list) (e : kexpr) : value =
  match e with
  | KConst v -> v
  | KLocal i -> nth env i
  | KGlobal s -> (!globals).(s)
  | KCon0 (c, t) -> VCon (c, t, None)
  | KConFn (c, t) -> VConFn (c, t)
  | KConApp (c, t, a) -> VCon (c, t, Some (eval env a))
  | KTuple es -> VTuple (Array.map (eval env) es)
  | KFun b -> VClosure { body = b; cenv = env }
  | KApp (f, a) ->
    let fv = eval env f in
    let av = eval env a in
    apply fv av
  | KPrim1 (p, a) -> p.fn [| eval env a |]
  | KPrim2 (p, a, b) ->
    let v1 = eval env a in
    let v2 = eval env b in
    p.fn [| v1; v2 |]
  | KLet (e1, e2) ->
    let v = eval env e1 in
    eval (v :: env) e2
  | KLetRec (rhs, body) -> eval (make_rec env rhs) body
  | KIf (c, t, f) -> (
    match eval env c with VBool true -> eval env t | _ -> eval env f)
  | KMatch (s, arms, msg) ->
    let v = eval env s in
    eval_arms env v arms msg
  | KSeq (a, b) ->
    ignore (eval env a);
    eval env b
  | KRecord (names, es) -> VRecord (names, Array.map (eval env) es)
  | KField (r, i) -> (
    match eval env r with VRecord (_, a) -> a.(i) | _ -> rt "iç hata: kayıt bekleniyordu")
  | KSetField (r, i, v) -> (
    let rv = eval env r in
    let vv = eval env v in
    match rv with
    | VRecord (_, a) -> a.(i) <- vv; VUnit
    | _ -> rt "iç hata: kayıt bekleniyordu")
  | KWith (r, fs) -> (
    match eval env r with
    | VRecord (names, a) ->
      let a' = Array.copy a in
      List.iter (fun (i, x) -> a'.(i) <- eval env x) fs;
      VRecord (names, a')
    | _ -> rt "iç hata: kayıt bekleniyordu")
  | KTry (b, arms) -> (
    match eval env b with
    | v -> v
    | exception Atac_raise x -> eval_arms ~reraise:(Atac_raise x) env x arms ""
    | exception Runtime_error m -> (
      match exn_of_runtime m with
      | Some x -> eval_arms ~reraise:(Runtime_error m) env x arms ""
      | None -> raise (Runtime_error m)))

and apply fv av =
  match fv with
  | VClosure c -> eval (av :: c.cenv) c.body
  | VPrim (p, args) ->
    let args = av :: args in
    if List.length args = p.arity then p.fn (Array.of_list (List.rev args))
    else VPrim (p, args)
  | VConFn (c, tag) -> VCon (c, tag, Some av)
  | _ -> rt "iç hata: fonksiyon olmayan değer uygulandı"

and eval_arms ?reraise env v arms msg =
  match arms with
  | [] -> (match reraise with Some ex -> raise ex | None -> rt msg)
  | a :: rest ->
    let slots = if a.nvars = 0 then [||] else Array.make a.nvars VUnit in
    if match_pat a.kpat v slots then begin
      let env' = push_slots env slots in
      match a.kguard with
      | None -> eval env' a.kbody
      | Some g -> (
        match eval env' g with
        | VBool true -> eval env' a.kbody
        | _ -> eval_arms ?reraise env v rest msg)
    end
    else eval_arms ?reraise env v rest msg

(* Yerel `let rec`: kapanışlar önce boş ortamla yaratılır, sonra kendilerini
   da içeren ortama bağlanır. *)
and make_rec env rhs =
  let clos =
    List.map
      (function
        | KFun b -> { body = b; cenv = [] }
        | _ -> rt "iç hata: let rec sağ tarafı fonksiyon değil")
      rhs
  in
  let env' = List.fold_left (fun e c -> VClosure c :: e) env clos in
  List.iter (fun c -> c.cenv <- env') clos;
  env'

let () = apply_ref := apply

(* ---------------------------------------------------------------- üst düzey *)

type item_value =
  | Vals of (sym * value) list
  | VExpr of value
  | VType

let run_item (item : kitem) : item_value =
  match item with
  | KIExpr e -> VExpr (eval [] e)
  | KILet (e, p, n, binds) ->
    let v = eval [] e in
    let slots = Array.make n VUnit in
    if not (match_pat p v slots) then
      rt "Match_failure: let deseni değerle eşleşmedi";
    Vals
      (List.mapi
         (fun i (x, g) ->
           (!globals).(g) <- slots.(i);
           (x, slots.(i)))
         binds)
  | KILetRec binds ->
    List.iter
      (fun (_, g, f) ->
        match f with
        | KFun b -> (!globals).(g) <- VClosure { body = b; cenv = [] }
        | _ -> rt "iç hata: let rec sağ tarafı fonksiyon değil")
      binds;
    Vals (List.map (fun (x, g, _) -> (x, (!globals).(g))) binds)
  | KIType _ | KIException _ -> VType
