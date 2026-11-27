(* exhaust dökümü: prelude + hedef dosya, main.ml `run` akışıyla yüklenir; her öğe için
   Exhaust.check_item uyarıları `WARN satır:sütun mesaj` satırları olarak yazılır.
   Hata: `ERROR satır:sütun mesaj`. *)

open Syntax


let load_prelude () =
  let ts = Types.create () in
  List.iter
    (fun (n, sg, _, _) -> Types.add_builtin ts n sg)
    Eval.prim_defs;
  Modules.register_prim_modules (List.map (fun (n, _, _, _) -> n) Eval.prim_defs);
  let items = Modules.elab_program (Parser.parse_program Prelude_src.source) in
  List.iter (fun it -> ignore (Types.check_item ts it)) items;
  ts

let run (src : string) : string =
  let ts = load_prelude () in
  let b = Buffer.create 256 in
  let err (p : pos) m = Buffer.add_string b (Printf.sprintf "ERROR %d:%d %s\n" p.line p.col m) in
  (try
     let items = Parser.parse_program src in
     let items = Modules.elab_program items in
     List.iter
       (fun item ->
         ignore (Types.check_item ts item);
         List.iter
           (fun ((p : pos), m) -> Buffer.add_string b (Printf.sprintf "WARN %d:%d %s\n" p.line p.col m))
           (Exhaust.check_item ts item))
       items
   with
   | Syntax_error (m, p) | Type_error (m, p) | Compile_error (m, p) -> err p m);
  Buffer.contents b
