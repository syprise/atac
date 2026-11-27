(* types dökümü: bootstrap karşılaştırması için.
   Biçim (main.ml'in yankısına benzer, değerler olmadan):
     val x : 'a -> 'a        - : int        type t        exception E
   Hata (ilk hatada durulur): ERROR satır:sütun <tür> mesaj   (tür: Sözdizimi hatası | Modül hatası | Tip hatası)
   Başlangıç ortamı main.ml ile aynıdır: yerleşik imzalar (Types.add_builtin) + prelude. *)

open Syntax

let q s = "\"" ^ Lexer.dump_escape s ^ "\""

(* ---- başlangıç durumu ---- *)

let load_prelude () =
  let ts = Types.create () in
  List.iter (fun (n, sg, _, _) -> Types.add_builtin ts n sg) Eval.prim_defs;
  Modules.register_prim_modules (List.map (fun (n, _, _, _) -> n) Eval.prim_defs);
  (match Modules.elab_program (Parser.parse_program Prelude_src.source) with
   | items -> List.iter (fun it -> ignore (Types.check_item ts it)) items);
  ts

(* ---- dökümler ---- *)

let run (src : string) : string =
  begin
    let ts = load_prelude () in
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
               match Types.check_item ts item with
               | exception Type_error (m, p) ->
                 err "Tip hatası" m p;
                 raise Exit
               | Types.Values schemes ->
                 List.iter
                   (fun (x, s) ->
                     if not (String.contains (name x) '%') then
                       Printf.bprintf b "val %s : %s\n" (name x) (Types.show_scheme s))
                   schemes
               | Types.ExprT t ->
                 Printf.bprintf b "- : %s\n" (Types.show_type (Types.new_namer ()) t)
               | Types.TypeDecl n ->
                 if not (String.contains n '%') then Printf.bprintf b "type %s\n" n
               | Types.ExnDecl n -> Printf.bprintf b "exception %s\n" n
               | Types.NoPrint -> ())
             items
         with Exit -> ())));
    Buffer.contents b
  end
