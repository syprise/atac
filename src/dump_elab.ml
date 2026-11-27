(* elab dökümü: bootstrap karşılaştırması için. Gerçek akışı taklit eder: yerleşik modüller kaydedilir,
   prelude elabore edilir, sonra hedef dosya aynı ortamla elabore edilir; yalnızca hedefin çıktısı dökülür. *)
open Syntax

let run (src : string) : string =
  Modules.register_prim_modules (List.map (fun (n, _, _, _) -> n) Eval.prim_defs);
  (try ignore (Modules.elab_program (Parser.parse_program Prelude_src.source))
   with Syntax_error (m, p) | Compile_error (m, p) ->
     failwith (Printf.sprintf "prelude: %d:%d %s" p.line p.col m));
  try
    let items = Parser.parse_program src in
    let out = Modules.elab_program items in
    String.concat "" (List.map (fun it -> Astdump.item it ^ "\n") out)
  with
  | Syntax_error (m, p) -> Printf.sprintf "ERROR %d:%d %s\n" p.line p.col m
  | Compile_error (m, p) -> Printf.sprintf "ERROR %d:%d %s\n" p.line p.col m
