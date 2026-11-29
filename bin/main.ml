(* Atac: komut satırı, REPL ve oturum yönetimi. *)

open Atac

let ts = Types.create ()

let report src (pos : Syntax.pos) kind msg =
  flush stdout;
  Printf.eprintf "%s (satır %d, sütun %d): %s\n" kind pos.line pos.col msg;
  (match List.nth_opt (String.split_on_char '\n' src) (pos.line - 1) with
   | Some line ->
     Printf.eprintf "  %s\n  %s^\n" line (String.make (max 0 (pos.col - 1)) ' ')
   | None -> ());
  flush stderr

exception Abort

(* Kaynağı çalıştırır. [echo] açıksa REPL gibi `val x : t = v` yazar. *)
let dump_kernel = ref false
let dump_bytecode = ref false
let use_vm = ref true

let run src ~echo ~quiet : bool =
  match Parser.parse_program src with
  | exception Syntax.Syntax_error (m, p) ->
    report src p "Sözdizimi hatası" m;
    false
  | items -> (
    match Modules.elab_program items with
    | exception Syntax.Compile_error (m, p) ->
      report src p "Modül hatası" m;
      false
    | items -> (
    try
      List.iter
        (fun item ->
          (* REPL: ifade değeri `it` adıyla saklanır (sonraki girdilerde kullanılabilir) *)
          let was_expr = (match item with Syntax.IExpr _ -> echo | _ -> false) in
          let item =
            match item with
            | Syntax.IExpr e when echo -> Syntax.ILet (Syntax.PVar (Syntax.sym "it"), e)
            | _ -> item
          in
          let ty =
            try Types.check_item ts item
            with Syntax.Type_error (m, p) ->
              report src p "Tip hatası" m;
              raise Abort
          in
          if not quiet then
            List.iter
              (fun (p, m) -> report src p "Uyarı" m)
              (Exhaust.check_item ts item);
          let kitem =
            try Desugar.desugar_item item
            with Syntax.Compile_error (m, p) ->
              report src p "Derleme hatası" m;
              raise Abort
          in
          if !dump_kernel && not quiet then
            print_endline (Kernel.show_item kitem);
          if !dump_bytecode && not quiet then begin
            match kitem with
            | Kernel.KIExpr e | Kernel.KILet (e, _, _, _) ->
              print_string (Bytecode.pp_code (Bytecode.compile_toplevel e))
            | Kernel.KILetRec bs ->
              List.iter
                (fun (x, _, e) ->
                  Printf.printf "; %s\n" (Syntax.name x);
                  print_string (Bytecode.pp_code (Bytecode.compile_toplevel e)))
                bs
            | _ -> ()
          end;
          let value =
            try (if !use_vm then Vm.run_item kitem else Eval.run_item kitem) with
            | Syntax.Runtime_error m ->
              flush stdout;
              prerr_endline ("Çalışma zamanı hatası: " ^ m);
              raise Abort
            | Kernel.Atac_raise v ->
              flush stdout;
              prerr_endline
                ("Çalışma zamanı hatası: yakalanmamış istisna " ^ Eval.show_value v);
              raise Abort
            | Stack_overflow ->
              flush stdout;
              prerr_endline
                "Çalışma zamanı hatası: Stack_overflow: özyineleme çok derin";
              raise Abort
          in
          if echo then
            match (ty, value) with
            | Types.Values schemes, Eval.Vals vals ->
              List.iter
                (fun (x, s) ->
                  match List.assoc_opt x vals with
                  | Some v when was_expr && Syntax.name x = "it" ->
                    Printf.printf "- : %s = %s\n" (Types.show_scheme s) (Eval.show_value v)
                  | Some v when not (String.contains (Syntax.name x) '%') ->
                    Printf.printf "val %s : %s = %s\n" (Syntax.name x)
                      (Types.show_scheme s) (Eval.show_value v)
                  | _ -> ())
                schemes
            | Types.ExprT t, Eval.VExpr v ->
              Printf.printf "- : %s = %s\n"
                (Types.show_type (Types.new_namer ()) t)
                (Eval.show_value v)
            | Types.TypeDecl n, _ ->
              if not (String.contains n '%') then Printf.printf "type %s\n" n
            | Types.ExnDecl n, _ -> Printf.printf "exception %s\n" n
            | _ -> ())
        items;
      true
    with Abort -> false))

let repl () =
  let tty = Unix.isatty Unix.stdin in
  if tty then print_endline "Atac 0.1 (OCaml) — çıkmak için Ctrl-D. Girdiyi `;;` ile bitirin.";
  let buf = Buffer.create 256 in
  let ends_with_semisemi s =
    let s = String.trim s in
    let n = String.length s in
    n >= 2 && String.sub s (n - 2) 2 = ";;"
  in
  let fin = ref false in
  while not !fin do
    if tty then begin
      print_string (if Buffer.length buf = 0 then "atac> " else "  ... ");
      flush stdout
    end;
    match input_line stdin with
    | exception End_of_file -> fin := true
    | line ->
      Buffer.add_string buf line;
      Buffer.add_char buf '\n';
      if ends_with_semisemi (Buffer.contents buf) then begin
        ignore (run (Buffer.contents buf) ~echo:true ~quiet:false);
        Buffer.clear buf
      end
  done;
  if String.trim (Buffer.contents buf) <> "" then
    ignore (run (Buffer.contents buf) ~echo:true ~quiet:false)

let read_file_raw path =
  let ic = open_in_bin path in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

let read_file = read_file_raw

(* Çok dosyalı program: kaynakta geçen büyük harfle başlayan bir ad (prelude'de/kaynakta tanımlı değil) için yanında
   `ad.ata` (ve varsa `ad.mli` imzası) bulunursa, `module Ad : Sig = struct ... end` olarak kaynağın başına (satır
   sayısı değişmeden, tek satırda) eklenir; bağımlılıklar önce gelir. *)
let is_idc c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_' || c = '\''

(* dizgi sabitleri ve (iç içe) yorumlar boşlukla değiştirilir *)
let strip_strings_comments s =
  let n = String.length s in
  let b = Bytes.of_string s in
  let i = ref 0 in
  let blank j = if Bytes.get b j <> '\n' then Bytes.set b j ' ' in
  while !i < n do
    if s.[!i] = '"' then begin
      blank !i; incr i;
      while !i < n && s.[!i] <> '"' do (if s.[!i] = '\\' && !i + 1 < n then (blank !i; incr i)); blank !i; incr i done;
      if !i < n then (blank !i; incr i)
    end
    else if s.[!i] = '(' && !i + 1 < n && s.[!i + 1] = '*' then begin
      let d = ref 1 in
      blank !i; blank (!i + 1); i := !i + 2;
      while !d > 0 && !i < n do
        if s.[!i] = '(' && !i + 1 < n && s.[!i + 1] = '*' then (incr d; blank !i; blank (!i + 1); i := !i + 2)
        else if s.[!i] = '*' && !i + 1 < n && s.[!i + 1] = ')' then (decr d; blank !i; blank (!i + 1); i := !i + 2)
        else (blank !i; incr i)
      done
    end
    else if s.[!i] = '\'' && !i + 2 < n && s.[!i + 2] = '\'' then i := !i + 3
    else incr i
  done;
  Bytes.to_string b

let cap_words s0 =
  let s = strip_strings_comments s0 in
  let n = String.length s in
  let acc = ref [] in
  let i = ref 0 in
  while !i < n do
    if s.[!i] >= 'A' && s.[!i] <= 'Z' && (!i = 0 || not (is_idc s.[!i - 1])) then begin
      let j = ref !i in
      while !j < n && is_idc s.[!j] do incr j done;
      let w = String.sub s !i (!j - !i) in
      (* modül başvurusu: `Ad.` ya da `open Ad` / `include Ad` *)
      let k = ref (!i - 1) in
      while !k >= 0 && (s.[!k] = ' ' || s.[!k] = '\n' || s.[!k] = '\t') do decr k done;
      let e = !k + 1 in
      let ends_with kw = e >= String.length kw && String.sub s (e - String.length kw) (String.length kw) = kw
        && (e - String.length kw = 0 || not (is_idc s.[e - String.length kw - 1])) in
      let is_ref = (!j < n && s.[!j] = '.') || ends_with "open" || ends_with "include" in
      if is_ref && not (List.mem w !acc) then acc := w :: !acc;
      i := !j
    end
    else incr i
  done;
  List.rev !acc

let defined_in text n =
  let pat = "module " ^ n in
  let lp = String.length pat and lt = String.length text in
  let rec go i =
    if i + lp > lt then false
    else if String.sub text i lp = pat && (i + lp = lt || not (is_idc text.[i + lp])) then true
    else go (i + 1)
  in
  go 0

let rec expand_modules dir src seen =
  let decls = Buffer.create 256 in
  List.iter
    (fun n ->
      let base = String.uncapitalize_ascii n in
      let f = Filename.concat dir (base ^ ".ata") in
      if (not (List.mem n !seen)) && Sys.file_exists f && (not (defined_in Prelude_src.source n)) && not (defined_in src n) then begin
        if true then begin
          seen := n :: !seen;
          let ml = read_file_raw f in
          let dep = expand_modules dir ml seen in
          let one s = String.map (fun c -> if c = '\n' || c = '\r' then ' ' else c) s in
          let mli = Filename.concat dir (base ^ ".mli") in
          Buffer.add_string decls dep;
          if Sys.file_exists mli then
            Buffer.add_string decls
              (Printf.sprintf " module type Sig_of_%s = sig %s end module %s : Sig_of_%s = struct %s end " n
                 (one (read_file_raw mli)) n n (one ml))
          else Buffer.add_string decls (Printf.sprintf " module %s = struct %s end " n (one ml))
        end
      end)
    (cap_words src);
  Buffer.contents decls

let read_program path =
  let src = read_file_raw path in
  let d = expand_modules (Filename.dirname path) src (ref []) in
  if d = "" then src else d ^ " " ^ src

(* ------------------------------------------------------------ etkileşimli (utop benzeri) REPL *)

let repl_keywords =
  [ "let"; "rec"; "in"; "fun"; "function"; "match"; "with"; "if"; "then"; "else"; "type"; "of"; "and";
    "true"; "false"; "try"; "exception"; "module"; "struct"; "sig"; "open"; "val"; "include"; "as";
    "when"; "begin"; "end"; "while"; "for"; "to"; "downto"; "do"; "done"; "assert"; "lazy" ]

let completions word =
  let names = Hashtbl.create 256 in
  let add n = if not (String.contains n '%') then Hashtbl.replace names n () in
  List.iter (fun (s, _) -> add (Syntax.name s)) ts.Types.env;
  Hashtbl.iter (fun k _ -> add k) Modules.registry;
  List.iter add repl_keywords;
  let qualified = String.contains word '.' in
  let wl = String.length word in
  Hashtbl.fold
    (fun n () acc ->
      if String.length n >= wl && String.sub n 0 wl = word && (qualified || not (String.contains n '.'))
      then n :: acc
      else acc)
    names []
  |> List.sort compare

(* Girdi bitmiş mi? Ayrıştırıcı dosya sonunda takılıyorsa eksiktir. *)
let contains_sub m sub =
  let n = String.length sub and l = String.length m in
  let rec go i = i + n <= l && (String.sub m i n = sub || go (i + 1)) in
  go 0

let incomplete src =
  match Parser.parse_program src with
  | exception Syntax.Syntax_error (m, _) ->
    contains_sub m "dosya sonu" || contains_sub m "kapatılmamış"
  | _ -> false

let starts_with_arm src =
  List.exists
    (fun l -> let l = String.trim l in String.length l > 0 && l.[0] = '|')
    (String.split_on_char '\n' src)

let repl_tty () =
  Sys.catch_break true;
  Editor.load_history ();
  print_endline "Atac 0.1 (OCaml) — Tab: tamamla, ↑/↓: geçmiş, #help: yardım, Ctrl-D: çık";
  let buf = ref "" in
  let fin = ref false in
  let help () =
    print_endline
      "  #help          bu yardım\n  #quit          çık\n  #use \"dosya\"  dosyayı yükle ve çalıştır\n  #clear         ekranı temizle\n  ;;             girdiyi hemen çalıştır (çok satırlı girdi bitmiş görünüyorsa kendiliğinden çalışır)\n  boş satır      çok kollu `match` gibi girdileri bitirir"
  in
  let exec src =
    (try ignore (run src ~echo:true ~quiet:false)
     with Sys.Break -> flush stdout; prerr_endline "Kesildi.");
    flush stdout
  in
  while not !fin do
    let prompt, plen =
      if !buf = "" then ("\027[1;32matac\027[0m> ", 6) else ("\027[2m  ...\027[0m ", 6)
    in
    match Editor.read_line ~prompt ~plen ~complete:completions with
    | None -> fin := true
    | Some "\000interrupt" -> buf := ""
    | Some line ->
      let t = String.trim line in
      if !buf = "" && String.length t > 0 && t.[0] = '#' then begin
        Editor.add_history line;
        match String.split_on_char ' ' t with
        | "#quit" :: _ | "#q" :: _ -> fin := true
        | "#help" :: _ -> help ()
        | "#clear" :: _ -> print_string "\027[2J\027[H"
        | "#use" :: rest -> (
          let path = String.trim (String.concat " " rest) in
          let path =
            if String.length path >= 2 && path.[0] = '"' then String.sub path 1 (String.length path - 2) else path
          in
          match read_file path with
          | exception Sys_error e -> prerr_endline e
          | src -> exec src)
        | _ -> prerr_endline "bilinmeyen komut (#help)"
      end
      else begin
        let src = if !buf = "" then line else !buf ^ "\n" ^ line in
        let ends_semis =
          let s = String.trim src in
          String.length s >= 2 && String.sub s (String.length s - 2) 2 = ";;"
        in
        if String.trim src = "" then buf := ""
        else if t = "" || ends_semis || not (incomplete src || (starts_with_arm src && !buf <> "" || starts_with_arm src))
        then begin
          Editor.add_history src;
          buf := "";
          exec src
        end
        else buf := src
      end
  done


let () =
  (* `--prims`: yerleşik tabloyu (ad, tip imzası, arite; Eval.prim_defs sırasıyla) TAB ayraçlı döker (bootstrap/check_prims.sh). *)
  if Array.length Sys.argv = 2 && Sys.argv.(1) = "--prims" then begin
    List.iter (fun (n, sg, ar, _) -> Printf.printf "%s\t%s\t%d\n" n sg ar) Eval.prim_defs;
    exit 0
  end;
  (* Büyük küçük-yığın ve gevşek büyük-yığın taraması: VM'in yığın yazımlarındaki GC maliyetini düşürür. *)
  Gc.set { (Gc.get ()) with Gc.minor_heap_size = 4 * 1024 * 1024; space_overhead = 400 };
  let verbose = ref false and file = ref None in
  let tokens_only = ref false in
  let ast_only = ref false in
  let dump_mode = ref None in
  Array.iteri
    (fun i a ->
      if i > 0 then
        if !file <> None then Eval.prog_args := !Eval.prog_args @ [ a ]
        else if a = "-v" then verbose := true
        else if a = "-k" || a = "--kernel" then dump_kernel := true
        else if a = "-b" || a = "--bytecode" then dump_bytecode := true
        else if a = "--vm" then use_vm := true
        else if a = "--interp" then use_vm := false
        else if a = "repl" && i = 1 then () (* `atac repl`: dosyasız çalışır = REPL *)
        else if a = "--tokens" then tokens_only := true
        else if a = "--ast" then ast_only := true
        else if a = "--elab" || a = "--types" || a = "--exhaust" || a = "--desugar" || a = "--bcdump" || a = "--emit-c" then dump_mode := Some a
        else file := Some a)
    Sys.argv;
  if !use_vm then Vm.install_effect_hooks ();
  if !tokens_only then begin
    match !file with
    | Some path ->
      print_string (Lexer.dump (read_file path));
      exit 0
    | None -> prerr_endline "--tokens bir dosya ister"; exit 2
  end;
  (match !dump_mode, !file with
   | Some m, Some path ->
     let src = read_program path in
     print_string
       (match m with
        | "--elab" -> Dump_elab.run src
        | "--types" -> Dump_types.run src
        | "--desugar" -> Dump_desugar.run src
        | "--bcdump" -> Dump_bytecode.run src
        | "--emit-c" -> Emit_c.run src
        | _ -> Dump_exhaust.run src);
     exit 0
   | Some _, None -> prerr_endline "bu bayrak bir dosya ister"; exit 2
   | None, _ -> ());
  if !ast_only then begin
    match !file with
    | Some path ->
      print_string (Astdump.dump (read_file path));
      exit 0
    | None -> prerr_endline "--ast bir dosya ister"; exit 2
  end;
  List.iter
    (fun (n, sg, ar, f) ->
      Types.add_builtin ts n sg;
      Desugar.add_prim { Kernel.pname = n; arity = ar; fn = f })
    Eval.prim_defs;
  Modules.register_prim_modules (List.map (fun (n, _, _, _) -> n) Eval.prim_defs);
  if not (run Prelude_src.source ~echo:false ~quiet:true) then begin
    prerr_endline "iç hata: prelude yüklenemedi";
    exit 2
  end;
  match !file with
  | Some path -> (
    match read_program path with
    | exception Sys_error e ->
      prerr_endline e;
      exit 2
    | src ->
      let ok = run src ~echo:!verbose ~quiet:false in
      flush stdout;
      exit (if ok then 0 else 1))
  | None -> if Unix.isatty Unix.stdin then repl_tty () else repl ()
