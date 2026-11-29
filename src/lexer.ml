(* Sözcük çözümleyici. *)

open Syntax

type token =
  | INT of int
  | FLOAT of float
  | STR of string
  | CHAR of int
  | IDENT of string
  | UIDENT of string
  | TYVAR of string
  (* anahtar sözcükler *)
  | LET | REC | IN | FUN | FUNCTION | MATCH | WITH | IF | THEN | ELSE
  | TYPE | OF | AND | TRUE | FALSE | WHEN | BEGIN | END | TRY | EXCEPTION | MODULE | STRUCT | SIG | OPEN | VAL | INCLUDE | AS
  | WHILE | FOR | TO | DOWNTO | DO | DONE | ASSERT | LAZY
  (* simgeler *)
  | LBRACE | RBRACE | DOT
  | LPAREN | RPAREN | LBRACKET | RBRACKET | COMMA | SEMI | SEMISEMI
  | COLONCOLON | COLON | ARROW | BAR | EQ | UNDERSCORE | STAR
  | OP of string
  | EOF

(* Hata mesajlarında kullanılan okunur gösterim. *)
let token_text = function
  | INT n -> Printf.sprintf "`%d`" n
  | FLOAT f -> Printf.sprintf "`%g`" f
  | STR s -> Printf.sprintf "%S" s
  | CHAR c -> Printf.sprintf "karakter sabiti (%d)" c
  | IDENT s | UIDENT s | OP s -> "`" ^ s ^ "`"
  | TYVAR s -> "`'" ^ s ^ "`"
  | LET -> "`let`" | REC -> "`rec`" | IN -> "`in`" | FUN -> "`fun`"
  | FUNCTION -> "`function`" | MATCH -> "`match`" | WITH -> "`with`"
  | IF -> "`if`" | THEN -> "`then`" | ELSE -> "`else`" | LBRACE -> "`{`" | RBRACE -> "`}`" | DOT -> "`.`"
  | TYPE -> "`type`" | TRY -> "`try`" | EXCEPTION -> "`exception`"
  | MODULE -> "`module`" | STRUCT -> "`struct`" | SIG -> "`sig`" | OPEN -> "`open`" | VAL -> "`val`" | INCLUDE -> "`include`" | AS -> "`as`"
  | OF -> "`of`" | AND -> "`and`" | TRUE -> "`true`" | FALSE -> "`false`"
  | WHEN -> "`when`" | BEGIN -> "`begin`" | END -> "`end`"
  | WHILE -> "`while`" | FOR -> "`for`" | TO -> "`to`" | DOWNTO -> "`downto`" | DO -> "`do`" | DONE -> "`done`" | ASSERT -> "`assert`" | LAZY -> "`lazy`"
  | LPAREN -> "`(`" | RPAREN -> "`)`" | LBRACKET -> "`[`" | RBRACKET -> "`]`"
  | COMMA -> "`,`" | SEMI -> "`;`" | SEMISEMI -> "`;;`" | COLONCOLON -> "`::`"
  | COLON -> "`:`" | ARROW -> "`->`" | BAR -> "`|`" | EQ -> "`=`"
  | UNDERSCORE -> "`_`" | STAR -> "`*`" | EOF -> "dosya sonu"

let is_digit c = c >= '0' && c <= '9'

(* sayı tabanına göre basamak değeri, geçersizse -1 *)
let digit_val radix c =
  let v =
    if c >= '0' && c <= '9' then Char.code c - 48
    else if c >= 'a' && c <= 'f' then Char.code c - 87
    else if c >= 'A' && c <= 'F' then Char.code c - 55
    else -1
  in
  if v >= 0 && v < radix then v else -1
let is_lower c = (c >= 'a' && c <= 'z') || c = '_' || Char.code c >= 128
let is_upper c = c >= 'A' && c <= 'Z'
let is_alpha c = (is_lower c && c <> '_') || is_upper c
let is_ident_char c = is_lower c || is_upper c || is_digit c || c = '\''
let is_op_char c = String.contains "+-*/<>=!@^&|:%~" c

let keyword = function
  | "_" -> UNDERSCORE | "let" -> LET | "rec" -> REC | "in" -> IN
  | "fun" -> FUN | "function" -> FUNCTION | "match" -> MATCH | "with" -> WITH
  | "if" -> IF | "then" -> THEN | "else" -> ELSE | "type" -> TYPE
  | "of" -> OF | "and" -> AND | "true" -> TRUE | "false" -> FALSE
  | "try" -> TRY | "exception" -> EXCEPTION
  | "module" -> MODULE | "struct" -> STRUCT | "sig" -> SIG | "open" -> OPEN | "val" -> VAL | "include" -> INCLUDE | "as" -> AS
  | "when" -> WHEN | "begin" -> BEGIN | "end" -> END
  | "while" -> WHILE | "for" -> FOR | "to" -> TO | "downto" -> DOWNTO | "do" -> DO | "done" -> DONE | "assert" -> ASSERT | "lazy" -> LAZY
  | "mod" -> OP "mod" | "land" -> OP "land" | "lor" -> OP "lor" | "lxor" -> OP "lxor"
  | "lsl" -> OP "lsl" | "lsr" -> OP "lsr" | "asr" -> OP "asr"
  | s -> IDENT s

let lex (src : string) : (token * pos) array =
  let n = String.length src in
  let i = ref 0 and line = ref 1 and col = ref 1 in
  let out = ref [] in
  let peek k = if !i + k < n then Some src.[!i + k] else None in
  let bump () =
    let c = src.[!i] in
    incr i;
    if c = '\n' then begin incr line; col := 1 end
    else if Char.code c land 0xC0 <> 0x80 then incr col;
    c
  in
  let push t p = out := (t, p) :: !out in
  (* `'` bir karakter sabiti mi başlatıyor ('a', '\n', 'ğ'), yoksa tip değişkeni mi ('a)? *)
  let char_literal_ahead () =
    match peek 1 with
    | Some '\\' -> true
    | Some c0 ->
      let b0 = Char.code c0 in
      let len = if b0 < 0x80 then 1 else if b0 >= 0xF0 then 4 else if b0 >= 0xE0 then 3 else 2 in
      peek (1 + len) = Some '\''
    | None -> false
  in
  let err msg p = raise (Syntax_error (msg, p)) in
  (* `5l` (int32) ve `5L` (int64) sabitleri: sözcük aşamasında `(Int32.of_int 5)` / `(Int64.of_int 5)` ya da (63 bite sığmıyorsa)
     `(Int64.of_string "…")` dizisine açılır; öncesindeki tekli `-` sabite katılır. *)
  let ends_operand t =
    match t with
    | INT _ | FLOAT _ | STR _ | CHAR _ | IDENT _ | UIDENT _ | TRUE | FALSE | RPAREN | RBRACKET | RBRACE -> true
    | _ -> false
  in
  let int_suffix () =
    match peek 0 with
    | Some (('l' | 'L') as c) when (match peek 1 with Some d -> not (is_ident_char d) | None -> true) ->
      ignore (bump ()); Some c
    | _ -> None
  in
  let emit_lit c text radix value pos =
    let neg, pos =
      match !out with
      | (OP "-", mp) :: rest when (match rest with (t, _) :: _ -> not (ends_operand t) | [] -> true) ->
        out := rest; (true, mp)
      | _ -> (false, pos)
    in
    if c = 'l' then begin
      match value with
      | Some v when (if radix = 10 then v <= 2147483647 + (if neg then 1 else 0) else v <= 4294967295) ->
        push LPAREN pos; push (IDENT "Int32.of_int") pos; push (INT (if neg then 0 - v else v)) pos; push RPAREN pos
      | _ -> err "int32 sabiti aralığı aşıyor" pos
    end
    else begin
      push LPAREN pos;
      (match value with
       | Some v -> push (IDENT "Int64.of_int") pos; push (INT (if neg then 0 - v else v)) pos
       | None -> push (IDENT "Int64.of_string") pos; push (STR ((if neg then "-" else "") ^ text)) pos);
      push RPAREN pos
    end
  in
  let while_peek pred f =
    let go = ref true in
    while !go do
      match peek 0 with
      | Some d when pred d -> f (bump ())
      | _ -> go := false
    done
  in
  let finished = ref false in
  while not !finished do
    while_peek (fun c -> c = ' ' || c = '\t' || c = '\n' || c = '\r') ignore;
    let pos = { line = !line; col = !col } in
    match peek 0 with
    | None ->
      push EOF pos;
      finished := true
    | Some c ->
      if c = '(' && peek 1 = Some '*' then begin
        (* iç içe yorumlar *)
        ignore (bump ()); ignore (bump ());
        let depth = ref 1 in
        while !depth > 0 do
          match peek 0, peek 1 with
          | Some '(', Some '*' -> ignore (bump ()); ignore (bump ()); incr depth
          | Some '*', Some ')' -> ignore (bump ()); ignore (bump ()); decr depth
          | Some _, _ -> ignore (bump ())
          | None, _ -> err "yorum kapatılmamış: `*)` bekleniyordu" pos
        done
      end
      else if c = '0'
              && (match peek 1 with
                  | Some ('x' | 'X' | 'b' | 'B' | 'o' | 'O') -> true
                  | _ -> false)
              && (let radix =
                    match peek 1 with
                    | Some ('x' | 'X') -> 16 | Some ('b' | 'B') -> 2 | _ -> 8
                  in
                  match peek 2 with
                  | Some d -> digit_val radix d >= 0
                  | None -> false)
      then begin
        let radix =
          match peek 1 with
          | Some ('x' | 'X') -> 16 | Some ('b' | 'B') -> 2 | _ -> 8
        in
        let tb = Buffer.create 16 in
        Buffer.add_char tb (bump ()); Buffer.add_char tb (bump ());
        let v = ref 0 and big = ref false in
        let go = ref true in
        while !go do
          match peek 0 with
          | Some '_' -> ignore (bump ())
          | Some d when digit_val radix d >= 0 ->
            let dv = digit_val radix d in
            if !v > (max_int - dv) / radix then big := true
            else v := !v * radix + dv;
            Buffer.add_char tb (bump ())
          | _ -> go := false
        done;
        (match int_suffix () with
         | Some c -> emit_lit c (Buffer.contents tb) radix (if !big then None else Some !v) pos
         | None -> if !big then err "tamsayı çok büyük" pos else push (INT !v) pos)
      end
      else if is_digit c then begin
        let b = Buffer.create 16 in
        let go = ref true in
        while !go do
          match peek 0 with
          | Some d when is_digit d -> Buffer.add_char b d; ignore (bump ())
          | Some '_' -> ignore (bump ())
          | _ -> go := false
        done;
        let has_frac =
          peek 0 = Some '.'
          && (match peek 1 with Some d -> is_digit d | None -> false)
        in
        if has_frac then begin
          Buffer.add_char b '.';
          ignore (bump ());
          while_peek is_digit (fun d -> Buffer.add_char b d)
        end;
        (* üstel kısım: 1e3, 2.5E-4 *)
        let has_exp =
          (peek 0 = Some 'e' || peek 0 = Some 'E')
          && (match peek 1 with
              | Some d when is_digit d -> true
              | Some ('+' | '-') -> (
                match peek 2 with Some d -> is_digit d | None -> false)
              | _ -> false)
        in
        if has_exp then begin
          Buffer.add_char b 'e';
          ignore (bump ());
          (match peek 0 with
           | Some (('+' | '-') as sg) -> Buffer.add_char b sg; ignore (bump ())
           | _ -> ());
          while_peek is_digit (fun d -> Buffer.add_char b d)
        end;
        if has_frac || has_exp then
          push (FLOAT (float_of_string (Buffer.contents b))) pos
        else begin
          let value = int_of_string_opt (Buffer.contents b) in
          match int_suffix () with
          | Some c -> emit_lit c (Buffer.contents b) 10 value pos
          | None ->
            (match value with
             | Some v -> push (INT v) pos
             | None -> err ("tamsayı çok büyük: " ^ Buffer.contents b) pos)
        end
      end
      else if is_lower c then begin
        let b = Buffer.create 16 in
        while_peek is_ident_char (fun d -> Buffer.add_char b d);
        push (keyword (Buffer.contents b)) pos
      end
      else if is_upper c then begin
        (* yapıcılar ve niteli isimler (List.map) *)
        let path = Buffer.create 16 in
        let last_upper = ref true in
        let fin = ref false in
        while not !fin do
          let first = ref true in
          last_upper := false;
          while_peek is_ident_char (fun d ->
              if !first then begin last_upper := is_upper d; first := false end;
              Buffer.add_char path d);
          match peek 0, peek 1 with
          | Some '.', Some d when is_alpha d ->
            Buffer.add_char path '.';
            ignore (bump ())
          | _ -> fin := true
        done;
        let p = Buffer.contents path in
        push (if !last_upper then UIDENT p else IDENT p) pos
      end
      else if c = '\'' && char_literal_ahead () then begin
        ignore (bump ());
        let code =
          match bump () with
          | '\\' -> (
            match bump () with
            | 'n' -> 10 | 't' -> 9 | 'r' -> 13 | '0' -> 0
            | '\\' -> 92 | '\'' -> 39 | '"' -> 34
            | o -> err (Printf.sprintf "bilinmeyen kaçış dizisi: \\%c" o) pos)
          | ch ->
            (* UTF-8 çok baytlı karakteri çöz *)
            let b0 = Char.code ch in
            if b0 < 0x80 then b0
            else begin
              let extra = if b0 >= 0xF0 then 3 else if b0 >= 0xE0 then 2 else 1 in
              let v = ref (b0 land (0xFF lsr (extra + 2))) in
              for _ = 1 to extra do
                v := (!v lsl 6) lor (Char.code (bump ()) land 0x3F)
              done;
              !v
            end
        in
        if peek 0 <> Some '\'' then err "karakter sabiti `'` ile kapanmalı" pos;
        ignore (bump ());
        push (CHAR code) pos
      end
      else if c = '\'' then begin
        ignore (bump ());
        let b = Buffer.create 8 in
        while_peek is_ident_char (fun d -> Buffer.add_char b d);
        if Buffer.length b = 0 then err "karakter sabitleri desteklenmiyor" pos;
        push (TYVAR (Buffer.contents b)) pos
      end
      else if c = '"' then begin
        ignore (bump ());
        let b = Buffer.create 16 in
        let fin = ref false in
        while not !fin do
          if !i >= n then err "dizgi kapatılmamış" pos;
          match bump () with
          | '"' -> fin := true
          | '\\' ->
            if !i >= n then err "dizgi kapatılmamış" pos;
            (match bump () with
             | 'n' -> Buffer.add_char b '\n'
             | 't' -> Buffer.add_char b '\t'
             | 'r' -> Buffer.add_char b '\r'
             | '\\' -> Buffer.add_char b '\\'
             | '"' -> Buffer.add_char b '"'
             | o -> err (Printf.sprintf "bilinmeyen kaçış dizisi: \\%c" o) pos)
          | ch -> Buffer.add_char b ch
        done;
        push (STR (Buffer.contents b)) pos
      end
      else if c = '(' then (ignore (bump ()); push LPAREN pos)
      else if c = ')' then (ignore (bump ()); push RPAREN pos)
      else if c = '[' then (ignore (bump ()); push LBRACKET pos)
      else if c = ']' then (ignore (bump ()); push RBRACKET pos)
      else if c = '{' then (ignore (bump ()); push LBRACE pos)
      else if c = '}' then (ignore (bump ()); push RBRACE pos)
      else if c = '.' then (ignore (bump ()); push DOT pos)
      else if c = ',' then (ignore (bump ()); push COMMA pos)
      else if c = ';' then begin
        ignore (bump ());
        if peek 0 = Some ';' then (ignore (bump ()); push SEMISEMI pos)
        else push SEMI pos
      end
      else if c = '#' then (ignore (bump ()); push (OP "#") pos)
      else if c = '`' && (match peek 1 with Some d -> is_lower d || is_upper d | None -> false) then begin
        (* polimorfik varyant etiketi: `A  ==>  UIDENT "PV_A" *)
        ignore (bump ());
        let b = Buffer.create 8 in
        Buffer.add_string b "PV_";
        while_peek is_ident_char (fun d -> Buffer.add_char b d);
        push (UIDENT (Buffer.contents b)) pos
      end
      else if (c = '~' || c = '?') && (match peek 1 with Some d -> is_lower d || d = '_' | None -> false) then begin
        (* etiketli argüman: `~x`, `~x:`, `?x`, `?x:` tek IDENT jetonu olarak (başındaki ~/? ve sondaki : ile) *)
        ignore (bump ());
        let b = Buffer.create 8 in
        Buffer.add_char b c;
        while_peek (fun d -> is_ident_char d || d = '_') (fun d -> Buffer.add_char b d);
        if peek 0 = Some ':' && peek 1 <> Some ':' && peek 1 <> Some '=' then (ignore (bump ()); Buffer.add_char b ':');
        push (IDENT (Buffer.contents b)) pos
      end
      else if c = '?' && peek 1 = Some '(' then (ignore (bump ()); push (OP "?") pos)
      else if is_op_char c then begin
        let b = Buffer.create 4 in
        while_peek is_op_char (fun d -> Buffer.add_char b d);
        let s = Buffer.contents b in
        (* +. -. *. /. *)
        let s =
          if (s = "+" || s = "-" || s = "*" || s = "/") && peek 0 = Some '.'
          then (ignore (bump ()); s ^ ".")
          else s
        in
        push
          (match s with
           | "=" -> EQ
           | "|" -> BAR
           | "->" -> ARROW
           | "::" -> COLONCOLON
           | ":" -> COLON
           | "*" -> STAR
           | _ -> OP s)
          pos
      end
      else err (Printf.sprintf "beklenmeyen karakter: `%c`" c) pos
  done;
  Array.of_list (List.rev !out)

(* Atac ile yazılmış lexer'la karşılaştırma için kararlı döküm biçimi: `satır:sütun AD [yük]`. *)
let dump_escape s =
  let b = Buffer.create (String.length s) in
  String.iter
    (function
      | '\\' -> Buffer.add_string b "\\\\"
      | '"' -> Buffer.add_string b "\\\""
      | '\n' -> Buffer.add_string b "\\n"
      | '\t' -> Buffer.add_string b "\\t"
      | '\r' -> Buffer.add_string b "\\r"
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let dump_token (t : token) : string =
  match t with
  | INT n -> Printf.sprintf "INT %d" n
  | FLOAT f -> Printf.sprintf "FLOAT %s" (Eval.fmt_float f)
  | STR s -> Printf.sprintf "STR \"%s\"" (dump_escape s)
  | CHAR c -> Printf.sprintf "CHAR %d" c
  | IDENT s -> "IDENT " ^ s
  | UIDENT s -> "UIDENT " ^ s
  | TYVAR s -> "TYVAR " ^ s
  | OP s -> "OP " ^ s
  | LET -> "LET" | REC -> "REC" | IN -> "IN" | FUN -> "FUN" | FUNCTION -> "FUNCTION"
  | MATCH -> "MATCH" | WITH -> "WITH" | IF -> "IF" | THEN -> "THEN" | ELSE -> "ELSE"
  | TYPE -> "TYPE" | OF -> "OF" | AND -> "AND" | TRUE -> "TRUE" | FALSE -> "FALSE"
  | WHEN -> "WHEN" | BEGIN -> "BEGIN" | END -> "END" | TRY -> "TRY"
  | WHILE -> "WHILE" | FOR -> "FOR" | TO -> "TO" | DOWNTO -> "DOWNTO" | DO -> "DO" | DONE -> "DONE" | ASSERT -> "ASSERT" | LAZY -> "LAZY"
  | EXCEPTION -> "EXCEPTION" | MODULE -> "MODULE" | STRUCT -> "STRUCT" | SIG -> "SIG"
  | OPEN -> "OPEN" | VAL -> "VAL" | INCLUDE -> "INCLUDE" | AS -> "AS"
  | LBRACE -> "LBRACE" | RBRACE -> "RBRACE" | DOT -> "DOT"
  | LPAREN -> "LPAREN" | RPAREN -> "RPAREN" | LBRACKET -> "LBRACKET" | RBRACKET -> "RBRACKET"
  | COMMA -> "COMMA" | SEMI -> "SEMI" | SEMISEMI -> "SEMISEMI"
  | COLONCOLON -> "COLONCOLON" | COLON -> "COLON" | ARROW -> "ARROW" | BAR -> "BAR"
  | EQ -> "EQ" | UNDERSCORE -> "UNDERSCORE" | STAR -> "STAR" | EOF -> "EOF"

let dump (src : string) : string =
  let b = Buffer.create 4096 in
  (try
     Array.iter
       (fun (t, (p : pos)) ->
         Buffer.add_string b (Printf.sprintf "%d:%d %s\n" p.line p.col (dump_token t)))
       (lex src)
   with Syntax_error (m, p) ->
     Buffer.add_string b (Printf.sprintf "ERROR %d:%d %s\n" p.line p.col m));
  Buffer.contents b
