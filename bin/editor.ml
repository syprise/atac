(* utop benzeri satır düzenleyici: ok tuşları, geçmiş (kalıcı), Tab tamamlama, sözdizimi renklendirme.
   Yalnızca bir uçbirimde (tty) kullanılır; bağımlılık yalnızca `unix`. *)

(* ------------------------------------------------------------ UTF-8 *)

let utf8_chars (s : string) : string array =
  let n = String.length s in
  let out = ref [] and i = ref 0 in
  while !i < n do
    let c = Char.code s.[!i] in
    let len = if c < 0x80 then 1 else if c < 0xE0 then 2 else if c < 0xF0 then 3 else 4 in
    let len = min len (n - !i) in
    out := String.sub s !i len :: !out;
    i := !i + len
  done;
  Array.of_list (List.rev !out)

let join (a : string array) i j =
  let b = Buffer.create 64 in
  for k = i to j - 1 do Buffer.add_string b a.(k) done;
  Buffer.contents b

(* ------------------------------------------------------------ renklendirme *)

let is_ident c = (c >= "a" && c <= "z") || (c >= "A" && c <= "Z") || (c >= "0" && c <= "9") || c = "_" || c = "'"
let is_digit c = c >= "0" && c <= "9"
let is_upper c = c >= "A" && c <= "Z"

(* 0 düz, 1 anahtar sözcük, 2 dizgi/karakter, 3 sayı, 4 yorum, 5 Modül/Yapıcı, 6 işleç/ayraç *)
let classify (cs : string array) : int array =
  let n = Array.length cs in
  let cls = Array.make n 0 in
  let i = ref 0 in
  while !i < n do
    let c = cs.(!i) in
    if c = "\"" then begin
      let j = ref (!i + 1) in
      while !j < n && cs.(!j) <> "\"" do
        if cs.(!j) = "\\" && !j + 1 < n then incr j;
        incr j
      done;
      let e = min (n - 1) !j in
      for k = !i to e do cls.(k) <- 2 done;
      i := e + 1
    end
    else if c = "(" && !i + 1 < n && cs.(!i + 1) = "*" then begin
      let j = ref (!i + 2) in
      while !j + 1 < n && not (cs.(!j) = "*" && cs.(!j + 1) = ")") do incr j done;
      let e = min (n - 1) (!j + 1) in
      for k = !i to e do cls.(k) <- 4 done;
      i := e + 1
    end
    else if is_digit c then begin
      let j = ref !i in
      while !j < n && (is_ident cs.(!j) || cs.(!j) = ".") do incr j done;
      for k = !i to !j - 1 do cls.(k) <- 3 done;
      i := !j
    end
    else if is_ident c then begin
      let j = ref !i in
      while !j < n && is_ident cs.(!j) do incr j done;
      let w = join cs !i !j in
      let k =
        if w <> "_" && Atac.Lexer.keyword w <> Atac.Lexer.IDENT w then 1
        else if is_upper cs.(!i) then 5
        else 0
      in
      for m = !i to !j - 1 do cls.(m) <- k done;
      i := !j
    end
    else begin
      if String.contains "+-*/<>=|&@^:;,!" c.[0] && String.length c = 1 then cls.(!i) <- 6;
      incr i
    end
  done;
  cls

let sgr = function
  | 1 -> "\027[1;35m" | 2 -> "\027[32m" | 3 -> "\027[33m" | 4 -> "\027[90m"
  | 5 -> "\027[36m" | 6 -> "\027[2m" | _ -> "\027[0m"

(* ------------------------------------------------------------ uçbirim *)

let term_width () =
  try
    let ic = Unix.open_process_in "stty size 2>/dev/null" in
    let l = try input_line ic with End_of_file -> "" in
    ignore (Unix.close_process_in ic);
    match String.split_on_char ' ' l with [ _; c ] -> max 20 (int_of_string c) | _ -> 80
  with _ -> 80

let with_raw f =
  let fd = Unix.stdin in
  let old = Unix.tcgetattr fd in
  let raw = { old with Unix.c_icanon = false; c_echo = false; c_isig = false; c_vmin = 1; c_vtime = 0 } in
  Unix.tcsetattr fd Unix.TCSANOW raw;
  Fun.protect ~finally:(fun () -> Unix.tcsetattr fd Unix.TCSANOW old) f

let buf1 = Bytes.create 1

let read_byte () : int option =
  match Unix.read Unix.stdin buf1 0 1 with
  | 0 -> None
  | _ -> Some (Char.code (Bytes.get buf1 0))
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> Some 3

let byte_ready () =
  match Unix.select [ Unix.stdin ] [] [] 0.05 with [], _, _ -> false | _ -> true

type key =
  | Chr of string | Enter | Tab | Backspace | Delete | Left | Right | Up | Down | Home | End
  | WordLeft | WordRight | KillEol | KillBol | KillWord | Clear | Interrupt | Eof | Other

let read_key () : key option =
  match read_byte () with
  | None -> None
  | Some b ->
    Some
      (match b with
       | 13 | 10 -> Enter
       | 9 -> Tab
       | 127 | 8 -> Backspace
       | 1 -> Home | 5 -> End | 2 -> Left | 6 -> Right | 16 -> Up | 14 -> Down
       | 11 -> KillEol | 21 -> KillBol | 23 -> KillWord | 12 -> Clear
       | 3 -> Interrupt | 4 -> Eof
       | 27 ->
         if not (byte_ready ()) then Other
         else (
           match read_byte () with
           | Some 91 | Some 79 -> (
             (* CSI: ESC [ ... final *)
             let params = Buffer.create 8 in
             let fin = ref None in
             while !fin = None do
               match read_byte () with
               | None -> fin := Some '?'
               | Some c ->
                 let ch = Char.chr c in
                 if (ch >= '0' && ch <= '9') || ch = ';' then Buffer.add_char params ch
                 else fin := Some ch
             done;
             let p = Buffer.contents params in
             match (!fin, p) with
             | Some 'A', _ -> Up | Some 'B', _ -> Down
             | Some 'C', ("1;5" | "1;3") -> WordRight
             | Some 'D', ("1;5" | "1;3") -> WordLeft
             | Some 'C', _ -> Right | Some 'D', _ -> Left
             | Some 'H', _ -> Home | Some 'F', _ -> End
             | Some '~', ("1" | "7") -> Home | Some '~', ("4" | "8") -> End
             | Some '~', "3" -> Delete
             | _ -> Other)
           | Some 98 -> WordLeft (* Alt-b *)
           | Some 102 -> WordRight (* Alt-f *)
           | Some 100 -> KillWord (* Alt-d *)
           | _ -> Other)
       | b when b >= 0x20 && b < 0x80 -> Chr (String.make 1 (Char.chr b))
       | b when b >= 0xC0 ->
         let extra = if b < 0xE0 then 1 else if b < 0xF0 then 2 else 3 in
         let s = Buffer.create 4 in
         Buffer.add_char s (Char.chr b);
         for _ = 1 to extra do
           match read_byte () with Some c -> Buffer.add_char s (Char.chr c) | None -> ()
         done;
         Chr (Buffer.contents s)
       | _ -> Other)

(* ------------------------------------------------------------ geçmiş *)

let history : string list ref = ref [] (* en yeni başta *)

let hist_file () =
  match Sys.getenv_opt "HOME" with Some h -> Some (Filename.concat h ".atac_history") | None -> None

let load_history () =
  match hist_file () with
  | None -> ()
  | Some f -> (
    try
      let ic = open_in f in
      (try
         while true do
           let l = input_line ic in
           if l <> "" then history := l :: !history
         done
       with End_of_file -> ());
      close_in ic
    with Sys_error _ -> ())

let add_history (entry : string) =
  let e = String.concat " " (String.split_on_char '\n' (String.trim entry)) in
  if e <> "" && (match !history with h :: _ -> h <> e | [] -> true) then begin
    history := e :: !history;
    match hist_file () with
    | Some f -> (
      try
        let oc = open_out_gen [ Open_append; Open_creat ] 0o600 f in
        output_string oc (e ^ "\n");
        close_out oc
      with Sys_error _ -> ())
    | None -> ()
  end

(* ------------------------------------------------------------ düzenleme *)

let word_start (cs : string array) pos =
  let i = ref pos in
  while !i > 0 && (is_ident cs.(!i - 1) || cs.(!i - 1) = ".") do decr i done;
  !i

let common_prefix = function
  | [] -> ""
  | x :: rest ->
    List.fold_left
      (fun acc s ->
        let n = min (String.length acc) (String.length s) in
        let i = ref 0 in
        while !i < n && acc.[!i] = s.[!i] do incr i done;
        String.sub acc 0 !i)
      x rest

(* Tek satır oku. None: dosya sonu (Ctrl-D, boş satırda). Interrupt: Some "" döner ve [interrupted] kurulur. *)
let read_line ~(prompt : string) ~(plen : int) ~(complete : string -> string list) : string option =
  with_raw (fun () ->
      let cs = ref [||] and pos = ref 0 and off = ref 0 in
      let width = term_width () in
      let hist_i = ref (-1) and saved = ref "" in
      let render () =
        let n = Array.length !cs in
        let avail = max 8 (width - plen - 1) in
        if !pos < !off then off := !pos;
        if !pos > !off + avail then off := !pos - avail;
        let last = min n (!off + avail) in
        let cls = classify !cs in
        let b = Buffer.create 128 in
        Buffer.add_string b "\r";
        Buffer.add_string b prompt;
        let cur = ref (-1) in
        for k = !off to last - 1 do
          if cls.(k) <> !cur then begin
            Buffer.add_string b (sgr cls.(k));
            cur := cls.(k)
          end;
          Buffer.add_string b !cs.(k)
        done;
        Buffer.add_string b "\027[0m\027[K\r";
        let col = plen + (!pos - !off) in
        if col > 0 then Buffer.add_string b (Printf.sprintf "\027[%dC" col);
        print_string (Buffer.contents b);
        flush stdout
      in
      let set_text s =
        cs := utf8_chars s;
        pos := Array.length !cs
      in
      let insert s =
        let n = Array.length !cs in
        cs := Array.concat [ Array.sub !cs 0 !pos; [| s |]; Array.sub !cs !pos (n - !pos) ];
        incr pos
      in
      let delete_range i j =
        let n = Array.length !cs in
        cs := Array.append (Array.sub !cs 0 i) (Array.sub !cs j (n - j));
        pos := i
      in
      let result = ref None and fin = ref false in
      render ();
      while not !fin do
        match read_key () with
        | None -> fin := true; result := None
        | Some k ->
          (match k with
           | Enter ->
             print_string "\r\n";
             flush stdout;
             result := Some (join !cs 0 (Array.length !cs));
             fin := true
           | Eof ->
             if Array.length !cs = 0 then begin
               print_string "\r\n";
               result := None;
               fin := true
             end
             else if !pos < Array.length !cs then delete_range !pos (!pos + 1)
           | Interrupt ->
             print_string "^C\r\n";
             result := Some "\000interrupt";
             fin := true
           | Chr s -> insert s
           | Backspace -> if !pos > 0 then delete_range (!pos - 1) !pos
           | Delete -> if !pos < Array.length !cs then delete_range !pos (!pos + 1)
           | Left -> if !pos > 0 then decr pos
           | Right -> if !pos < Array.length !cs then incr pos
           | Home -> pos := 0
           | End -> pos := Array.length !cs
           | WordLeft ->
             while !pos > 0 && not (is_ident !cs.(!pos - 1)) do decr pos done;
             while !pos > 0 && is_ident !cs.(!pos - 1) do decr pos done
           | WordRight ->
             let n = Array.length !cs in
             while !pos < n && not (is_ident !cs.(!pos)) do incr pos done;
             while !pos < n && is_ident !cs.(!pos) do incr pos done
           | KillEol -> delete_range !pos (Array.length !cs)
           | KillBol -> delete_range 0 !pos
           | KillWord ->
             let j = ref !pos in
             while !j > 0 && not (is_ident !cs.(!j - 1)) do decr j done;
             while !j > 0 && is_ident !cs.(!j - 1) do decr j done;
             let e = !pos in
             delete_range !j e
           | Clear ->
             print_string "\027[2J\027[H";
             flush stdout
           | Up ->
             let h = Array.of_list !history in
             if !hist_i + 1 < Array.length h then begin
               if !hist_i < 0 then saved := join !cs 0 (Array.length !cs);
               incr hist_i;
               set_text h.(!hist_i)
             end
           | Down ->
             if !hist_i >= 0 then begin
               let h = Array.of_list !history in
               decr hist_i;
               set_text (if !hist_i < 0 then !saved else h.(!hist_i))
             end
           | Tab ->
             let ws = word_start !cs !pos in
             let word = join !cs ws !pos in
             if word <> "" then begin
               match complete word with
               | [] -> ()
               | [ one ] ->
                 delete_range ws !pos;
                 Array.iter (fun ch -> insert ch) (utf8_chars one)
               | many ->
                 let cp = common_prefix many in
                 if String.length cp > String.length word then begin
                   delete_range ws !pos;
                   Array.iter (fun ch -> insert ch) (utf8_chars cp)
                 end
                 else begin
                   print_string "\r\n";
                   let w = List.fold_left (fun m s -> max m (String.length s)) 0 many + 2 in
                   let per = max 1 (width / w) in
                   List.iteri
                     (fun i s ->
                       print_string (Printf.sprintf "%-*s" w s);
                       if (i + 1) mod per = 0 then print_string "\r\n")
                     many;
                   print_string "\r\n"
                 end
             end
           | Other -> ());
          if not !fin then render ()
      done;
      !result)
