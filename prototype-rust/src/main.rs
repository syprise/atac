mod eval;
mod exhaust;
mod lexer;
mod parser;
mod syntax;
mod types;

use eval::{prim_defs, show_value, Interp, ItemValue};
use parser::Parser;
use std::io::{BufRead, IsTerminal, Write};
use syntax::Pos;
use types::{show_scheme, show_type, Infer, ItemType, Namer};

const PRELUDE: &str = include_str!("prelude.ata");

struct Session {
    infer: Infer,
    interp: Interp,
}

fn report(src: &str, pos: Pos, kind: &str, msg: &str) {
    eprintln!("{} (satır {}, sütun {}): {}", kind, pos.line, pos.col, msg);
    if let Some(line) = src.lines().nth((pos.line as usize).saturating_sub(1)) {
        eprintln!("  {}", line);
        let pad = " ".repeat(pos.col.saturating_sub(1) as usize);
        eprintln!("  {}^", pad);
    }
}

impl Session {
    fn new() -> Session {
        // Yerleşik adların ilk sembol kimliklerini almasını sağlar.
        let interp = Interp::new();
        let mut infer = Infer::new();
        for d in prim_defs() {
            infer.add_builtin(d.name, d.sig);
        }
        Session { infer, interp }
    }

    /// Kaynağı çalıştırır. `echo` açıksa REPL gibi `val x : t = v` yazar.
    fn run(&mut self, src: &str, echo: bool, quiet: bool) -> bool {
        let items = match Parser::new(src).and_then(|mut p| p.parse_program()) {
            Ok(i) => i,
            Err(e) => {
                report(src, e.pos, "Sözdizimi hatası", &e.msg);
                return false;
            }
        };
        for item in &items {
            let ty = match self.infer.check_item(item) {
                Ok(t) => t,
                Err(e) => {
                    report(src, e.pos, "Tip hatası", &e.msg);
                    return false;
                }
            };
            if !quiet {
                for (pos, msg) in exhaust::check_item(&self.infer, item) {
                    report(src, pos, "Uyarı", &msg);
                }
            }
            let val = match self.interp.run_item(item) {
                Ok(v) => v,
                Err(e) => {
                    let _ = std::io::stdout().flush();
                    eprintln!("Çalışma zamanı hatası: {}", e.0);
                    return false;
                }
            };
            if echo {
                match (ty, val) {
                    (ItemType::Values(schemes), ItemValue::Values(vals)) => {
                        for (x, s) in &schemes {
                            if let Some((_, v)) = vals.iter().find(|(y, _)| y == x) {
                                println!("val {} : {} = {}", x, show_scheme(s), show_value(v));
                            }
                        }
                    }
                    (ItemType::Expr(t), ItemValue::Expr(v)) => {
                        println!("- : {} = {}", show_type(&t, &mut Namer::new()), show_value(&v));
                    }
                    (ItemType::TypeDecl(n), _) => println!("type {}", n),
                    _ => {}
                }
            }
        }
        true
    }
}

fn repl(s: &mut Session) {
    let tty = std::io::stdin().is_terminal();
    if tty {
        println!("Atac 0.1 — çıkmak için Ctrl-D. Girdiyi `;;` ile bitirin.");
    }
    let stdin = std::io::stdin();
    let mut buf = String::new();
    loop {
        if tty {
            print!("{}", if buf.is_empty() { "atac> " } else { "  ... " });
            let _ = std::io::stdout().flush();
        }
        let mut line = String::new();
        let n = stdin.lock().read_line(&mut line).unwrap_or(0);
        if n == 0 {
            break;
        }
        buf.push_str(&line);
        if buf.trim_end().ends_with(";;") {
            s.run(&buf, true, false);
            buf.clear();
        }
    }
    if !buf.trim().is_empty() {
        s.run(&buf, true, false);
    }
}

fn real_main(stack: usize) -> i32 {
    let mut verbose = false;
    let mut file: Option<String> = None;
    for a in std::env::args().skip(1) {
        if a == "-v" {
            verbose = true;
        } else {
            file = Some(a);
        }
    }
    let mut s = Session::new();
    // eval çerçevesi başına ~450 bayt varsayarak güvenli bir derinlik sınırı
    s.interp.max_depth.set(stack / 700);
    if !s.run(PRELUDE, false, true) {
        eprintln!("iç hata: prelude yüklenemedi");
        return 2;
    }
    match file {
        Some(path) => {
            let src = match std::fs::read_to_string(&path) {
                Ok(s) => s,
                Err(e) => {
                    eprintln!("{}: {}", path, e);
                    return 2;
                }
            };
            if s.run(&src, verbose, false) {
                0
            } else {
                1
            }
        }
        None => {
            repl(&mut s);
            0
        }
    }
}

fn main() {
    // Derin özyineleme için büyük yığınlı bir iş parçacığında çalış.
    let mut code = 2;
    for size in [1usize << 32, 1 << 30, 1 << 28] {
        let spawned = std::thread::Builder::new()
            .stack_size(size)
            .spawn(move || real_main(size));
        if let Ok(h) = spawned {
            code = h.join().unwrap_or(2);
            break;
        }
    }
    let _ = std::io::stdout().flush();
    std::process::exit(code);
}
