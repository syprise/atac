//! Sözcük çözümleyici.

use crate::syntax::Pos;

#[derive(Debug, Clone, PartialEq)]
pub enum Tok {
    Int(i64),
    Float(f64),
    Str(String),
    Ident(String),
    UIdent(String),
    TyVar(String),
    // anahtar sözcükler
    Let,
    Rec,
    In,
    Fun,
    Function,
    Match,
    With,
    If,
    Then,
    Else,
    Type,
    Of,
    And,
    True,
    False,
    When,
    Begin,
    End,
    // simgeler
    LParen,
    RParen,
    LBracket,
    RBracket,
    Comma,
    Semi,
    SemiSemi,
    ColonColon,
    Colon,
    Arrow,
    Bar,
    Eq,
    Underscore,
    Star,
    Op(String),
    Eof,
}

pub struct LexError {
    pub msg: String,
    pub pos: Pos,
}

struct Lexer {
    c: Vec<char>,
    i: usize,
    line: u32,
    col: u32,
}

impl Lexer {
    fn peek(&self, k: usize) -> Option<char> {
        self.c.get(self.i + k).copied()
    }
    fn bump(&mut self) -> Option<char> {
        let ch = self.c.get(self.i).copied()?;
        self.i += 1;
        if ch == '\n' {
            self.line += 1;
            self.col = 1;
        } else {
            self.col += 1;
        }
        Some(ch)
    }
    fn pos(&self) -> Pos {
        Pos {
            line: self.line,
            col: self.col,
        }
    }
}

fn is_ident_char(c: char) -> bool {
    c.is_alphanumeric() || c == '_' || c == '\''
}

fn is_op_char(c: char) -> bool {
    "+-*/<>=!@^&|:%~".contains(c)
}

pub fn lex(src: &str) -> Result<Vec<(Tok, Pos)>, LexError> {
    let mut lx = Lexer {
        c: src.chars().collect(),
        i: 0,
        line: 1,
        col: 1,
    };
    let mut out: Vec<(Tok, Pos)> = Vec::new();

    loop {
        // boşluk
        while let Some(ch) = lx.peek(0) {
            if ch.is_whitespace() {
                lx.bump();
            } else {
                break;
            }
        }
        let pos = lx.pos();
        let ch = match lx.peek(0) {
            None => {
                out.push((Tok::Eof, pos));
                return Ok(out);
            }
            Some(c) => c,
        };

        // yorum (* ... *), iç içe olabilir
        if ch == '(' && lx.peek(1) == Some('*') {
            lx.bump();
            lx.bump();
            let mut depth = 1;
            while depth > 0 {
                match (lx.peek(0), lx.peek(1)) {
                    (Some('('), Some('*')) => {
                        lx.bump();
                        lx.bump();
                        depth += 1;
                    }
                    (Some('*'), Some(')')) => {
                        lx.bump();
                        lx.bump();
                        depth -= 1;
                    }
                    (Some(_), _) => {
                        lx.bump();
                    }
                    (None, _) => {
                        return Err(LexError {
                            msg: "yorum kapatılmamış: `*)` bekleniyordu".into(),
                            pos,
                        })
                    }
                }
            }
            continue;
        }

        // sayılar
        if ch.is_ascii_digit() {
            let mut s = String::new();
            while let Some(d) = lx.peek(0) {
                if d.is_ascii_digit() {
                    s.push(d);
                    lx.bump();
                } else if d == '_' {
                    lx.bump();
                } else {
                    break;
                }
            }
            if lx.peek(0) == Some('.') && lx.peek(1).map_or(false, |d| d.is_ascii_digit()) {
                s.push('.');
                lx.bump();
                while let Some(d) = lx.peek(0) {
                    if d.is_ascii_digit() {
                        s.push(d);
                        lx.bump();
                    } else {
                        break;
                    }
                }
                out.push((Tok::Float(s.parse().unwrap()), pos));
            } else {
                match s.parse::<i64>() {
                    Ok(n) => out.push((Tok::Int(n), pos)),
                    Err(_) => {
                        return Err(LexError {
                            msg: format!("tamsayı çok büyük: {}", s),
                            pos,
                        })
                    }
                }
            }
            continue;
        }

        // küçük harfle başlayan tanımlayıcılar ve anahtar sözcükler
        if ch.is_lowercase() || ch == '_' {
            let mut s = String::new();
            while let Some(d) = lx.peek(0) {
                if is_ident_char(d) {
                    s.push(d);
                    lx.bump();
                } else {
                    break;
                }
            }
            let tok = match s.as_str() {
                "_" => Tok::Underscore,
                "let" => Tok::Let,
                "rec" => Tok::Rec,
                "in" => Tok::In,
                "fun" => Tok::Fun,
                "function" => Tok::Function,
                "match" => Tok::Match,
                "with" => Tok::With,
                "if" => Tok::If,
                "then" => Tok::Then,
                "else" => Tok::Else,
                "type" => Tok::Type,
                "of" => Tok::Of,
                "and" => Tok::And,
                "true" => Tok::True,
                "false" => Tok::False,
                "when" => Tok::When,
                "begin" => Tok::Begin,
                "end" => Tok::End,
                "mod" => Tok::Op("mod".into()),
                _ => Tok::Ident(s),
            };
            out.push((tok, pos));
            continue;
        }

        // büyük harfle başlayanlar: yapıcılar ve niteli isimler (List.map)
        if ch.is_uppercase() {
            let mut path = String::new();
            let mut last_upper;
            loop {
                let mut seg_first = true;
                last_upper = false;
                while let Some(d) = lx.peek(0) {
                    if is_ident_char(d) {
                        if seg_first {
                            last_upper = d.is_uppercase();
                            seg_first = false;
                        }
                        path.push(d);
                        lx.bump();
                    } else {
                        break;
                    }
                }
                if lx.peek(0) == Some('.') && lx.peek(1).map_or(false, |d| d.is_alphabetic()) {
                    path.push('.');
                    lx.bump();
                } else {
                    break;
                }
            }
            out.push((
                if last_upper {
                    Tok::UIdent(path)
                } else {
                    Tok::Ident(path)
                },
                pos,
            ));
            continue;
        }

        // 'a tip değişkenleri
        if ch == '\'' {
            lx.bump();
            let mut s = String::new();
            while let Some(d) = lx.peek(0) {
                if is_ident_char(d) {
                    s.push(d);
                    lx.bump();
                } else {
                    break;
                }
            }
            if s.is_empty() {
                return Err(LexError {
                    msg: "karakter sabitleri desteklenmiyor".into(),
                    pos,
                });
            }
            out.push((Tok::TyVar(s), pos));
            continue;
        }

        // dizgiler
        if ch == '"' {
            lx.bump();
            let mut s = String::new();
            loop {
                match lx.bump() {
                    None => {
                        return Err(LexError {
                            msg: "dizgi kapatılmamış".into(),
                            pos,
                        })
                    }
                    Some('"') => break,
                    Some('\\') => match lx.bump() {
                        Some('n') => s.push('\n'),
                        Some('t') => s.push('\t'),
                        Some('r') => s.push('\r'),
                        Some('\\') => s.push('\\'),
                        Some('"') => s.push('"'),
                        Some(o) => {
                            return Err(LexError {
                                msg: format!("bilinmeyen kaçış dizisi: \\{}", o),
                                pos,
                            })
                        }
                        None => {
                            return Err(LexError {
                                msg: "dizgi kapatılmamış".into(),
                                pos,
                            })
                        }
                    },
                    Some(c) => s.push(c),
                }
            }
            out.push((Tok::Str(s), pos));
            continue;
        }

        // tek karakterli simgeler
        let single = match ch {
            '(' => Some(Tok::LParen),
            ')' => Some(Tok::RParen),
            '[' => Some(Tok::LBracket),
            ']' => Some(Tok::RBracket),
            ',' => Some(Tok::Comma),
            _ => None,
        };
        if let Some(t) = single {
            lx.bump();
            out.push((t, pos));
            continue;
        }
        if ch == ';' {
            lx.bump();
            if lx.peek(0) == Some(';') {
                lx.bump();
                out.push((Tok::SemiSemi, pos));
            } else {
                out.push((Tok::Semi, pos));
            }
            continue;
        }

        // işleçler
        if is_op_char(ch) {
            let mut s = String::new();
            while let Some(d) = lx.peek(0) {
                if is_op_char(d) {
                    s.push(d);
                    lx.bump();
                } else {
                    break;
                }
            }
            // +. -. *. /.
            if matches!(s.as_str(), "+" | "-" | "*" | "/") && lx.peek(0) == Some('.') {
                s.push('.');
                lx.bump();
            }
            let tok = match s.as_str() {
                "=" => Tok::Eq,
                "|" => Tok::Bar,
                "->" => Tok::Arrow,
                "::" => Tok::ColonColon,
                ":" => Tok::Colon,
                "*" => Tok::Star,
                _ => Tok::Op(s),
            };
            out.push((tok, pos));
            continue;
        }

        return Err(LexError {
            msg: format!("beklenmeyen karakter: `{}`", ch),
            pos,
        });
    }
}

impl Tok {
    /// Hata mesajlarında kullanılan okunur gösterim.
    pub fn text(&self) -> String {
        match self {
            Tok::Int(n) => format!("`{}`", n),
            Tok::Float(f) => format!("`{}`", f),
            Tok::Str(s) => format!("{:?}", s),
            Tok::Ident(s) | Tok::UIdent(s) | Tok::Op(s) => format!("`{}`", s),
            Tok::TyVar(s) => format!("`'{}`", s),
            Tok::Let => "`let`".into(),
            Tok::Rec => "`rec`".into(),
            Tok::In => "`in`".into(),
            Tok::Fun => "`fun`".into(),
            Tok::Function => "`function`".into(),
            Tok::Match => "`match`".into(),
            Tok::With => "`with`".into(),
            Tok::If => "`if`".into(),
            Tok::Then => "`then`".into(),
            Tok::Else => "`else`".into(),
            Tok::Type => "`type`".into(),
            Tok::Of => "`of`".into(),
            Tok::And => "`and`".into(),
            Tok::True => "`true`".into(),
            Tok::False => "`false`".into(),
            Tok::When => "`when`".into(),
            Tok::Begin => "`begin`".into(),
            Tok::End => "`end`".into(),
            Tok::LParen => "`(`".into(),
            Tok::RParen => "`)`".into(),
            Tok::LBracket => "`[`".into(),
            Tok::RBracket => "`]`".into(),
            Tok::Comma => "`,`".into(),
            Tok::Semi => "`;`".into(),
            Tok::SemiSemi => "`;;`".into(),
            Tok::ColonColon => "`::`".into(),
            Tok::Colon => "`:`".into(),
            Tok::Arrow => "`->`".into(),
            Tok::Bar => "`|`".into(),
            Tok::Eq => "`=`".into(),
            Tok::Underscore => "`_`".into(),
            Tok::Star => "`*`".into(),
            Tok::Eof => "dosya sonu".into(),
        }
    }
}
