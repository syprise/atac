//! Özyinelemeli iniş ayrıştırıcısı (recursive descent) ve işleç öncelikleri.

use crate::lexer::{lex, Tok};
use crate::syntax::*;
use std::rc::Rc;

pub struct ParseError {
    pub msg: String,
    pub pos: Pos,
}

type PResult<T> = Result<T, ParseError>;

pub struct Parser {
    toks: Vec<(Tok, Pos)>,
    i: usize,
}

fn app2(op: &str, a: ExprRef, b: ExprRef) -> ExprRef {
    let pos = a.pos;
    let f = mk(E::Var(Sym::new(op)), pos);
    mk(E::App(mk(E::App(f, a), pos), b), pos)
}

fn cons_expr(h: ExprRef, t: ExprRef) -> ExprRef {
    let pos = h.pos;
    let c = mk(E::Con(Sym::new("::")), pos);
    mk(E::App(c, mk(E::Tuple(vec![h, t]), pos)), pos)
}

impl Parser {
    pub fn new(src: &str) -> PResult<Parser> {
        match lex(src) {
            Ok(toks) => Ok(Parser { toks, i: 0 }),
            Err(e) => Err(ParseError {
                msg: e.msg,
                pos: e.pos,
            }),
        }
    }

    // ------------------------------------------------------------ yardımcılar

    fn peek(&self) -> &Tok {
        &self.toks[self.i].0
    }
    fn peek_at(&self, k: usize) -> &Tok {
        let j = (self.i + k).min(self.toks.len() - 1);
        &self.toks[j].0
    }
    fn pos(&self) -> Pos {
        self.toks[self.i].1
    }
    fn bump(&mut self) -> Tok {
        let t = self.toks[self.i].0.clone();
        if self.i < self.toks.len() - 1 {
            self.i += 1;
        }
        t
    }
    fn eat(&mut self, t: &Tok) -> bool {
        if self.peek() == t {
            self.bump();
            true
        } else {
            false
        }
    }
    fn err<T>(&self, msg: impl Into<String>) -> PResult<T> {
        Err(ParseError {
            msg: msg.into(),
            pos: self.pos(),
        })
    }
    fn describe(t: &Tok) -> String {
        t.text()
    }
    fn expect(&mut self, t: Tok, what: &str) -> PResult<()> {
        if self.peek() == &t {
            self.bump();
            Ok(())
        } else {
            self.err(format!(
                "{} bekleniyordu ama {} bulundu",
                what,
                Self::describe(self.peek())
            ))
        }
    }

    fn starts_atom(&self) -> bool {
        matches!(
            self.peek(),
            Tok::Int(_)
                | Tok::Float(_)
                | Tok::Str(_)
                | Tok::Ident(_)
                | Tok::UIdent(_)
                | Tok::True
                | Tok::False
                | Tok::LParen
                | Tok::LBracket
                | Tok::Begin
        )
    }

    fn starts_expr(&self) -> bool {
        self.starts_atom()
            || matches!(
                self.peek(),
                Tok::Let | Tok::Fun | Tok::Function | Tok::Match | Tok::If
            )
            || matches!(self.peek(), Tok::Op(s) if s == "-" || s == "-." || s == "!")
    }

    fn starts_pat_atom(&self) -> bool {
        matches!(
            self.peek(),
            Tok::Underscore
                | Tok::Ident(_)
                | Tok::LParen
                | Tok::LBracket
                | Tok::Int(_)
                | Tok::Str(_)
                | Tok::True
                | Tok::False
        )
    }

    /// `(` işleç `)` biçimi mi?
    fn is_op_paren(&self) -> bool {
        if self.peek() != &Tok::LParen {
            return false;
        }
        let mid = matches!(self.peek_at(1), Tok::Op(_) | Tok::Star | Tok::Eq);
        mid && self.peek_at(2) == &Tok::RParen
    }

    fn take_op_paren(&mut self) -> Sym {
        self.bump();
        let s = match self.bump() {
            Tok::Op(s) => s,
            Tok::Star => "*".to_string(),
            Tok::Eq => "=".to_string(),
            _ => unreachable!(),
        };
        self.bump();
        Sym::new(&s)
    }

    // ------------------------------------------------------------ program

    pub fn parse_program(&mut self) -> PResult<Vec<Item>> {
        let mut items = Vec::new();
        loop {
            while self.eat(&Tok::SemiSemi) {}
            if self.peek() == &Tok::Eof {
                return Ok(items);
            }
            items.push(self.parse_item()?);
            match self.peek() {
                Tok::SemiSemi | Tok::Eof | Tok::Let | Tok::Type => {}
                _ => {
                    return self.err(format!(
                        "beklenmeyen {}; bir önceki tanımın sonunda `;;` eksik olabilir",
                        Self::describe(self.peek())
                    ))
                }
            }
        }
    }

    fn parse_item(&mut self) -> PResult<Item> {
        match self.peek() {
            Tok::Type => self.parse_type_decl(),
            Tok::Let => {
                let pos = self.pos();
                let (rec, binds) = self.parse_let_header()?;
                if self.peek() == &Tok::In {
                    self.bump();
                    let body = self.parse_expr()?;
                    Ok(Item::Expr(self.build_let(rec, binds, body, pos)?))
                } else if rec {
                    Ok(Item::LetRec(self.rec_binds(binds)?))
                } else {
                    let (p, e) = binds.into_iter().next().unwrap();
                    Ok(Item::Let(p, e))
                }
            }
            _ => Ok(Item::Expr(self.parse_expr()?)),
        }
    }

    // ------------------------------------------------------------ tip bildirimleri

    fn parse_type_decl(&mut self) -> PResult<Item> {
        let pos = self.pos();
        self.bump(); // type
        let mut params = Vec::new();
        match self.peek().clone() {
            Tok::TyVar(v) => {
                self.bump();
                params.push(v);
            }
            Tok::LParen => {
                self.bump();
                loop {
                    match self.bump() {
                        Tok::TyVar(v) => params.push(v),
                        _ => return self.err("tip parametresi ('a gibi) bekleniyordu"),
                    }
                    if !self.eat(&Tok::Comma) {
                        break;
                    }
                }
                self.expect(Tok::RParen, "`)`")?;
            }
            _ => {}
        }
        let name = match self.bump() {
            Tok::Ident(s) => s,
            _ => return self.err("tip adı bekleniyordu"),
        };
        self.expect(Tok::Eq, "`=`")?;
        let body = if matches!(self.peek(), Tok::Bar | Tok::UIdent(_)) {
            self.eat(&Tok::Bar);
            let mut ctors = Vec::new();
            loop {
                let c = match self.bump() {
                    Tok::UIdent(s) => Sym::new(&s),
                    _ => return self.err("yapıcı adı (büyük harfle başlayan) bekleniyordu"),
                };
                let arg = if self.eat(&Tok::Of) {
                    Some(self.parse_type()?)
                } else {
                    None
                };
                ctors.push((c, arg));
                if !self.eat(&Tok::Bar) {
                    break;
                }
            }
            TypeBody::Variant(ctors)
        } else {
            TypeBody::Alias(self.parse_type()?)
        };
        Ok(Item::Type(TypeDecl {
            name,
            params,
            body,
            pos,
        }))
    }

    // ------------------------------------------------------------ tip ifadeleri

    pub fn parse_type(&mut self) -> PResult<TypeExpr> {
        let t = self.parse_type_tuple()?;
        if self.eat(&Tok::Arrow) {
            let r = self.parse_type()?;
            Ok(TypeExpr::Arrow(Box::new(t), Box::new(r)))
        } else {
            Ok(t)
        }
    }

    fn parse_type_tuple(&mut self) -> PResult<TypeExpr> {
        let first = self.parse_type_app()?;
        if self.peek() == &Tok::Star {
            let mut ts = vec![first];
            while self.eat(&Tok::Star) {
                ts.push(self.parse_type_app()?);
            }
            Ok(TypeExpr::Tuple(ts))
        } else {
            Ok(first)
        }
    }

    fn parse_type_app(&mut self) -> PResult<TypeExpr> {
        let mut base = self.parse_type_atom()?;
        while let Tok::Ident(name) = self.peek().clone() {
            self.bump();
            base = TypeExpr::Con(name, vec![base]);
        }
        Ok(base)
    }

    fn parse_type_atom(&mut self) -> PResult<TypeExpr> {
        match self.bump() {
            Tok::TyVar(v) => Ok(TypeExpr::Var(v)),
            Tok::Ident(n) => Ok(TypeExpr::Con(n, vec![])),
            Tok::LParen => {
                let t = self.parse_type()?;
                if self.peek() == &Tok::Comma {
                    let mut args = vec![t];
                    while self.eat(&Tok::Comma) {
                        args.push(self.parse_type()?);
                    }
                    self.expect(Tok::RParen, "`)`")?;
                    match self.bump() {
                        Tok::Ident(n) => Ok(TypeExpr::Con(n, args)),
                        _ => self.err("tip yapıcısı adı bekleniyordu"),
                    }
                } else {
                    self.expect(Tok::RParen, "`)`")?;
                    Ok(t)
                }
            }
            other => {
                self.i = self.i.saturating_sub(1);
                self.err(format!(
                    "tip bekleniyordu ama {} bulundu",
                    Self::describe(&other)
                ))
            }
        }
    }

    // ------------------------------------------------------------ desenler

    pub fn parse_pattern(&mut self) -> PResult<Pat> {
        let mut p = self.parse_pat_tuple()?;
        while self.peek() == &Tok::Bar {
            self.bump();
            let q = self.parse_pat_tuple()?;
            p = Pat::Or(Box::new(p), Box::new(q));
        }
        Ok(p)
    }

    fn parse_pat_tuple(&mut self) -> PResult<Pat> {
        let first = self.parse_pat_cons()?;
        if self.peek() == &Tok::Comma {
            let mut ps = vec![first];
            while self.eat(&Tok::Comma) {
                ps.push(self.parse_pat_cons()?);
            }
            Ok(Pat::Tuple(ps))
        } else {
            Ok(first)
        }
    }

    fn parse_pat_cons(&mut self) -> PResult<Pat> {
        let p = self.parse_pat_app()?;
        if self.peek() == &Tok::ColonColon {
            let pos = self.pos();
            self.bump();
            let rest = self.parse_pat_cons()?;
            Ok(Pat::Con(
                Sym::new("::"),
                Some(Box::new(Pat::Tuple(vec![p, rest]))),
                pos,
            ))
        } else {
            Ok(p)
        }
    }

    fn parse_pat_app(&mut self) -> PResult<Pat> {
        if let Tok::UIdent(c) = self.peek().clone() {
            let pos = self.pos();
            self.bump();
            let arg = if self.starts_pat_atom() || matches!(self.peek(), Tok::UIdent(_)) {
                Some(Box::new(self.parse_pat_atom()?))
            } else {
                None
            };
            return Ok(Pat::Con(Sym::new(&c), arg, pos));
        }
        self.parse_pat_atom()
    }

    fn parse_pat_atom(&mut self) -> PResult<Pat> {
        let pos = self.pos();
        match self.bump() {
            Tok::Underscore => Ok(Pat::Wild),
            Tok::Ident(s) => Ok(Pat::Var(Sym::new(&s))),
            Tok::UIdent(c) => Ok(Pat::Con(Sym::new(&c), None, pos)),
            Tok::Int(n) => Ok(Pat::Int(n)),
            Tok::Op(s) if s == "-" => match self.bump() {
                Tok::Int(n) => Ok(Pat::Int(-n)),
                _ => self.err("`-` işaretinden sonra sayı bekleniyordu"),
            },
            Tok::Str(s) => Ok(Pat::Str(Rc::from(s.as_str()))),
            Tok::True => Ok(Pat::Bool(true)),
            Tok::False => Ok(Pat::Bool(false)),
            Tok::LParen => {
                if self.eat(&Tok::RParen) {
                    return Ok(Pat::Unit);
                }
                let p = self.parse_pattern()?;
                let p = if self.eat(&Tok::Colon) {
                    let t = self.parse_type()?;
                    Pat::Annot(Box::new(p), t)
                } else {
                    p
                };
                self.expect(Tok::RParen, "`)`")?;
                Ok(p)
            }
            Tok::LBracket => {
                let mut elems = Vec::new();
                if !self.eat(&Tok::RBracket) {
                    loop {
                        elems.push(self.parse_pat_cons()?);
                        if !self.eat(&Tok::Semi) {
                            break;
                        }
                        if self.peek() == &Tok::RBracket {
                            break;
                        }
                    }
                    self.expect(Tok::RBracket, "`]`")?;
                }
                let mut acc = Pat::Con(Sym::new("[]"), None, pos);
                for e in elems.into_iter().rev() {
                    acc = Pat::Con(
                        Sym::new("::"),
                        Some(Box::new(Pat::Tuple(vec![e, acc]))),
                        pos,
                    );
                }
                Ok(acc)
            }
            other => {
                self.i = self.i.saturating_sub(1);
                self.err(format!(
                    "desen bekleniyordu ama {} bulundu",
                    Self::describe(&other)
                ))
            }
        }
    }

    // ------------------------------------------------------------ let

    fn parse_let_header(&mut self) -> PResult<(bool, Vec<(Pat, ExprRef)>)> {
        self.bump(); // let
        let rec = self.eat(&Tok::Rec);
        let mut binds = vec![self.parse_binding(rec)?];
        if rec {
            while self.eat(&Tok::And) {
                binds.push(self.parse_binding(true)?);
            }
        } else if self.peek() == &Tok::And {
            return self.err("`let ... and ...` yalnızca `let rec` ile desteklenir");
        }
        Ok((rec, binds))
    }

    fn parse_binding(&mut self, rec: bool) -> PResult<(Pat, ExprRef)> {
        let save = self.i;
        let pos = self.pos();
        let name: Option<Sym> = if let Tok::Ident(s) = self.peek().clone() {
            self.bump();
            Some(Sym::new(&s))
        } else if self.is_op_paren() {
            Some(self.take_op_paren())
        } else {
            None
        };

        if let Some(name) = name {
            let mut params = Vec::new();
            while self.starts_pat_atom() {
                params.push(self.parse_pat_atom()?);
            }
            let ret = if self.eat(&Tok::Colon) {
                Some(self.parse_type()?)
            } else {
                None
            };
            if self.peek() == &Tok::Eq {
                self.bump();
                let mut body = self.parse_expr()?;
                if let Some(t) = ret {
                    body = mk(E::Annot(body, t), pos);
                }
                for p in params.into_iter().rev() {
                    body = mk(E::Fun(p, body), pos);
                }
                return Ok((Pat::Var(name), body));
            }
            // `let x, y = ...` gibi: geri sar, desen olarak oku
            self.i = save;
        }

        if rec {
            return self.err("`let rec` için bir isim bekleniyordu");
        }
        let p = self.parse_pattern()?;
        self.expect(Tok::Eq, "`=`")?;
        let body = self.parse_expr()?;
        Ok((p, body))
    }

    fn rec_binds(&self, binds: Vec<(Pat, ExprRef)>) -> PResult<Vec<(Sym, ExprRef)>> {
        let mut out = Vec::new();
        for (p, e) in binds {
            match p {
                Pat::Var(x) => out.push((x, e)),
                _ => return self.err("`let rec` yalnızca isimler bağlayabilir"),
            }
        }
        Ok(out)
    }

    fn build_let(
        &self,
        rec: bool,
        binds: Vec<(Pat, ExprRef)>,
        body: ExprRef,
        pos: Pos,
    ) -> PResult<ExprRef> {
        if rec {
            Ok(mk(E::LetRec(self.rec_binds(binds)?, body), pos))
        } else {
            let (p, e) = binds.into_iter().next().unwrap();
            Ok(mk(E::Let(p, e, body), pos))
        }
    }

    // ------------------------------------------------------------ ifadeler

    pub fn parse_expr(&mut self) -> PResult<ExprRef> {
        let e = self.parse_nonseq()?;
        if self.peek() == &Tok::Semi {
            // `;` sonrası ifade başlamıyorsa sondaki `;` yok sayılır
            let next_starts = {
                let save = self.i;
                self.bump();
                let r = self.starts_expr();
                self.i = save;
                r
            };
            if next_starts {
                self.bump();
                let rest = self.parse_expr()?;
                let pos = e.pos;
                return Ok(mk(E::Seq(e, rest), pos));
            }
        }
        Ok(e)
    }

    fn parse_nonseq(&mut self) -> PResult<ExprRef> {
        let pos = self.pos();
        match self.peek() {
            Tok::Let => {
                let (rec, binds) = self.parse_let_header()?;
                self.expect(Tok::In, "`in`")?;
                let body = self.parse_expr()?;
                self.build_let(rec, binds, body, pos)
            }
            Tok::Fun => {
                self.bump();
                let mut params = Vec::new();
                while self.starts_pat_atom() {
                    params.push(self.parse_pat_atom()?);
                }
                if params.is_empty() {
                    return self.err("`fun` sonrasında en az bir parametre bekleniyordu");
                }
                self.expect(Tok::Arrow, "`->`")?;
                let mut body = self.parse_expr()?;
                for p in params.into_iter().rev() {
                    body = mk(E::Fun(p, body), pos);
                }
                Ok(body)
            }
            Tok::Function => {
                self.bump();
                let arms = self.parse_arms()?;
                let v = Sym::new("$f");
                let scrut = mk(E::Var(v), pos);
                Ok(mk(E::Fun(Pat::Var(v), mk(E::Match(scrut, arms), pos)), pos))
            }
            Tok::Match => {
                self.bump();
                let scrut = self.parse_expr()?;
                self.expect(Tok::With, "`with`")?;
                let arms = self.parse_arms()?;
                Ok(mk(E::Match(scrut, arms), pos))
            }
            Tok::If => {
                self.bump();
                let c = self.parse_expr()?;
                self.expect(Tok::Then, "`then`")?;
                let t = self.parse_nonseq()?;
                if self.eat(&Tok::Else) {
                    let f = self.parse_nonseq()?;
                    Ok(mk(E::If(c, t, f), pos))
                } else {
                    Ok(mk(E::If(c, t, mk(E::Unit, pos)), pos))
                }
            }
            _ => self.parse_assign(),
        }
    }

    fn parse_arms(&mut self) -> PResult<Vec<Arm>> {
        self.eat(&Tok::Bar);
        let mut arms = Vec::new();
        loop {
            let pat = self.parse_pattern()?;
            let guard = if self.eat(&Tok::When) {
                Some(self.parse_expr()?)
            } else {
                None
            };
            self.expect(Tok::Arrow, "`->`")?;
            let body = self.parse_expr()?;
            arms.push(Arm { pat, guard, body });
            if !self.eat(&Tok::Bar) {
                break;
            }
        }
        Ok(arms)
    }

    fn parse_assign(&mut self) -> PResult<ExprRef> {
        let lhs = self.parse_tuple()?;
        if matches!(self.peek(), Tok::Op(s) if s == ":=") {
            self.bump();
            let rhs = self.parse_nonseq()?;
            return Ok(app2(":=", lhs, rhs));
        }
        Ok(lhs)
    }

    fn parse_tuple(&mut self) -> PResult<ExprRef> {
        let first = self.parse_or()?;
        if self.peek() == &Tok::Comma {
            let pos = first.pos;
            let mut es = vec![first];
            while self.eat(&Tok::Comma) {
                es.push(self.parse_or()?);
            }
            Ok(mk(E::Tuple(es), pos))
        } else {
            Ok(first)
        }
    }

    fn parse_or(&mut self) -> PResult<ExprRef> {
        let lhs = self.parse_and()?;
        if matches!(self.peek(), Tok::Op(s) if s == "||") {
            self.bump();
            let rhs = self.parse_or()?;
            let pos = lhs.pos;
            return Ok(mk(E::If(lhs, mk(E::Bool(true), pos), rhs), pos));
        }
        Ok(lhs)
    }

    fn parse_and(&mut self) -> PResult<ExprRef> {
        let lhs = self.parse_cmp()?;
        if matches!(self.peek(), Tok::Op(s) if s == "&&") {
            self.bump();
            let rhs = self.parse_and()?;
            let pos = lhs.pos;
            return Ok(mk(E::If(lhs, rhs, mk(E::Bool(false), pos)), pos));
        }
        Ok(lhs)
    }

    fn parse_cmp(&mut self) -> PResult<ExprRef> {
        let mut lhs = self.parse_concat()?;
        loop {
            let op = match self.peek() {
                Tok::Eq => "=".to_string(),
                Tok::Op(s) if matches!(s.as_str(), "<>" | "<" | ">" | "<=" | ">=" | "|>") => {
                    s.clone()
                }
                _ => return Ok(lhs),
            };
            self.bump();
            let rhs = self.parse_concat()?;
            lhs = app2(&op, lhs, rhs);
        }
    }

    fn parse_concat(&mut self) -> PResult<ExprRef> {
        let lhs = self.parse_cons()?;
        if let Tok::Op(s) = self.peek().clone() {
            if s == "^" || s == "@" {
                self.bump();
                let rhs = self.parse_concat()?;
                return Ok(app2(&s, lhs, rhs));
            }
        }
        Ok(lhs)
    }

    fn parse_cons(&mut self) -> PResult<ExprRef> {
        let lhs = self.parse_add()?;
        if self.peek() == &Tok::ColonColon {
            self.bump();
            let rhs = self.parse_cons()?;
            return Ok(cons_expr(lhs, rhs));
        }
        Ok(lhs)
    }

    fn parse_add(&mut self) -> PResult<ExprRef> {
        let mut lhs = self.parse_mul()?;
        loop {
            match self.peek().clone() {
                Tok::Op(s) if matches!(s.as_str(), "+" | "-" | "+." | "-.") => {
                    self.bump();
                    let rhs = self.parse_mul()?;
                    lhs = app2(&s, lhs, rhs);
                }
                _ => return Ok(lhs),
            }
        }
    }

    fn parse_mul(&mut self) -> PResult<ExprRef> {
        let mut lhs = self.parse_unary()?;
        loop {
            let op = match self.peek().clone() {
                Tok::Star => "*".to_string(),
                Tok::Op(s) if matches!(s.as_str(), "/" | "mod" | "*." | "/.") => s,
                _ => return Ok(lhs),
            };
            self.bump();
            let rhs = self.parse_unary()?;
            lhs = app2(&op, lhs, rhs);
        }
    }

    fn parse_unary(&mut self) -> PResult<ExprRef> {
        let pos = self.pos();
        if let Tok::Op(s) = self.peek().clone() {
            if s == "-" || s == "-." {
                self.bump();
                let e = self.parse_unary()?;
                return Ok(match &e.k {
                    E::Int(n) if s == "-" => mk(E::Int(-n), pos),
                    E::Float(f) => mk(E::Float(-f), pos),
                    _ => {
                        let f = if s == "-" { "~-" } else { "~-." };
                        mk(E::App(mk(E::Var(Sym::new(f)), pos), e), pos)
                    }
                });
            }
            if s == "!" {
                self.bump();
                let e = self.parse_unary()?;
                return Ok(mk(E::App(mk(E::Var(Sym::new("!")), pos), e), pos));
            }
        }
        self.parse_app()
    }

    fn parse_app(&mut self) -> PResult<ExprRef> {
        let mut f = self.parse_atom()?;
        while self.starts_atom() {
            let a = self.parse_atom()?;
            let pos = f.pos;
            f = mk(E::App(f, a), pos);
        }
        Ok(f)
    }

    fn parse_atom(&mut self) -> PResult<ExprRef> {
        let pos = self.pos();
        match self.bump() {
            Tok::Int(n) => Ok(mk(E::Int(n), pos)),
            Tok::Float(f) => Ok(mk(E::Float(f), pos)),
            Tok::Str(s) => Ok(mk(E::Str(Rc::from(s.as_str())), pos)),
            Tok::True => Ok(mk(E::Bool(true), pos)),
            Tok::False => Ok(mk(E::Bool(false), pos)),
            Tok::Ident(s) => Ok(mk(E::Var(Sym::new(&s)), pos)),
            Tok::UIdent(s) => Ok(mk(E::Con(Sym::new(&s)), pos)),
            Tok::Begin => {
                let e = self.parse_expr()?;
                self.expect(Tok::End, "`end`")?;
                Ok(e)
            }
            Tok::LParen => {
                if self.eat(&Tok::RParen) {
                    return Ok(mk(E::Unit, pos));
                }
                if matches!(self.peek(), Tok::Op(_) | Tok::Star | Tok::Eq)
                    && self.peek_at(1) == &Tok::RParen
                {
                    let s = match self.bump() {
                        Tok::Op(s) => s,
                        Tok::Star => "*".to_string(),
                        _ => "=".to_string(),
                    };
                    self.bump();
                    return Ok(mk(E::Var(Sym::new(&s)), pos));
                }
                let e = self.parse_expr()?;
                let e = if self.eat(&Tok::Colon) {
                    let t = self.parse_type()?;
                    mk(E::Annot(e, t), pos)
                } else {
                    e
                };
                self.expect(Tok::RParen, "`)`")?;
                Ok(e)
            }
            Tok::LBracket => {
                let mut elems = Vec::new();
                if !self.eat(&Tok::RBracket) {
                    loop {
                        elems.push(self.parse_nonseq()?);
                        if !self.eat(&Tok::Semi) {
                            break;
                        }
                        if self.peek() == &Tok::RBracket {
                            break;
                        }
                    }
                    self.expect(Tok::RBracket, "`]`")?;
                }
                let mut acc = mk(E::Con(Sym::new("[]")), pos);
                for e in elems.into_iter().rev() {
                    acc = cons_expr(e, acc);
                }
                Ok(acc)
            }
            other => {
                self.i = self.i.saturating_sub(1);
                self.err(format!(
                    "ifade bekleniyordu ama {} bulundu",
                    Self::describe(&other)
                ))
            }
        }
    }
}
