//! Pattern matching için kapsamlılık ve gereksiz-kol analizi
//! (Maranget, "Warnings for pattern matching").

use crate::syntax::*;
use crate::types::Infer;

#[derive(Clone, Debug)]
enum SP {
    Wild,
    Con(Sym, Vec<SP>),
    Or(Vec<SP>),
}

fn to_sp(p: &Pat) -> SP {
    match p {
        Pat::Wild | Pat::Var(_) => SP::Wild,
        Pat::Int(n) => SP::Con(Sym::new(&format!("#{}", n)), vec![]),
        Pat::Str(s) => SP::Con(Sym::new(&format!("#{:?}", s)), vec![]),
        Pat::Bool(b) => SP::Con(Sym::new(if *b { "true" } else { "false" }), vec![]),
        Pat::Unit => SP::Con(Sym::new("()"), vec![]),
        Pat::Tuple(ps) => SP::Con(Sym::new("(,)"), ps.iter().map(to_sp).collect()),
        Pat::Con(c, arg, _) => SP::Con(*c, arg.iter().map(|a| to_sp(a)).collect()),
        Pat::Annot(p, _) => to_sp(p),
        Pat::Or(a, b) => SP::Or(vec![to_sp(a), to_sp(b)]),
    }
}

fn show_sp(p: &SP, atomic: bool) -> String {
    match p {
        SP::Wild => "_".into(),
        SP::Or(alts) => {
            let parts: Vec<String> = alts.iter().map(|a| show_sp(a, false)).collect();
            format!("({})", parts.join(" | "))
        }
        SP::Con(c, args) => {
            let name = c.name();
            match name.as_str() {
                "(,)" => {
                    let parts: Vec<String> = args.iter().map(|a| show_sp(a, false)).collect();
                    format!("({})", parts.join(", "))
                }
                "::" => {
                    let s = format!("{} :: {}", show_sp(&args[0].clone().tuple_part(0), true), show_sp(&args[0].clone().tuple_part(1), false));
                    if atomic { format!("({})", s) } else { s }
                }
                _ if name.starts_with('#') => name[1..].to_string(),
                _ => match args.len() {
                    0 => name,
                    _ => {
                        let s = format!("{} {}", name, show_sp(&args[0], true));
                        if atomic { format!("({})", s) } else { s }
                    }
                },
            }
        }
    }
}

impl SP {
    /// `::` yapıcısının tuple argümanının i. bileşeni.
    fn tuple_part(self, i: usize) -> SP {
        match self {
            SP::Con(_, mut parts) if parts.len() > i => parts.swap_remove(i),
            other => other,
        }
    }
}

/// Satır başındaki or-desenleri ayrı satırlara açar.
fn expand(rows: &[Vec<SP>]) -> Vec<Vec<SP>> {
    let mut out: Vec<Vec<SP>> = Vec::new();
    let mut stack: Vec<Vec<SP>> = rows.iter().rev().cloned().collect();
    while let Some(r) = stack.pop() {
        if let SP::Or(alts) = &r[0] {
            for a in alts.iter().rev() {
                let mut n = vec![a.clone()];
                n.extend_from_slice(&r[1..]);
                stack.push(n);
            }
        } else {
            out.push(r);
        }
    }
    out
}

fn specialize(rows: &[Vec<SP>], c: Sym, a: usize) -> Vec<Vec<SP>> {
    let mut out = Vec::new();
    for r in rows {
        match &r[0] {
            SP::Con(d, args) if *d == c => {
                let mut n = args.clone();
                n.extend_from_slice(&r[1..]);
                out.push(n);
            }
            SP::Wild => {
                let mut n = vec![SP::Wild; a];
                n.extend_from_slice(&r[1..]);
                out.push(n);
            }
            _ => {}
        }
    }
    out
}

fn default_rows(rows: &[Vec<SP>]) -> Vec<Vec<SP>> {
    rows.iter()
        .filter(|r| matches!(r[0], SP::Wild))
        .map(|r| r[1..].to_vec())
        .collect()
}

struct Checker<'a> {
    inf: &'a Infer,
    out: Vec<(Pos, String)>,
}

impl<'a> Checker<'a> {
    /// Yapıcının ait olduğu tipin tüm yapıcıları (ad, argüman sayısı).
    fn sig(&self, c: Sym, arity: usize) -> Option<Vec<(Sym, usize)>> {
        let name = c.name();
        if name.starts_with('#') {
            return None; // sonsuz küme: sayı ve dizgi sabitleri
        }
        match name.as_str() {
            "(,)" => return Some(vec![(c, arity)]),
            "()" => return Some(vec![(c, 0)]),
            "true" | "false" => {
                return Some(vec![(Sym::new("true"), 0), (Sym::new("false"), 0)])
            }
            _ => {}
        }
        let info = self.inf.ctors.get(&c)?;
        let ty = self.inf.tycons.get(&info.ty_name)?;
        Some(
            ty.ctors
                .iter()
                .map(|k| {
                    let has = self.inf.ctors.get(k).map_or(false, |i| i.arg.is_some());
                    (*k, if has { 1 } else { 0 })
                })
                .collect(),
        )
    }

    fn heads(rows: &[Vec<SP>]) -> Vec<(Sym, usize)> {
        let mut hs: Vec<(Sym, usize)> = Vec::new();
        for r in rows {
            if let SP::Con(c, args) = &r[0] {
                if !hs.iter().any(|(d, _)| d == c) {
                    hs.push((*c, args.len()));
                }
            }
        }
        hs
    }

    fn complete_sig(&self, heads: &[(Sym, usize)]) -> Option<Vec<(Sym, usize)>> {
        let (c, a) = heads.first()?;
        let sig = self.sig(*c, *a)?;
        if sig.iter().all(|(k, _)| heads.iter().any(|(h, _)| h == k)) {
            Some(sig)
        } else {
            None
        }
    }

    fn useful(&self, rows: &[Vec<SP>], q: &[SP]) -> bool {
        if q.is_empty() {
            return rows.is_empty();
        }
        let expanded = expand(rows);
        let rows = &expanded[..];
        match &q[0] {
            SP::Or(alts) => alts.iter().any(|a| {
                let mut q2 = vec![a.clone()];
                q2.extend_from_slice(&q[1..]);
                self.useful(rows, &q2)
            }),
            SP::Con(c, args) => {
                let rows2 = specialize(rows, *c, args.len());
                let mut q2 = args.clone();
                q2.extend_from_slice(&q[1..]);
                self.useful(&rows2, &q2)
            }
            SP::Wild => {
                let hs = Self::heads(rows);
                if let Some(sig) = self.complete_sig(&hs) {
                    for (k, a) in sig {
                        let rows2 = specialize(rows, k, a);
                        let mut q2 = vec![SP::Wild; a];
                        q2.extend_from_slice(&q[1..]);
                        if self.useful(&rows2, &q2) {
                            return true;
                        }
                    }
                    return false;
                }
                self.useful(&default_rows(rows), &q[1..])
            }
        }
    }

    /// Hiçbir satırla eşleşmeyen, uzunluğu n olan bir desen vektörü bulur.
    fn missing(&self, rows: &[Vec<SP>], n: usize) -> Option<Vec<SP>> {
        if n == 0 {
            return if rows.is_empty() { Some(vec![]) } else { None };
        }
        let expanded = expand(rows);
        let rows = &expanded[..];
        let hs = Self::heads(rows);
        if let Some(sig) = self.complete_sig(&hs) {
            for (k, a) in sig {
                let rows2 = specialize(rows, k, a);
                if let Some(mut w) = self.missing(&rows2, a + n - 1) {
                    let rest = w.split_off(a);
                    let mut out = vec![SP::Con(k, w)];
                    out.extend(rest);
                    return Some(out);
                }
            }
            return None;
        }
        let w = self.missing(&default_rows(rows), n - 1)?;
        let head = match hs.first().and_then(|(c, a)| self.sig(*c, *a)) {
            Some(sig) => match sig.iter().find(|(k, _)| !hs.iter().any(|(h, _)| h == k)) {
                Some((k, a)) => SP::Con(*k, vec![SP::Wild; *a]),
                None => SP::Wild,
            },
            None => SP::Wild,
        };
        let mut out = vec![head];
        out.extend(w);
        Some(out)
    }

    fn warn(&mut self, pos: Pos, msg: String) {
        self.out.push((pos, msg));
    }

    fn check_irrefutable(&mut self, p: &Pat, pos: Pos) {
        let rows = vec![vec![to_sp(p)]];
        if let Some(w) = self.missing(&rows, 1) {
            self.warn(
                pos,
                format!(
                    "Bu desen kapsamlı değil; eşleşmeyen bir örnek: {}",
                    show_sp(&w[0], false)
                ),
            );
        }
    }

    fn check_match(&mut self, pos: Pos, arms: &[Arm]) {
        let mut rows: Vec<Vec<SP>> = Vec::new();
        for arm in arms {
            let sp = to_sp(&arm.pat);
            if !self.useful(&rows, &[sp.clone()]) {
                self.warn(
                    arm.body.pos,
                    "Bu kol hiçbir zaman eşleşmez (önceki kollar kapsıyor)".into(),
                );
            }
            if arm.guard.is_none() {
                rows.push(vec![sp]);
            }
        }
        if let Some(w) = self.missing(&rows, 1) {
            self.warn(
                pos,
                format!(
                    "Eşleştirme kapsamlı değil; eşleşmeyen bir örnek: {}",
                    show_sp(&w[0], false)
                ),
            );
        }
    }

    fn walk(&mut self, e: &Expr) {
        match &e.k {
            E::Int(_) | E::Float(_) | E::Str(_) | E::Bool(_) | E::Unit | E::Var(_) | E::Con(_) => {}
            E::Tuple(es) => es.iter().for_each(|x| self.walk(x)),
            E::App(f, a) => {
                self.walk(f);
                self.walk(a);
            }
            E::Fun(p, b) => {
                self.check_irrefutable(p, e.pos);
                self.walk(b);
            }
            E::Let(p, e1, e2) => {
                self.check_irrefutable(p, e1.pos);
                self.walk(e1);
                self.walk(e2);
            }
            E::LetRec(bs, body) => {
                bs.iter().for_each(|(_, x)| self.walk(x));
                self.walk(body);
            }
            E::If(c, t, f) => {
                self.walk(c);
                self.walk(t);
                self.walk(f);
            }
            E::Match(s, arms) => {
                self.walk(s);
                self.check_match(e.pos, arms);
                for a in arms {
                    if let Some(g) = &a.guard {
                        self.walk(g);
                    }
                    self.walk(&a.body);
                }
            }
            E::Seq(a, b) => {
                self.walk(a);
                self.walk(b);
            }
            E::Annot(x, _) => self.walk(x),
        }
    }
}

/// Bir üst düzey öğedeki tüm eşleştirmeleri denetler ve uyarıları döndürür.
pub fn check_item(inf: &Infer, item: &Item) -> Vec<(Pos, String)> {
    let mut c = Checker {
        inf,
        out: Vec::new(),
    };
    match item {
        Item::Expr(e) => c.walk(e),
        Item::Let(p, e) => {
            c.check_irrefutable(p, e.pos);
            c.walk(e);
        }
        Item::LetRec(bs) => bs.iter().for_each(|(_, e)| c.walk(e)),
        Item::Type(_) => {}
    }
    c.out
}
