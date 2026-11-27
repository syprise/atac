//! Hindley-Milner tip çıkarımı (seviye tabanlı genelleme, value restriction).

use crate::parser::Parser;
use crate::syntax::*;
use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;

pub type TyRef = Rc<RefCell<TV>>;

pub enum TV {
    Unbound(u32, u32), // (id, seviye)
    Link(Type),
}

#[derive(Clone)]
pub enum Type {
    Var(TyRef),
    Gen(u32),
    Con(String, Vec<Type>),
    Arrow(Rc<Type>, Rc<Type>),
    Tuple(Vec<Type>),
}

#[derive(Clone)]
pub struct Scheme {
    pub n: u32,
    pub ty: Type,
}

pub fn arrow(a: Type, b: Type) -> Type {
    Type::Arrow(Rc::new(a), Rc::new(b))
}
pub fn t0(n: &str) -> Type {
    Type::Con(n.to_string(), vec![])
}
pub fn t_list(a: Type) -> Type {
    Type::Con("list".into(), vec![a])
}

pub fn repr(t: &Type) -> Type {
    if let Type::Var(r) = t {
        let next = match &*r.borrow() {
            TV::Link(l) => Some(l.clone()),
            _ => None,
        };
        if let Some(l) = next {
            let res = repr(&l);
            *r.borrow_mut() = TV::Link(res.clone());
            return res;
        }
    }
    t.clone()
}

// ---------------------------------------------------------------- yazdırma

pub struct Namer {
    names: HashMap<u64, String>,
    weak: bool,
}

impl Namer {
    pub fn new() -> Namer {
        Namer {
            names: HashMap::new(),
            weak: false,
        }
    }
    /// Çözülmemiş (genelleştirilmemiş) değişkenleri `'_a` olarak gösterir.
    pub fn new_weak() -> Namer {
        Namer {
            names: HashMap::new(),
            weak: true,
        }
    }
    fn name(&mut self, key: u64) -> String {
        if let Some(n) = self.names.get(&key) {
            return n.clone();
        }
        let n = self.names.len();
        let c = (b'a' + (n % 26) as u8) as char;
        let weak = self.weak && key < (1u64 << 32);
        let q = if weak { "'_" } else { "'" };
        let s = if n < 26 {
            format!("{}{}", q, c)
        } else {
            format!("{}{}{}", q, c, n / 26)
        };
        self.names.insert(key, s.clone());
        s
    }
}

pub fn show_type(t: &Type, nm: &mut Namer) -> String {
    show(t, nm, 0)
}

pub fn show_scheme(s: &Scheme) -> String {
    show(&s.ty, &mut Namer::new_weak(), 0)
}

fn show(t: &Type, nm: &mut Namer, prec: u8) -> String {
    match repr(t) {
        Type::Var(r) => {
            let id = match &*r.borrow() {
                TV::Unbound(i, _) => *i,
                TV::Link(_) => unreachable!(),
            };
            nm.name(id as u64)
        }
        Type::Gen(i) => nm.name((1u64 << 32) + i as u64),
        Type::Con(n, args) => match args.len() {
            0 => n,
            1 => format!("{} {}", show(&args[0], nm, 2), n),
            _ => {
                let parts: Vec<String> = args.iter().map(|a| show(a, nm, 0)).collect();
                format!("({}) {}", parts.join(", "), n)
            }
        },
        Type::Arrow(a, b) => {
            let s = format!("{} -> {}", show(&a, nm, 1), show(&b, nm, 0));
            if prec > 0 {
                format!("({})", s)
            } else {
                s
            }
        }
        Type::Tuple(ts) => {
            let parts: Vec<String> = ts.iter().map(|a| show(a, nm, 2)).collect();
            let s = parts.join(" * ");
            if prec > 1 {
                format!("({})", s)
            } else {
                s
            }
        }
    }
}

// ---------------------------------------------------------------- bilgi tabloları

pub struct TypeError {
    pub msg: String,
    pub pos: Pos,
}

fn terr<T>(pos: Pos, msg: impl Into<String>) -> Result<T, TypeError> {
    Err(TypeError {
        msg: msg.into(),
        pos,
    })
}

#[derive(Clone)]
pub struct CtorInfo {
    pub ty_name: String,
    pub n: u32,
    pub arg: Option<Type>,
    pub res: Type,
}

pub struct TyConInfo {
    pub arity: usize,
    pub alias: Option<(Vec<String>, TypeExpr)>,
    pub ctors: Vec<Sym>,
}

enum UErr {
    Mismatch,
    Occurs,
}

pub enum ItemType {
    Values(Vec<(Sym, Scheme)>),
    Expr(Type),
    TypeDecl(String),
}

pub struct Infer {
    next_id: u32,
    level: u32,
    pub env: Vec<(Sym, Scheme)>,
    pub ctors: HashMap<Sym, CtorInfo>,
    pub tycons: HashMap<String, TyConInfo>,
}

fn is_value(e: &Expr) -> bool {
    match &e.k {
        E::Int(_) | E::Float(_) | E::Str(_) | E::Bool(_) | E::Unit => true,
        E::Var(_) | E::Con(_) | E::Fun(_, _) => true,
        E::Tuple(es) => es.iter().all(|x| is_value(x)),
        E::Annot(x, _) => is_value(x),
        // yapıcı uygulaması: Some 1, x :: xs
        E::App(f, a) => matches!(f.k, E::Con(_)) && is_value(a),
        _ => false,
    }
}

impl Infer {
    pub fn new() -> Infer {
        let mut inf = Infer {
            next_id: 0,
            level: 0,
            env: Vec::new(),
            ctors: HashMap::new(),
            tycons: HashMap::new(),
        };
        for (n, a) in [
            ("int", 0),
            ("float", 0),
            ("bool", 0),
            ("string", 0),
            ("unit", 0),
            ("list", 1),
            ("ref", 1),
        ] {
            inf.tycons.insert(
                n.to_string(),
                TyConInfo {
                    arity: a,
                    alias: None,
                    ctors: vec![],
                },
            );
        }
        let nil = Sym::new("[]");
        let cons = Sym::new("::");
        inf.tycons.get_mut("list").unwrap().ctors = vec![nil, cons];
        let lst = Type::Con("list".into(), vec![Type::Gen(0)]);
        inf.ctors.insert(
            nil,
            CtorInfo {
                ty_name: "list".into(),
                n: 1,
                arg: None,
                res: lst.clone(),
            },
        );
        inf.ctors.insert(
            cons,
            CtorInfo {
                ty_name: "list".into(),
                n: 1,
                arg: Some(Type::Tuple(vec![Type::Gen(0), lst.clone()])),
                res: lst,
            },
        );
        inf
    }

    /// İmzası metin olarak verilen yerleşik bir değer tanıtır.
    pub fn add_builtin(&mut self, name: &str, sig: &str) {
        let mut p = Parser::new(sig).ok().expect("yerleşik imza sözcük hatası");
        let te = p.parse_type().ok().expect("yerleşik imza ayrıştırma hatası");
        self.level = 1;
        let mut vars = HashMap::new();
        let t = self
            .conv_type(&te, &mut vars, true, Pos::default())
            .ok()
            .expect("yerleşik imza tip hatası");
        self.level = 0;
        let s = self.generalize(&t);
        self.env.push((Sym::new(name), s));
    }

    // ------------------------------------------------------------ temel işlemler

    fn fresh(&mut self) -> Type {
        self.next_id += 1;
        Type::Var(Rc::new(RefCell::new(TV::Unbound(self.next_id, self.level))))
    }

    fn generalize(&self, t: &Type) -> Scheme {
        let mut map: HashMap<u32, u32> = HashMap::new();
        let ty = self.gen_walk(t, &mut map);
        Scheme {
            n: map.len() as u32,
            ty,
        }
    }

    fn gen_walk(&self, t: &Type, map: &mut HashMap<u32, u32>) -> Type {
        match repr(t) {
            Type::Var(r) => {
                let (id, lvl) = match &*r.borrow() {
                    TV::Unbound(i, l) => (*i, *l),
                    TV::Link(_) => unreachable!(),
                };
                if lvl > self.level {
                    let n = map.len() as u32;
                    let idx = *map.entry(id).or_insert(n);
                    Type::Gen(idx)
                } else {
                    Type::Var(r.clone())
                }
            }
            Type::Con(n, args) => {
                Type::Con(n, args.iter().map(|a| self.gen_walk(a, map)).collect())
            }
            Type::Arrow(a, b) => arrow(self.gen_walk(&a, map), self.gen_walk(&b, map)),
            Type::Tuple(ts) => Type::Tuple(ts.iter().map(|a| self.gen_walk(a, map)).collect()),
            g @ Type::Gen(_) => g,
        }
    }

    fn mono(t: Type) -> Scheme {
        Scheme { n: 0, ty: t }
    }

    fn lower_levels(&self, t: &Type) {
        match repr(t) {
            Type::Var(r) => {
                if let TV::Unbound(_, l) = &mut *r.borrow_mut() {
                    if *l > self.level {
                        *l = self.level;
                    }
                }
            }
            Type::Con(_, args) => args.iter().for_each(|a| self.lower_levels(a)),
            Type::Arrow(a, b) => {
                self.lower_levels(&a);
                self.lower_levels(&b);
            }
            Type::Tuple(ts) => ts.iter().for_each(|a| self.lower_levels(a)),
            Type::Gen(_) => {}
        }
    }

    fn subst(t: &Type, vars: &[Type]) -> Type {
        match repr(t) {
            Type::Gen(i) => vars[i as usize].clone(),
            Type::Con(n, args) => Type::Con(n, args.iter().map(|a| Self::subst(a, vars)).collect()),
            Type::Arrow(a, b) => arrow(Self::subst(&a, vars), Self::subst(&b, vars)),
            Type::Tuple(ts) => Type::Tuple(ts.iter().map(|a| Self::subst(a, vars)).collect()),
            v @ Type::Var(_) => v,
        }
    }

    fn instantiate(&mut self, s: &Scheme) -> Type {
        if s.n == 0 {
            return s.ty.clone();
        }
        let vars: Vec<Type> = (0..s.n).map(|_| self.fresh()).collect();
        Self::subst(&s.ty, &vars)
    }

    // ------------------------------------------------------------ birleştirme

    fn unify(&mut self, a: &Type, b: &Type) -> Result<(), UErr> {
        let a = repr(a);
        let b = repr(b);
        match (&a, &b) {
            (Type::Var(x), Type::Var(y)) if Rc::ptr_eq(x, y) => Ok(()),
            (Type::Var(x), _) => self.bind(x, &b),
            (_, Type::Var(y)) => self.bind(y, &a),
            (Type::Con(n1, a1), Type::Con(n2, a2)) if n1 == n2 && a1.len() == a2.len() => {
                for (p, q) in a1.iter().zip(a2.iter()) {
                    self.unify(p, q)?;
                }
                Ok(())
            }
            (Type::Arrow(a1, b1), Type::Arrow(a2, b2)) => {
                self.unify(a1, a2)?;
                self.unify(b1, b2)
            }
            (Type::Tuple(x), Type::Tuple(y)) if x.len() == y.len() => {
                for (p, q) in x.iter().zip(y.iter()) {
                    self.unify(p, q)?;
                }
                Ok(())
            }
            _ => Err(UErr::Mismatch),
        }
    }

    fn bind(&mut self, v: &TyRef, t: &Type) -> Result<(), UErr> {
        let level = match &*v.borrow() {
            TV::Unbound(_, l) => *l,
            TV::Link(_) => unreachable!(),
        };
        Self::occurs_adjust(v, level, t)?;
        *v.borrow_mut() = TV::Link(t.clone());
        Ok(())
    }

    fn occurs_adjust(v: &TyRef, level: u32, t: &Type) -> Result<(), UErr> {
        match repr(t) {
            Type::Var(r) => {
                if Rc::ptr_eq(&r, v) {
                    return Err(UErr::Occurs);
                }
                if let TV::Unbound(_, l) = &mut *r.borrow_mut() {
                    if *l > level {
                        *l = level;
                    }
                }
                Ok(())
            }
            Type::Con(_, args) => {
                for a in &args {
                    Self::occurs_adjust(v, level, a)?;
                }
                Ok(())
            }
            Type::Arrow(a, b) => {
                Self::occurs_adjust(v, level, &a)?;
                Self::occurs_adjust(v, level, &b)
            }
            Type::Tuple(ts) => {
                for a in &ts {
                    Self::occurs_adjust(v, level, a)?;
                }
                Ok(())
            }
            Type::Gen(_) => Ok(()),
        }
    }

    fn unify_at(&mut self, pos: Pos, expected: &Type, actual: &Type) -> Result<(), TypeError> {
        match self.unify(expected, actual) {
            Ok(()) => Ok(()),
            Err(e) => {
                let mut nm = Namer::new();
                let a = show_type(actual, &mut nm);
                let x = show_type(expected, &mut nm);
                let msg = match e {
                    UErr::Occurs => format!(
                        "Bu ifade sonsuz (özyinelemeli) bir tip oluşturur: `{}` ile `{}` birleştirilemez",
                        a, x
                    ),
                    UErr::Mismatch => {
                        format!("Bu ifadenin tipi `{}` ama `{}` bekleniyordu", a, x)
                    }
                };
                terr(pos, msg)
            }
        }
    }

    // ------------------------------------------------------------ tip ifadeleri

    fn conv_type(
        &mut self,
        te: &TypeExpr,
        vars: &mut HashMap<String, Type>,
        allow_new: bool,
        pos: Pos,
    ) -> Result<Type, TypeError> {
        match te {
            TypeExpr::Var(v) => {
                if let Some(t) = vars.get(v) {
                    Ok(t.clone())
                } else if allow_new {
                    let t = self.fresh();
                    vars.insert(v.clone(), t.clone());
                    Ok(t)
                } else {
                    terr(pos, format!("'{} tip değişkeni tanımlı değil", v))
                }
            }
            TypeExpr::Arrow(a, b) => {
                let a = self.conv_type(a, vars, allow_new, pos)?;
                let b = self.conv_type(b, vars, allow_new, pos)?;
                Ok(arrow(a, b))
            }
            TypeExpr::Tuple(ts) => {
                let mut out = Vec::new();
                for t in ts {
                    out.push(self.conv_type(t, vars, allow_new, pos)?);
                }
                Ok(Type::Tuple(out))
            }
            TypeExpr::Con(name, args) => {
                let (arity, alias) = match self.tycons.get(name) {
                    Some(i) => (i.arity, i.alias.clone()),
                    None => return terr(pos, format!("`{}` adlı tip tanımlı değil", name)),
                };
                if args.len() != arity {
                    return terr(
                        pos,
                        format!(
                            "`{}` tipi {} tip argümanı alır, {} verildi",
                            name,
                            arity,
                            args.len()
                        ),
                    );
                }
                let mut targs = Vec::new();
                for a in args {
                    targs.push(self.conv_type(a, vars, allow_new, pos)?);
                }
                match alias {
                    Some((params, body)) => {
                        let mut m: HashMap<String, Type> = HashMap::new();
                        for (p, t) in params.iter().zip(targs.into_iter()) {
                            m.insert(p.clone(), t);
                        }
                        self.conv_type(&body, &mut m, false, pos)
                    }
                    None => Ok(Type::Con(name.clone(), targs)),
                }
            }
        }
    }

    // ------------------------------------------------------------ desenler

    fn infer_pat(
        &mut self,
        p: &Pat,
        expected: &Type,
        binds: &mut Vec<(Sym, Type)>,
        ctx: Pos,
    ) -> Result<(), TypeError> {
        match p {
            Pat::Wild => Ok(()),
            Pat::Var(x) => {
                if binds.iter().any(|(y, _)| y == x) {
                    return terr(ctx, format!("`{}` bu desende birden fazla kez bağlanıyor", x));
                }
                binds.push((*x, expected.clone()));
                Ok(())
            }
            Pat::Int(_) => self.unify_at(ctx, expected, &t0("int")),
            Pat::Str(_) => self.unify_at(ctx, expected, &t0("string")),
            Pat::Bool(_) => self.unify_at(ctx, expected, &t0("bool")),
            Pat::Unit => self.unify_at(ctx, expected, &t0("unit")),
            Pat::Tuple(ps) => {
                let vars: Vec<Type> = ps.iter().map(|_| self.fresh()).collect();
                self.unify_at(ctx, expected, &Type::Tuple(vars.clone()))?;
                for (p, v) in ps.iter().zip(vars.iter()) {
                    self.infer_pat(p, v, binds, ctx)?;
                }
                Ok(())
            }
            Pat::Or(l, r) => {
                let mut b1 = Vec::new();
                let mut b2 = Vec::new();
                self.infer_pat(l, expected, &mut b1, ctx)?;
                self.infer_pat(r, expected, &mut b2, ctx)?;
                for (x, t1) in &b1 {
                    match b2.iter().find(|(y, _)| y == x) {
                        Some((_, t2)) => self.unify_at(ctx, t1, t2)?,
                        None => {
                            return terr(ctx, format!("`{}` or-desenin her iki tarafında da bağlanmalı", x))
                        }
                    }
                }
                for (y, _) in &b2 {
                    if !b1.iter().any(|(x, _)| x == y) {
                        return terr(ctx, format!("`{}` or-desenin her iki tarafında da bağlanmalı", y));
                    }
                }
                for (x, t) in b1 {
                    if binds.iter().any(|(y, _)| *y == x) {
                        return terr(ctx, format!("`{}` bu desende birden fazla kez bağlanıyor", x));
                    }
                    binds.push((x, t));
                }
                Ok(())
            }
            Pat::Annot(p, te) => {
                let mut vars = HashMap::new();
                let t = self.conv_type(te, &mut vars, true, ctx)?;
                self.unify_at(ctx, &t, expected)?;
                self.infer_pat(p, expected, binds, ctx)
            }
            Pat::Con(c, arg, pos) => {
                let info = match self.ctors.get(c) {
                    Some(i) => i.clone(),
                    None => return terr(*pos, format!("`{}` adlı yapıcı tanımlı değil", c)),
                };
                let vars: Vec<Type> = (0..info.n).map(|_| self.fresh()).collect();
                let res = Self::subst(&info.res, &vars);
                self.unify_at(*pos, expected, &res)?;
                match (&info.arg, arg) {
                    (None, None) => Ok(()),
                    (Some(a), Some(p)) => {
                        let at = Self::subst(a, &vars);
                        self.infer_pat(p, &at, binds, *pos)
                    }
                    (Some(_), None) => terr(*pos, format!("`{}` yapıcısı bir argüman almalı", c)),
                    (None, Some(_)) => {
                        terr(*pos, format!("`{}` yapıcısı argüman almaz", c))
                    }
                }
            }
        }
    }

    // ------------------------------------------------------------ ifadeler

    fn lookup(&self, x: Sym) -> Option<Scheme> {
        self.env
            .iter()
            .rev()
            .find(|(y, _)| *y == x)
            .map(|(_, s)| s.clone())
    }

    fn bind_let(&mut self, p: &Pat, e: &Expr, t1: Type) -> Result<Vec<(Sym, Scheme)>, TypeError> {
        if let Pat::Var(x) = p {
            let s = if is_value(e) {
                self.generalize(&t1)
            } else {
                self.lower_levels(&t1);
                Self::mono(t1)
            };
            return Ok(vec![(*x, s)]);
        }
        let tp = self.fresh();
        let mut binds = Vec::new();
        self.infer_pat(p, &tp, &mut binds, e.pos)?;
        self.unify_at(e.pos, &tp, &t1)?;
        Ok(binds
            .into_iter()
            .map(|(x, t)| {
                self.lower_levels(&t);
                (x, Self::mono(t))
            })
            .collect())
    }

    fn rec_group(&mut self, binds: &[(Sym, ExprRef)]) -> Result<Vec<(Sym, Scheme)>, TypeError> {
        let base = self.env.len();
        self.level += 1;
        let vars: Vec<Type> = binds.iter().map(|_| self.fresh()).collect();
        for ((x, _), v) in binds.iter().zip(vars.iter()) {
            self.env.push((*x, Self::mono(v.clone())));
        }
        for ((_, e), v) in binds.iter().zip(vars.iter()) {
            let t = self.infer(e)?;
            self.unify_at(e.pos, v, &t)?;
        }
        self.level -= 1;
        self.env.truncate(base);
        let all_values = binds.iter().all(|(_, e)| is_value(e));
        Ok(binds
            .iter()
            .zip(vars.iter())
            .map(|((x, _), v)| {
                let s = if all_values {
                    self.generalize(v)
                } else {
                    self.lower_levels(v);
                    Self::mono(v.clone())
                };
                (*x, s)
            })
            .collect())
    }

    pub fn infer(&mut self, e: &Expr) -> Result<Type, TypeError> {
        match &e.k {
            E::Int(_) => Ok(t0("int")),
            E::Float(_) => Ok(t0("float")),
            E::Str(_) => Ok(t0("string")),
            E::Bool(_) => Ok(t0("bool")),
            E::Unit => Ok(t0("unit")),
            E::Var(x) => match self.lookup(*x) {
                Some(s) => Ok(self.instantiate(&s)),
                None => terr(e.pos, format!("`{}` değişkeni tanımlı değil", x)),
            },
            E::Con(c) => {
                let info = match self.ctors.get(c) {
                    Some(i) => i.clone(),
                    None => return terr(e.pos, format!("`{}` adlı yapıcı tanımlı değil", c)),
                };
                let vars: Vec<Type> = (0..info.n).map(|_| self.fresh()).collect();
                let res = Self::subst(&info.res, &vars);
                Ok(match &info.arg {
                    Some(a) => arrow(Self::subst(a, &vars), res),
                    None => res,
                })
            }
            E::Tuple(es) => {
                let mut ts = Vec::new();
                for x in es {
                    ts.push(self.infer(x)?);
                }
                Ok(Type::Tuple(ts))
            }
            E::App(f, a) => {
                let tf = repr(&self.infer(f)?);
                match tf {
                    Type::Arrow(p, r) => {
                        let ta = self.infer(a)?;
                        self.unify_at(a.pos, &p, &ta)?;
                        Ok((*r).clone())
                    }
                    Type::Var(_) => {
                        let ta = self.infer(a)?;
                        let tr = self.fresh();
                        self.unify_at(f.pos, &tf, &arrow(ta, tr.clone()))?;
                        Ok(tr)
                    }
                    other => {
                        let mut nm = Namer::new();
                        terr(
                            f.pos,
                            format!(
                                "Bu ifade bir fonksiyon değil, tipi `{}`; ama argümana uygulanıyor",
                                show_type(&other, &mut nm)
                            ),
                        )
                    }
                }
            }
            E::Fun(p, body) => {
                let tp = self.fresh();
                let mut binds = Vec::new();
                self.infer_pat(p, &tp, &mut binds, e.pos)?;
                let base = self.env.len();
                for (x, t) in binds {
                    self.env.push((x, Self::mono(t)));
                }
                let tb = self.infer(body);
                self.env.truncate(base);
                Ok(arrow(tp, tb?))
            }
            E::Let(p, e1, e2) => {
                self.level += 1;
                let t1 = self.infer(e1)?;
                self.level -= 1;
                let schemes = self.bind_let(p, e1, t1)?;
                let base = self.env.len();
                for (x, s) in schemes {
                    self.env.push((x, s));
                }
                let r = self.infer(e2);
                self.env.truncate(base);
                r
            }
            E::LetRec(binds, body) => {
                let schemes = self.rec_group(binds)?;
                let base = self.env.len();
                for (x, s) in schemes {
                    self.env.push((x, s));
                }
                let r = self.infer(body);
                self.env.truncate(base);
                r
            }
            E::If(c, t, f) => {
                let tc = self.infer(c)?;
                self.unify_at(c.pos, &t0("bool"), &tc)?;
                let tt = self.infer(t)?;
                let tf = self.infer(f)?;
                self.unify_at(f.pos, &tt, &tf)?;
                Ok(tt)
            }
            E::Match(scrut, arms) => {
                let ts = self.infer(scrut)?;
                let tr = self.fresh();
                for arm in arms {
                    let mut binds = Vec::new();
                    self.infer_pat(&arm.pat, &ts, &mut binds, scrut.pos)?;
                    let base = self.env.len();
                    for (x, t) in binds {
                        self.env.push((x, Self::mono(t)));
                    }
                    if let Some(g) = &arm.guard {
                        let tg = self.infer(g)?;
                        self.unify_at(g.pos, &t0("bool"), &tg)?;
                    }
                    let tb = self.infer(&arm.body)?;
                    self.unify_at(arm.body.pos, &tr, &tb)?;
                    self.env.truncate(base);
                }
                Ok(tr)
            }
            E::Seq(a, b) => {
                self.infer(a)?;
                self.infer(b)
            }
            E::Annot(x, te) => {
                let t = self.infer(x)?;
                let mut vars = HashMap::new();
                let ta = self.conv_type(te, &mut vars, true, e.pos)?;
                self.unify_at(x.pos, &ta, &t)?;
                Ok(ta)
            }
        }
    }

    // ------------------------------------------------------------ üst düzey

    pub fn check_item(&mut self, item: &Item) -> Result<ItemType, TypeError> {
        let env_len = self.env.len();
        let level = self.level;
        let r = self.check_item_inner(item);
        if r.is_err() {
            self.env.truncate(env_len);
            self.level = level;
        }
        r
    }

    fn check_item_inner(&mut self, item: &Item) -> Result<ItemType, TypeError> {
        match item {
            Item::Expr(e) => {
                self.level += 1;
                let t = self.infer(e);
                self.level -= 1;
                Ok(ItemType::Expr(t?))
            }
            Item::Let(p, e) => {
                self.level += 1;
                let t1 = self.infer(e);
                self.level -= 1;
                let schemes = self.bind_let(p, e, t1?)?;
                for (x, s) in &schemes {
                    self.env.push((*x, s.clone()));
                }
                Ok(ItemType::Values(schemes))
            }
            Item::LetRec(binds) => {
                let schemes = self.rec_group(binds)?;
                for (x, s) in &schemes {
                    self.env.push((*x, s.clone()));
                }
                Ok(ItemType::Values(schemes))
            }
            Item::Type(d) => self.declare_type(d),
        }
    }

    fn declare_type(&mut self, d: &TypeDecl) -> Result<ItemType, TypeError> {
        let n = d.params.len();
        for (i, p) in d.params.iter().enumerate() {
            if d.params[..i].contains(p) {
                return terr(d.pos, format!("'{} tip parametresi tekrarlanıyor", p));
            }
        }
        match &d.body {
            TypeBody::Alias(te) => {
                self.tycons.insert(
                    d.name.clone(),
                    TyConInfo {
                        arity: n,
                        alias: Some((d.params.clone(), te.clone())),
                        ctors: vec![],
                    },
                );
            }
            TypeBody::Variant(cs) => {
                self.tycons.insert(
                    d.name.clone(),
                    TyConInfo {
                        arity: n,
                        alias: None,
                        ctors: cs.iter().map(|(c, _)| *c).collect(),
                    },
                );
                let mut vars = HashMap::new();
                for (i, p) in d.params.iter().enumerate() {
                    vars.insert(p.clone(), Type::Gen(i as u32));
                }
                let res = Type::Con(
                    d.name.clone(),
                    (0..n).map(|i| Type::Gen(i as u32)).collect(),
                );
                for (c, arg) in cs {
                    let a = match arg {
                        Some(te) => Some(self.conv_type(te, &mut vars, false, d.pos)?),
                        None => None,
                    };
                    self.ctors.insert(
                        *c,
                        CtorInfo {
                            ty_name: d.name.clone(),
                            n: n as u32,
                            arg: a,
                            res: res.clone(),
                        },
                    );
                }
            }
        }
        Ok(ItemType::TypeDecl(d.name.clone()))
    }
}
