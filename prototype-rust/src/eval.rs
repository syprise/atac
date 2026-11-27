//! Yorumlayıcı: değerler, ortam, yerleşik fonksiyonlar ve kuyruk çağrısı
//! optimizasyonlu değerlendirme döngüsü.

use crate::syntax::*;
use std::cell::{Cell, RefCell};
use std::cmp::Ordering;
use std::collections::HashMap;
use std::io::Write;
use std::rc::Rc;

// ---------------------------------------------------------------- değerler

pub struct RtError(pub String);

type PrimFn = fn(&[Value]) -> Result<Value, RtError>;

pub struct PrimVal {
    name: &'static str,
    arity: usize,
    f: PrimFn,
    args: Vec<Value>,
}

pub struct Closure {
    fun: ExprRef,
    env: Env,
}

#[derive(Clone)]
pub enum Value {
    Int(i64),
    Float(f64),
    Bool(bool),
    Str(Rc<str>),
    Unit,
    Tuple(Rc<Vec<Value>>),
    Con(Sym, u32, Option<Rc<Value>>),
    Closure(Rc<Closure>),
    ConFn(Sym, u32),
    Prim(Rc<PrimVal>),
    Ref(Rc<RefCell<Value>>),
}

// ---------------------------------------------------------------- ortam

#[derive(Clone)]
pub struct Env(Option<Rc<Node>>);

pub struct Node {
    name: Sym,
    val: RefCell<Value>,
    next: Env,
}

impl Env {
    pub fn empty() -> Env {
        Env(None)
    }
    fn push(&self, name: Sym, v: Value) -> Env {
        Env(Some(Rc::new(Node {
            name,
            val: RefCell::new(v),
            next: self.clone(),
        })))
    }
    fn lookup(&self, x: Sym) -> Option<Value> {
        let mut cur = &self.0;
        while let Some(n) = cur {
            if n.name == x {
                return Some(n.val.borrow().clone());
            }
            cur = &n.next.0;
        }
        None
    }
}

// ---------------------------------------------------------------- yardımcılar

fn rt<T>(msg: impl Into<String>) -> Result<T, RtError> {
    Err(RtError(msg.into()))
}

fn vint(v: &Value) -> i64 {
    match v {
        Value::Int(n) => *n,
        _ => panic!("iç hata: int bekleniyordu"),
    }
}
fn vflt(v: &Value) -> f64 {
    match v {
        Value::Float(n) => *n,
        _ => panic!("iç hata: float bekleniyordu"),
    }
}
fn vstr(v: &Value) -> &str {
    match v {
        Value::Str(s) => s,
        _ => panic!("iç hata: string bekleniyordu"),
    }
}
fn vbool(v: &Value) -> bool {
    match v {
        Value::Bool(b) => *b,
        _ => panic!("iç hata: bool bekleniyordu"),
    }
}

pub fn fmt_float(f: f64) -> String {
    if f.is_nan() {
        "nan".into()
    } else if f.is_infinite() {
        if f > 0.0 { "inf".into() } else { "-inf".into() }
    } else {
        let s = format!("{}", f);
        if s.contains('.') || s.contains('e') {
            s
        } else {
            format!("{}.", s)
        }
    }
}

fn compare(a: &Value, b: &Value) -> Result<Ordering, RtError> {
    match (a, b) {
        (Value::Int(x), Value::Int(y)) => Ok(x.cmp(y)),
        (Value::Float(x), Value::Float(y)) => Ok(x.partial_cmp(y).unwrap_or(Ordering::Equal)),
        (Value::Bool(x), Value::Bool(y)) => Ok(x.cmp(y)),
        (Value::Str(x), Value::Str(y)) => Ok(x.cmp(y)),
        (Value::Unit, Value::Unit) => Ok(Ordering::Equal),
        (Value::Tuple(x), Value::Tuple(y)) => {
            for (p, q) in x.iter().zip(y.iter()) {
                let o = compare(p, q)?;
                if o != Ordering::Equal {
                    return Ok(o);
                }
            }
            Ok(Ordering::Equal)
        }
        (Value::Con(_, t1, a1), Value::Con(_, t2, a2)) => {
            if t1 != t2 {
                return Ok(t1.cmp(t2));
            }
            match (a1, a2) {
                (Some(x), Some(y)) => compare(x, y),
                _ => Ok(Ordering::Equal),
            }
        }
        (Value::Ref(x), Value::Ref(y)) => compare(&x.borrow(), &y.borrow()),
        _ => rt("fonksiyon değerleri karşılaştırılamaz"),
    }
}

fn list_to_vec(v: &Value) -> Vec<Value> {
    let mut out = Vec::new();
    let mut cur = v.clone();
    loop {
        let next = match &cur {
            Value::Con(_, _, Some(arg)) => match &**arg {
                Value::Tuple(parts) if parts.len() == 2 => {
                    out.push(parts[0].clone());
                    parts[1].clone()
                }
                _ => break,
            },
            _ => break,
        };
        cur = next;
    }
    out
}

pub fn show_value(v: &Value) -> String {
    show_v(v, false)
}

fn show_v(v: &Value, atomic: bool) -> String {
    match v {
        Value::Int(n) => {
            if *n < 0 && atomic {
                format!("({})", n)
            } else {
                n.to_string()
            }
        }
        Value::Float(f) => {
            if *f < 0.0 && atomic {
                format!("({})", fmt_float(*f))
            } else {
                fmt_float(*f)
            }
        }
        Value::Bool(b) => b.to_string(),
        Value::Str(s) => format!("{:?}", &**s),
        Value::Unit => "()".into(),
        Value::Tuple(vs) => {
            let parts: Vec<String> = vs.iter().map(|x| show_v(x, false)).collect();
            format!("({})", parts.join(", "))
        }
        Value::Con(c, _, arg) => {
            let name = c.name();
            if name == "[]" || name == "::" {
                let items: Vec<String> = list_to_vec(v).iter().map(|x| show_v(x, false)).collect();
                return format!("[{}]", items.join("; "));
            }
            match arg {
                None => name,
                Some(a) => {
                    let s = format!("{} {}", name, show_v(a, true));
                    if atomic {
                        format!("({})", s)
                    } else {
                        s
                    }
                }
            }
        }
        Value::Closure(_) | Value::Prim(_) | Value::ConFn(_, _) => "<fun>".into(),
        Value::Ref(r) => format!("{{contents = {}}}", show_v(&r.borrow(), false)),
    }
}

// ---------------------------------------------------------------- yerleşikler

pub struct PrimDef {
    pub name: &'static str,
    pub sig: &'static str,
    pub arity: usize,
    pub f: PrimFn,
}

macro_rules! prim {
    ($name:expr, $sig:expr, $arity:expr, $f:expr) => {
        PrimDef {
            name: $name,
            sig: $sig,
            arity: $arity,
            f: $f,
        }
    };
}

pub fn prim_defs() -> Vec<PrimDef> {
    vec![
        prim!("+", "int -> int -> int", 2, |a| Ok(Value::Int(vint(&a[0]).wrapping_add(vint(&a[1]))))),
        prim!("-", "int -> int -> int", 2, |a| Ok(Value::Int(vint(&a[0]).wrapping_sub(vint(&a[1]))))),
        prim!("*", "int -> int -> int", 2, |a| Ok(Value::Int(vint(&a[0]).wrapping_mul(vint(&a[1]))))),
        prim!("/", "int -> int -> int", 2, |a| {
            let d = vint(&a[1]);
            if d == 0 { rt("Division_by_zero") } else { Ok(Value::Int(vint(&a[0]).wrapping_div(d))) }
        }),
        prim!("mod", "int -> int -> int", 2, |a| {
            let d = vint(&a[1]);
            if d == 0 { rt("Division_by_zero") } else { Ok(Value::Int(vint(&a[0]).wrapping_rem(d))) }
        }),
        prim!("~-", "int -> int", 1, |a| Ok(Value::Int(vint(&a[0]).wrapping_neg()))),
        prim!("+.", "float -> float -> float", 2, |a| Ok(Value::Float(vflt(&a[0]) + vflt(&a[1])))),
        prim!("-.", "float -> float -> float", 2, |a| Ok(Value::Float(vflt(&a[0]) - vflt(&a[1])))),
        prim!("*.", "float -> float -> float", 2, |a| Ok(Value::Float(vflt(&a[0]) * vflt(&a[1])))),
        prim!("/.", "float -> float -> float", 2, |a| Ok(Value::Float(vflt(&a[0]) / vflt(&a[1])))),
        prim!("~-.", "float -> float", 1, |a| Ok(Value::Float(-vflt(&a[0])))),
        prim!("sqrt", "float -> float", 1, |a| Ok(Value::Float(vflt(&a[0]).sqrt()))),
        prim!("^", "string -> string -> string", 2, |a| {
            let mut s = String::from(vstr(&a[0]));
            s.push_str(vstr(&a[1]));
            Ok(Value::Str(Rc::from(s.as_str())))
        }),
        prim!("=", "'a -> 'a -> bool", 2, |a| Ok(Value::Bool(compare(&a[0], &a[1])? == Ordering::Equal))),
        prim!("<>", "'a -> 'a -> bool", 2, |a| Ok(Value::Bool(compare(&a[0], &a[1])? != Ordering::Equal))),
        prim!("<", "'a -> 'a -> bool", 2, |a| Ok(Value::Bool(compare(&a[0], &a[1])? == Ordering::Less))),
        prim!(">", "'a -> 'a -> bool", 2, |a| Ok(Value::Bool(compare(&a[0], &a[1])? == Ordering::Greater))),
        prim!("<=", "'a -> 'a -> bool", 2, |a| Ok(Value::Bool(compare(&a[0], &a[1])? != Ordering::Greater))),
        prim!(">=", "'a -> 'a -> bool", 2, |a| Ok(Value::Bool(compare(&a[0], &a[1])? != Ordering::Less))),
        prim!("compare", "'a -> 'a -> int", 2, |a| {
            Ok(Value::Int(match compare(&a[0], &a[1])? {
                Ordering::Less => -1,
                Ordering::Equal => 0,
                Ordering::Greater => 1,
            }))
        }),
        prim!("not", "bool -> bool", 1, |a| Ok(Value::Bool(!vbool(&a[0])))),
        prim!("print_string", "string -> unit", 1, |a| {
            print!("{}", vstr(&a[0]));
            Ok(Value::Unit)
        }),
        prim!("print_endline", "string -> unit", 1, |a| {
            println!("{}", vstr(&a[0]));
            Ok(Value::Unit)
        }),
        prim!("print_int", "int -> unit", 1, |a| {
            print!("{}", vint(&a[0]));
            Ok(Value::Unit)
        }),
        prim!("print_float", "float -> unit", 1, |a| {
            print!("{}", fmt_float(vflt(&a[0])));
            Ok(Value::Unit)
        }),
        prim!("print_newline", "unit -> unit", 1, |_| {
            println!();
            Ok(Value::Unit)
        }),
        prim!("string_of_int", "int -> string", 1, |a| Ok(Value::Str(Rc::from(vint(&a[0]).to_string().as_str())))),
        prim!("string_of_float", "float -> string", 1, |a| Ok(Value::Str(Rc::from(fmt_float(vflt(&a[0])).as_str())))),
        prim!("int_of_string", "string -> int", 1, |a| match vstr(&a[0]).trim().parse::<i64>() {
            Ok(n) => Ok(Value::Int(n)),
            Err(_) => rt("Failure: int_of_string"),
        }),
        prim!("float_of_int", "int -> float", 1, |a| Ok(Value::Float(vint(&a[0]) as f64))),
        prim!("int_of_float", "float -> int", 1, |a| Ok(Value::Int(vflt(&a[0]) as i64))),
        prim!("String.length", "string -> int", 1, |a| Ok(Value::Int(vstr(&a[0]).chars().count() as i64))),
        prim!("String.sub", "string -> int -> int -> string", 3, |a| {
            let chars: Vec<char> = vstr(&a[0]).chars().collect();
            let (start, len) = (vint(&a[1]), vint(&a[2]));
            if start < 0 || len < 0 || (start + len) as usize > chars.len() {
                return rt("Invalid_argument: String.sub");
            }
            let s: String = chars[start as usize..(start + len) as usize].iter().collect();
            Ok(Value::Str(Rc::from(s.as_str())))
        }),
        prim!("String.concat", "string -> string list -> string", 2, |a| {
            let parts: Vec<String> = list_to_vec(&a[1]).iter().map(|v| vstr(v).to_string()).collect();
            Ok(Value::Str(Rc::from(parts.join(vstr(&a[0])).as_str())))
        }),
        prim!("ref", "'a -> 'a ref", 1, |a| Ok(Value::Ref(Rc::new(RefCell::new(a[0].clone()))))),
        prim!("!", "'a ref -> 'a", 1, |a| match &a[0] {
            Value::Ref(r) => Ok(r.borrow().clone()),
            _ => rt("iç hata: ref bekleniyordu"),
        }),
        prim!(":=", "'a ref -> 'a -> unit", 2, |a| match &a[0] {
            Value::Ref(r) => {
                *r.borrow_mut() = a[1].clone();
                Ok(Value::Unit)
            }
            _ => rt("iç hata: ref bekleniyordu"),
        }),
        prim!("failwith", "string -> 'a", 1, |a| rt(format!("Failure: {}", vstr(&a[0])))),
        prim!("exit", "int -> 'a", 1, |a| {
            let _ = std::io::stdout().flush();
            std::process::exit(vint(&a[0]) as i32)
        }),
    ]
}

// ---------------------------------------------------------------- yorumlayıcı

pub enum ItemValue {
    Values(Vec<(Sym, Value)>),
    Expr(Value),
    TypeDecl,
}

pub struct Interp {
    depth: Cell<usize>,
    pub max_depth: Cell<usize>,
    prims: Vec<Option<Value>>,
    shadowed: Vec<Cell<bool>>,
    ctor_info: HashMap<Sym, (u32, bool)>,
    pub env: Env,
}

fn match_pat(p: &Pat, v: &Value, out: &mut Vec<(Sym, Value)>) -> bool {
    match (p, v) {
        (Pat::Wild, _) => true,
        (Pat::Var(x), _) => {
            out.push((*x, v.clone()));
            true
        }
        (Pat::Int(n), Value::Int(m)) => n == m,
        (Pat::Str(s), Value::Str(t)) => **s == **t,
        (Pat::Bool(a), Value::Bool(b)) => a == b,
        (Pat::Unit, Value::Unit) => true,
        (Pat::Tuple(ps), Value::Tuple(vs)) => {
            ps.len() == vs.len() && ps.iter().zip(vs.iter()).all(|(p, v)| match_pat(p, v, out))
        }
        (Pat::Con(c, ap, _), Value::Con(d, _, av)) => {
            if c != d {
                return false;
            }
            match (ap, av) {
                (None, None) => true,
                (Some(p), Some(v)) => match_pat(p, v, out),
                _ => false,
            }
        }
        (Pat::Annot(p, _), _) => match_pat(p, v, out),
        (Pat::Or(l, r), _) => {
            let mut tmp = Vec::new();
            if match_pat(l, v, &mut tmp) {
                out.extend(tmp);
                true
            } else {
                match_pat(r, v, out)
            }
        }
        _ => false,
    }
}

impl Interp {
    pub fn new() -> Interp {
        let mut prims: Vec<Option<Value>> = Vec::new();
        for d in prim_defs() {
            let id = Sym::new(d.name).0 as usize;
            if prims.len() <= id {
                prims.resize(id + 1, None);
            }
            prims[id] = Some(Value::Prim(Rc::new(PrimVal {
                name: d.name,
                arity: d.arity,
                f: d.f,
                args: vec![],
            })));
        }
        let shadowed = (0..prims.len()).map(|_| Cell::new(false)).collect();
        let mut ctor_info = HashMap::new();
        ctor_info.insert(Sym::new("[]"), (0, false));
        ctor_info.insert(Sym::new("::"), (1, true));
        Interp {
            depth: Cell::new(0),
            max_depth: Cell::new(usize::MAX),
            prims,
            shadowed,
            ctor_info,
            env: Env::empty(),
        }
    }

    fn bind(&self, env: &Env, x: Sym, v: Value) -> Env {
        let i = x.0 as usize;
        if i < self.shadowed.len() {
            self.shadowed[i].set(true);
        }
        env.push(x, v)
    }

    fn lookup(&self, x: Sym, env: &Env) -> Option<Value> {
        let i = x.0 as usize;
        if i < self.prims.len() && !self.shadowed[i].get() {
            if let Some(v) = &self.prims[i] {
                return Some(v.clone());
            }
        }
        env.lookup(x)
    }

    fn bind_pat(&self, p: &Pat, v: Value, env: &Env) -> Result<Env, RtError> {
        if let Pat::Var(x) = p {
            return Ok(self.bind(env, *x, v));
        }
        let mut b = Vec::new();
        if !match_pat(p, &v, &mut b) {
            return rt("Match_failure: desen değerle eşleşmedi");
        }
        let mut e = env.clone();
        for (x, val) in b {
            e = self.bind(&e, x, val);
        }
        Ok(e)
    }

    fn make_rec(&self, binds: &[(Sym, ExprRef)], env: &Env) -> Result<Env, RtError> {
        let mut cur = env.clone();
        let mut nodes = Vec::new();
        for (x, _) in binds {
            cur = self.bind(&cur, *x, Value::Unit);
            nodes.push(cur.0.clone().unwrap());
        }
        for ((_, e), node) in binds.iter().zip(nodes.iter()) {
            let v = self.eval(e.clone(), cur.clone())?;
            *node.val.borrow_mut() = v;
        }
        Ok(cur)
    }

    fn apply_prim(&self, p: &Rc<PrimVal>, arg: Value) -> Result<Value, RtError> {
        let mut args = p.args.clone();
        args.push(arg);
        if args.len() == p.arity {
            (p.f)(&args)
        } else {
            Ok(Value::Prim(Rc::new(PrimVal {
                name: p.name,
                arity: p.arity,
                f: p.f,
                args,
            })))
        }
    }

    #[inline(always)]
    pub fn eval(&self, expr: ExprRef, env: Env) -> Result<Value, RtError> {
        let d = self.depth.get();
        if d >= self.max_depth.get() {
            return rt("Stack_overflow: özyineleme çok derin");
        }
        self.depth.set(d + 1);
        let r = self.eval_inner(expr, env);
        self.depth.set(d);
        r
    }

    fn eval_inner(&self, expr: ExprRef, env: Env) -> Result<Value, RtError> {
        let mut expr = expr;
        let mut env = env;
        'outer: loop {
            let cur = expr.clone();
            match &cur.k {
                E::Int(n) => return Ok(Value::Int(*n)),
                E::Float(f) => return Ok(Value::Float(*f)),
                E::Str(s) => return Ok(Value::Str(s.clone())),
                E::Bool(b) => return Ok(Value::Bool(*b)),
                E::Unit => return Ok(Value::Unit),
                E::Var(x) => {
                    return match self.lookup(*x, &env) {
                        Some(v) => Ok(v),
                        None => rt(format!("iç hata: `{}` bulunamadı", x)),
                    }
                }
                E::Con(c) => {
                    let (tag, has) = self.ctor_info[c];
                    return Ok(if has {
                        Value::ConFn(*c, tag)
                    } else {
                        Value::Con(*c, tag, None)
                    });
                }
                E::Tuple(es) => {
                    let mut vs = Vec::with_capacity(es.len());
                    for x in es {
                        vs.push(self.eval(x.clone(), env.clone())?);
                    }
                    return Ok(Value::Tuple(Rc::new(vs)));
                }
                E::Fun(_, _) => {
                    return Ok(Value::Closure(Rc::new(Closure {
                        fun: cur.clone(),
                        env,
                    })))
                }
                E::Let(p, e1, e2) => {
                    let v = self.eval(e1.clone(), env.clone())?;
                    env = self.bind_pat(p, v, &env)?;
                    expr = e2.clone();
                    continue;
                }
                E::LetRec(binds, body) => {
                    env = self.make_rec(binds, &env)?;
                    expr = body.clone();
                    continue;
                }
                E::If(c, t, f) => {
                    let cv = self.eval(c.clone(), env.clone())?;
                    expr = if matches!(cv, Value::Bool(true)) {
                        t.clone()
                    } else {
                        f.clone()
                    };
                    continue;
                }
                E::Match(s, arms) => {
                    let v = self.eval(s.clone(), env.clone())?;
                    for arm in arms {
                        let mut b = Vec::new();
                        if match_pat(&arm.pat, &v, &mut b) {
                            let mut env2 = env.clone();
                            for (x, val) in b {
                                env2 = self.bind(&env2, x, val);
                            }
                            if let Some(g) = &arm.guard {
                                let gv = self.eval(g.clone(), env2.clone())?;
                                if !matches!(gv, Value::Bool(true)) {
                                    continue;
                                }
                            }
                            env = env2;
                            expr = arm.body.clone();
                            continue 'outer;
                        }
                    }
                    return rt("Match_failure: hiçbir desen eşleşmedi");
                }
                E::Seq(a, b) => {
                    self.eval(a.clone(), env.clone())?;
                    expr = b.clone();
                    continue;
                }
                E::Annot(x, _) => {
                    expr = x.clone();
                    continue;
                }
                E::App(f, a) => {
                    // yapıcı uygulaması
                    if let E::Con(c) = &f.k {
                        let (tag, has) = self.ctor_info[c];
                        if has {
                            let v = self.eval(a.clone(), env)?;
                            return Ok(Value::Con(*c, tag, Some(Rc::new(v))));
                        }
                    }
                    // ikili yerleşik işleçler için hızlı yol
                    if let E::App(g, a1) = &f.k {
                        if let E::Var(x) = &g.k {
                            if let Some(Value::Prim(p)) = self.lookup(*x, &env) {
                                if p.arity == 2 && p.args.is_empty() {
                                    let v1 = self.eval(a1.clone(), env.clone())?;
                                    let v2 = self.eval(a.clone(), env)?;
                                    return (p.f)(&[v1, v2]);
                                }
                            }
                        }
                    }
                    let fv = self.eval(f.clone(), env.clone())?;
                    let av = self.eval(a.clone(), env)?;
                    match fv {
                        Value::Closure(c) => {
                            if let E::Fun(p, body) = &c.fun.k {
                                env = self.bind_pat(p, av, &c.env)?;
                                expr = body.clone();
                                continue;
                            }
                            unreachable!()
                        }
                        Value::Prim(p) => return self.apply_prim(&p, av),
                        Value::ConFn(c, tag) => return Ok(Value::Con(c, tag, Some(Rc::new(av)))),
                        _ => return rt("iç hata: fonksiyon olmayan değer uygulandı"),
                    }
                }
            }
        }
    }

    // ------------------------------------------------------------ üst düzey

    pub fn run_item(&mut self, item: &Item) -> Result<ItemValue, RtError> {
        match item {
            Item::Expr(e) => {
                let v = self.eval(e.clone(), self.env.clone())?;
                Ok(ItemValue::Expr(v))
            }
            Item::Let(p, e) => {
                let v = self.eval(e.clone(), self.env.clone())?;
                let mut b = Vec::new();
                if !match_pat(p, &v, &mut b) {
                    return rt("Match_failure: let deseni değerle eşleşmedi");
                }
                for (x, val) in &b {
                    let ne = self.bind(&self.env, *x, val.clone());
                    self.env = ne;
                }
                Ok(ItemValue::Values(b))
            }
            Item::LetRec(binds) => {
                let env = self.env.clone();
                let ne = self.make_rec(binds, &env)?;
                self.env = ne;
                let vals = binds
                    .iter()
                    .map(|(x, _)| (*x, self.env.lookup(*x).unwrap()))
                    .collect();
                Ok(ItemValue::Values(vals))
            }
            Item::Type(d) => {
                if let TypeBody::Variant(cs) = &d.body {
                    for (i, (c, arg)) in cs.iter().enumerate() {
                        self.ctor_info.insert(*c, (i as u32, arg.is_some()));
                    }
                }
                Ok(ItemValue::TypeDecl)
            }
        }
    }
}
