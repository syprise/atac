//! AST, konum bilgisi ve sembol (isim) internleme.

use std::collections::HashMap;
use std::fmt;
use std::rc::Rc;
use std::sync::{Mutex, OnceLock};

// ---------------------------------------------------------------- semboller

struct Interner {
    map: HashMap<String, u32>,
    names: Vec<String>,
}

static INTERNER: OnceLock<Mutex<Interner>> = OnceLock::new();

/// İnternlenmiş isim: karşılaştırması tamsayı karşılaştırması kadar ucuz.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct Sym(pub u32);

impl Sym {
    pub fn new(s: &str) -> Sym {
        let m = INTERNER.get_or_init(|| {
            Mutex::new(Interner {
                map: HashMap::new(),
                names: Vec::new(),
            })
        });
        let mut g = m.lock().unwrap();
        if let Some(&i) = g.map.get(s) {
            return Sym(i);
        }
        let i = g.names.len() as u32;
        g.names.push(s.to_string());
        g.map.insert(s.to_string(), i);
        Sym(i)
    }

    pub fn name(self) -> String {
        INTERNER.get().unwrap().lock().unwrap().names[self.0 as usize].clone()
    }
}

impl fmt::Display for Sym {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{}", self.name())
    }
}

impl fmt::Debug for Sym {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{}", self.name())
    }
}

// ---------------------------------------------------------------- konum

#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct Pos {
    pub line: u32,
    pub col: u32,
}

// ---------------------------------------------------------------- AST

#[derive(Debug)]
pub struct Expr {
    pub k: E,
    pub pos: Pos,
}

pub type ExprRef = Rc<Expr>;

pub fn mk(k: E, pos: Pos) -> ExprRef {
    Rc::new(Expr { k, pos })
}

#[derive(Debug)]
pub enum E {
    Int(i64),
    Float(f64),
    Str(Rc<str>),
    Bool(bool),
    Unit,
    Var(Sym),
    Con(Sym),
    Tuple(Vec<ExprRef>),
    App(ExprRef, ExprRef),
    Fun(Pat, ExprRef),
    Let(Pat, ExprRef, ExprRef),
    LetRec(Vec<(Sym, ExprRef)>, ExprRef),
    If(ExprRef, ExprRef, ExprRef),
    Match(ExprRef, Vec<Arm>),
    Seq(ExprRef, ExprRef),
    Annot(ExprRef, TypeExpr),
}

#[derive(Debug)]
pub struct Arm {
    pub pat: Pat,
    pub guard: Option<ExprRef>,
    pub body: ExprRef,
}

#[derive(Debug, Clone)]
pub enum Pat {
    Wild,
    Var(Sym),
    Int(i64),
    Str(Rc<str>),
    Bool(bool),
    Unit,
    Tuple(Vec<Pat>),
    Con(Sym, Option<Box<Pat>>, Pos),
    Annot(Box<Pat>, TypeExpr),
    Or(Box<Pat>, Box<Pat>),
}

#[derive(Debug, Clone)]
pub enum TypeExpr {
    Var(String),
    Con(String, Vec<TypeExpr>),
    Arrow(Box<TypeExpr>, Box<TypeExpr>),
    Tuple(Vec<TypeExpr>),
}

#[derive(Debug)]
pub enum TypeBody {
    Variant(Vec<(Sym, Option<TypeExpr>)>),
    Alias(TypeExpr),
}

#[derive(Debug)]
pub struct TypeDecl {
    pub name: String,
    pub params: Vec<String>,
    pub body: TypeBody,
    pub pos: Pos,
}

#[derive(Debug)]
pub enum Item {
    Expr(ExprRef),
    Let(Pat, ExprRef),
    LetRec(Vec<(Sym, ExprRef)>),
    Type(TypeDecl),
}
