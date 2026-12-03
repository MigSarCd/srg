// srgc — компилятор языка srg (.srg) в нативный бинарник через генерацию C.
//
// Язык (по first.srg + уточнениям):
//   mdl srg.io;                     — модуль
//   default let --m;                — всё через let по умолчанию изменяемо (--m)
//   fn main():void { ... }          — функция; точка входа main
//   fn sum:int(a, b){ rtn a + b; }  — тип возврата :int; параметры без типа -> выводятся
//   fn mult::sum(){ rtn a*b; }      — наследование функций: mult наследует сигнатуру sum
//   let name:str = "mike";          — переменная; тип; конвертация при разных типах
//   wrtl:str(name);                 — вывод + \n; :str формат вывода
//   wrtl(name:int --aone);          — каст name->int; --aone: буквы->номер в алфавите
//   let num:str = rdl:int();        — rdl чтение строки из stdin; rdl:int конвертация к int
//   rtn expr;                       — возврат (с конвертацией к типу функции)
//
// Конвертации int<->str:
//   int->str : десятичная запись
//   str->int : парс числа; если не число и флаг --aone -> буквы -> номер в алфавите
//              (a/A=1..z/Z=26, цифры сохраняются, прочие символы пропускаются,
//               номера дописываются подряд, результат парсится как int; пусто->0)
//              без --aone нечисловая строка -> ошибка времени выполнения

use std::collections::HashMap;
use std::env;
use std::fs;
use std::path::PathBuf;
use std::process::Command;

// ---------------------------------------------------------------------------
// Types
// ---------------------------------------------------------------------------

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Type {
    Int,
    Str,
    Void,
}

impl Type {
    fn c_name(self) -> &'static str {
        match self {
            Type::Int => "srg_int",
            Type::Str => "srg_str",
            Type::Void => "void",
        }
    }
}

// ---------------------------------------------------------------------------
// Lexer
// ---------------------------------------------------------------------------

#[derive(Clone, Debug, PartialEq)]
enum Tok {
    Ident(String),
    Int(i64),
    Str(String),
    Flag(String), // --name
    LParen,
    RParen,
    LBrace,
    RBrace,
    Colon,
    ColonColon,
    Semi,
    Comma,
    Assign,
    Plus,
    Minus,
    Star,
    Slash,
    Percent,
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
    AndAnd,
    OrOr,
    Not,
    Dot,
    Eof,
}

fn lex(src: &str) -> Result<Vec<Tok>, String> {
    let b = src.as_bytes();
    let mut i = 0usize;
    let mut out = Vec::new();
    while i < b.len() {
        let c = b[i] as char;
        // whitespace
        if c.is_whitespace() {
            i += 1;
            continue;
        }
        // line comments //
        if c == '/' && i + 1 < b.len() && b[i + 1] == b'/' {
            while i < b.len() && b[i] != b'\n' {
                i += 1;
            }
            continue;
        }
        // block comments /* ... */
        if c == '/' && i + 1 < b.len() && b[i + 1] == b'*' {
            i += 2;
            while i + 1 < b.len() && !(b[i] == b'*' && b[i + 1] == b'/') {
                i += 1;
            }
            i = (i + 2).min(b.len());
            continue;
        }
        // string literal
        if c == '"' {
            i += 1;
            let mut s = String::new();
            while i < b.len() && b[i] != b'"' {
                if b[i] == b'\\' && i + 1 < b.len() {
                    i += 1;
                    let e = b[i] as char;
                    match e {
                        'n' => s.push('\n'),
                        't' => s.push('\t'),
                        'r' => s.push('\r'),
                        '0' => s.push('\0'),
                        '\\' => s.push('\\'),
                        '"' => s.push('"'),
                        other => s.push(other),
                    }
                    i += 1;
                } else {
                    // collect UTF-8 byte as-is
                    s.push(b[i] as char);
                    i += 1;
                }
            }
            if i >= b.len() {
                return Err("незакрытая строковая кавычка".into());
            }
            i += 1; // closing quote
            out.push(Tok::Str(s));
            continue;
        }
        // number
        if c.is_ascii_digit() {
            let start = i;
            while i < b.len() && (b[i] as char).is_ascii_digit() {
                i += 1;
            }
            let text = &src[start..i];
            let v: i64 = text.parse().map_err(|_| format!("плохое число `{text}`"))?;
            out.push(Tok::Int(v));
            continue;
        }
        // identifier / keyword
        if c.is_ascii_alphabetic() || c == '_' {
            let start = i;
            while i < b.len() {
                let ch = b[i] as char;
                if ch.is_ascii_alphanumeric() || ch == '_' {
                    i += 1;
                } else {
                    break;
                }
            }
            out.push(Tok::Ident(src[start..i].to_string()));
            continue;
        }
        // `--flag` vs `-` minus
        if c == '-' && i + 1 < b.len() && b[i + 1] == b'-' {
            // flag `--name`
            let rest = &src[i + 2..];
            let name_len = rest
                .chars()
                .take_while(|ch| ch.is_ascii_alphanumeric() || *ch == '_')
                .count();
            if name_len > 0 {
                let name = &rest[..name_len];
                out.push(Tok::Flag(name.to_string()));
                i += 2 + name_len;
                continue;
            } else {
                // `--` not followed by name -> two minuses; fall through as Minus
                out.push(Tok::Minus);
                i += 1;
                continue;
            }
        }
        // two-char operators
        let two = |a: char, bb: char, t: Tok, out: &mut Vec<Tok>, i: &mut usize| -> bool {
            if c == a && *i + 1 < src.len() && src.as_bytes()[*i + 1] as char == bb {
                out.push(t);
                *i += 2;
                true
            } else {
                false
            }
        };
        if two(':', ':', Tok::ColonColon, &mut out, &mut i) {
            continue;
        }
        if two('=', '=', Tok::Eq, &mut out, &mut i) {
            continue;
        }
        if two('!', '=', Tok::Ne, &mut out, &mut i) {
            continue;
        }
        if two('<', '=', Tok::Le, &mut out, &mut i) {
            continue;
        }
        if two('>', '=', Tok::Ge, &mut out, &mut i) {
            continue;
        }
        if two('&', '&', Tok::AndAnd, &mut out, &mut i) {
            continue;
        }
        if two('|', '|', Tok::OrOr, &mut out, &mut i) {
            continue;
        }
        // single-char
        let t = match c {
            '(' => Tok::LParen,
            ')' => Tok::RParen,
            '{' => Tok::LBrace,
            '}' => Tok::RBrace,
            ':' => Tok::Colon,
            ';' => Tok::Semi,
            ',' => Tok::Comma,
            '=' => Tok::Assign,
            '+' => Tok::Plus,
            '-' => Tok::Minus,
            '*' => Tok::Star,
            '/' => Tok::Slash,
            '%' => Tok::Percent,
            '<' => Tok::Lt,
            '>' => Tok::Gt,
            '!' => Tok::Not,
            '.' => Tok::Dot,
            other => return Err(format!("неизвестный символ `{other}`")),
        };
        out.push(t);
        i += 1;
    }
    out.push(Tok::Eof);
    Ok(out)
}

// ---------------------------------------------------------------------------
// AST
// ---------------------------------------------------------------------------

#[derive(Clone, Debug)]
enum Expr {
    IntLit(i64),
    StrLit(String),
    Var(String),
    Cast { expr: Box<Expr>, ty: Type, aone: bool },
    BinOp { op: BinOp, lhs: Box<Expr>, rhs: Box<Expr> },
    UnOp { op: UnOp, expr: Box<Expr> },
    Call { name: String, args: Vec<Expr> },
    Rdl { ret: Type, aone: bool },
}

#[derive(Clone, Copy, Debug, PartialEq)]
enum BinOp {
    Add,
    Sub,
    Mul,
    Div,
    Mod,
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
    And,
    Or,
}

#[derive(Clone, Copy, Debug)]
enum UnOp {
    Neg,
    Not,
}

#[derive(Clone, Debug)]
enum Stmt {
    Let {
        name: String,
        ty_ann: Option<Type>,
        init: Option<Expr>,
        #[allow(dead_code)]
        mutable: bool,
    },
    Expr(Expr),
    Assign { name: String, expr: Expr },
    Wrtl {
        out_ty: Option<Type>,
        args: Vec<Expr>,
    },
    Rtn(Option<Expr>),
}

#[derive(Clone, Debug)]
struct Param {
    name: String,
    ty_ann: Option<Type>,
}

#[derive(Clone, Debug)]
struct Fn {
    name: String,
    parent: Option<String>,
    ret_ann: Option<Type>,
    params: Vec<Param>,
    body: Vec<Stmt>,
}

// ---------------------------------------------------------------------------
// Parser
// ---------------------------------------------------------------------------

struct Parser {
    toks: Vec<Tok>,
    pos: usize,
}

impl Parser {
    fn new(toks: Vec<Tok>) -> Self {
        Parser { toks, pos: 0 }
    }
    fn peek(&self) -> &Tok {
        &self.toks[self.pos]
    }
    fn bump(&mut self) -> Tok {
        let t = self.toks[self.pos].clone();
        if self.pos + 1 < self.toks.len() {
            self.pos += 1;
        }
        t
    }
    fn at_ident(&self, kw: &str) -> bool {
        matches!(self.peek(), Tok::Ident(s) if s == kw)
    }
    fn eat_ident_kw(&mut self, kw: &str) -> bool {
        if self.at_ident(kw) {
            self.bump();
            true
        } else {
            false
        }
    }
    fn expect_kw(&mut self, kw: &str) -> Result<(), String> {
        if self.eat_ident_kw(kw) {
            Ok(())
        } else {
            Err(format!("ожидалось `{kw}`, нашёл {:?}", self.peek()))
        }
    }
    fn expect(&mut self, t: Tok, what: &str) -> Result<(), String> {
        if *self.peek() == t {
            self.bump();
            Ok(())
        } else {
            Err(format!("ожидалось {what}, нашёл {:?}", self.peek()))
        }
    }
    fn expect_ident(&mut self) -> Result<String, String> {
        match self.bump() {
            Tok::Ident(s) => Ok(s),
            other => Err(format!("ожидался идентификатор, нашёл {other:?}")),
        }
    }
    fn expect_semi(&mut self) -> Result<(), String> {
        self.expect(Tok::Semi, "`;`")
    }

    fn parse_type(&mut self) -> Result<Type, String> {
        let name = self.expect_ident()?;
        match name.as_str() {
            "int" => Ok(Type::Int),
            "str" => Ok(Type::Str),
            "void" => Ok(Type::Void),
            other => Err(format!("неизвестный тип `{other}`")),
        }
    }

    // program := (mdl .. | default .. | fn ..)*
    fn parse_program(&mut self) -> Result<(Vec<Fn>, bool), String> {
        let mut fns = Vec::new();
        let mut mut_default = false;
        while *self.peek() != Tok::Eof {
            if self.eat_ident_kw("mdl") {
                // module name: dotted ident ;  (не влияет на генерацию)
                let _name = self.expect_ident()?;
                while *self.peek() == Tok::Dot {
                    self.bump();
                    let _ = self.expect_ident()?;
                }
                self.expect_semi()?;
            } else if self.eat_ident_kw("default") {
                // `default let --m ;`
                self.expect_kw("let")?;
                if let Tok::Flag(f) = self.peek().clone() {
                    self.bump();
                    if f == "m" {
                        mut_default = true;
                    } else {
                        eprintln!("предупреждение: неизвестный флаг default `--{f}`, пропущено");
                    }
                }
                self.expect_semi()?;
            } else if self.at_ident("fn") {
                fns.push(self.parse_fn()?);
            } else {
                return Err(format!("ожидалось `mdl`/`default`/`fn`, нашёл {:?}", self.peek()));
            }
        }
        Ok((fns, mut_default))
    }

    fn parse_fn(&mut self) -> Result<Fn, String> {
        self.expect_kw("fn")?;
        let name = self.expect_ident()?;
        // inheritance: fn name::parent
        let parent = if *self.peek() == Tok::ColonColon {
            self.bump();
            Some(self.expect_ident()?)
        } else {
            None
        };
        // return type BEFORE params: `fn sum:int(a, b)`. (single colon; NOT `::`)
        let mut ret_ann = if *self.peek() == Tok::Colon {
            self.bump();
            Some(self.parse_type()?)
        } else {
            None
        };
        // params
        self.expect(Tok::LParen, "`(`")?;
        let mut params = Vec::new();
        if *self.peek() != Tok::RParen {
            loop {
                let pname = self.expect_ident()?;
                let ty_ann = if *self.peek() == Tok::Colon {
                    self.bump();
                    Some(self.parse_type()?)
                } else {
                    None
                };
                // флаги параметра (пока пропускаем, напр. --m)
                while let Tok::Flag(_) = self.peek() {
                    self.bump();
                }
                params.push(Param { name: pname, ty_ann });
                if *self.peek() == Tok::Comma {
                    self.bump();
                    continue;
                }
                break;
            }
        }
        self.expect(Tok::RParen, "`)`")?;
        // return type AFTER params: `fn main():void`. (single colon; NOT `::`)
        if *self.peek() == Tok::Colon {
            self.bump();
            ret_ann = Some(self.parse_type()?);
        }
        // body
        self.expect(Tok::LBrace, "`{`")?;
        let mut body = Vec::new();
        while *self.peek() != Tok::RBrace {
            if *self.peek() == Tok::Eof {
                return Err("незакрытая `{` в теле функции".into());
            }
            body.push(self.parse_stmt()?);
        }
        self.expect(Tok::RBrace, "`}`")?;
        Ok(Fn { name, parent, ret_ann, params, body })
    }

    fn parse_stmt(&mut self) -> Result<Stmt, String> {
        if self.eat_ident_kw("let") {
            // optional mutable flag after `let`
            let mut mutable = false;
            if let Tok::Flag(f) = self.peek().clone() {
                self.bump();
                if f == "m" {
                    mutable = true;
                } else {
                    eprintln!("предупреждение: неизвестный флаг `--{f}` у let, пропущено");
                }
            }
            let name = self.expect_ident()?;
            let ty_ann = if *self.peek() == Tok::Colon {
                self.bump();
                Some(self.parse_type()?)
            } else {
                None
            };
            let init = if *self.peek() == Tok::Assign {
                self.bump();
                Some(self.parse_expr()?)
            } else {
                None
            };
            self.expect_semi()?;
            return Ok(Stmt::Let { name, ty_ann, init, mutable });
        }
        if self.eat_ident_kw("wrtl") {
            // `wrtl :out_ty ( args ) ;`
            let out_ty = if *self.peek() == Tok::Colon {
                self.bump();
                Some(self.parse_type()?)
            } else {
                None
            };
            self.expect(Tok::LParen, "`(`")?;
            let mut args = Vec::new();
            if *self.peek() != Tok::RParen {
                loop {
                    args.push(self.parse_expr()?);
                    if *self.peek() == Tok::Comma {
                        self.bump();
                        continue;
                    }
                    break;
                }
            }
            self.expect(Tok::RParen, "`)`")?;
            self.expect_semi()?;
            return Ok(Stmt::Wrtl { out_ty, args });
        }
        if self.eat_ident_kw("rtn") {
            let e = if *self.peek() == Tok::Semi { None } else { Some(self.parse_expr()?) };
            self.expect_semi()?;
            return Ok(Stmt::Rtn(e));
        }
        // assignment statement `name = expr ;`
        if let Tok::Ident(name) = self.peek().clone() {
            if self.toks.get(self.pos + 1) == Some(&Tok::Assign) {
                self.bump(); // name
                self.bump(); // =
                let e = self.parse_expr()?;
                self.expect_semi()?;
                return Ok(Stmt::Assign { name, expr: e });
            }
        }
        // expression statement
        let e = self.parse_expr()?;
        self.expect_semi()?;
        Ok(Stmt::Expr(e))
    }

    // expression parsing with precedence
    fn parse_expr(&mut self) -> Result<Expr, String> {
        self.parse_or()
    }
    fn parse_or(&mut self) -> Result<Expr, String> {
        let mut lhs = self.parse_and()?;
        while *self.peek() == Tok::OrOr {
            self.bump();
            let rhs = self.parse_and()?;
            lhs = Expr::BinOp { op: BinOp::Or, lhs: Box::new(lhs), rhs: Box::new(rhs) };
        }
        Ok(lhs)
    }
    fn parse_and(&mut self) -> Result<Expr, String> {
        let mut lhs = self.parse_eq()?;
        while *self.peek() == Tok::AndAnd {
            self.bump();
            let rhs = self.parse_eq()?;
            lhs = Expr::BinOp { op: BinOp::And, lhs: Box::new(lhs), rhs: Box::new(rhs) };
        }
        Ok(lhs)
    }
    fn parse_eq(&mut self) -> Result<Expr, String> {
        let mut lhs = self.parse_rel()?;
        loop {
            let op = match self.peek() {
                Tok::Eq => BinOp::Eq,
                Tok::Ne => BinOp::Ne,
                _ => break,
            };
            self.bump();
            let rhs = self.parse_rel()?;
            lhs = Expr::BinOp { op, lhs: Box::new(lhs), rhs: Box::new(rhs) };
        }
        Ok(lhs)
    }
    fn parse_rel(&mut self) -> Result<Expr, String> {
        let mut lhs = self.parse_add()?;
        loop {
            let op = match self.peek() {
                Tok::Lt => BinOp::Lt,
                Tok::Le => BinOp::Le,
                Tok::Gt => BinOp::Gt,
                Tok::Ge => BinOp::Ge,
                _ => break,
            };
            self.bump();
            let rhs = self.parse_add()?;
            lhs = Expr::BinOp { op, lhs: Box::new(lhs), rhs: Box::new(rhs) };
        }
        Ok(lhs)
    }
    fn parse_add(&mut self) -> Result<Expr, String> {
        let mut lhs = self.parse_mul()?;
        loop {
            let op = match self.peek() {
                Tok::Plus => BinOp::Add,
                Tok::Minus => BinOp::Sub,
                _ => break,
            };
            self.bump();
            let rhs = self.parse_mul()?;
            lhs = Expr::BinOp { op, lhs: Box::new(lhs), rhs: Box::new(rhs) };
        }
        Ok(lhs)
    }
    fn parse_mul(&mut self) -> Result<Expr, String> {
        let mut lhs = self.parse_unary()?;
        loop {
            let op = match self.peek() {
                Tok::Star => BinOp::Mul,
                Tok::Slash => BinOp::Div,
                Tok::Percent => BinOp::Mod,
                _ => break,
            };
            self.bump();
            let rhs = self.parse_unary()?;
            lhs = Expr::BinOp { op, lhs: Box::new(lhs), rhs: Box::new(rhs) };
        }
        Ok(lhs)
    }
    fn parse_unary(&mut self) -> Result<Expr, String> {
        match self.peek() {
            Tok::Minus => {
                self.bump();
                let e = self.parse_unary()?;
                Ok(Expr::UnOp { op: UnOp::Neg, expr: Box::new(e) })
            }
            Tok::Not => {
                self.bump();
                let e = self.parse_unary()?;
                Ok(Expr::UnOp { op: UnOp::Not, expr: Box::new(e) })
            }
            _ => self.parse_postfix(),
        }
    }
    // postfix cast: expr : type [ --aone ]*
    fn parse_postfix(&mut self) -> Result<Expr, String> {
        let mut e = self.parse_primary()?;
        loop {
            if *self.peek() == Tok::Colon {
                // cast `x : type [--flag]`
                self.bump();
                let ty = self.parse_type()?;
                let mut aone = false;
                while let Tok::Flag(f) = self.peek().clone() {
                    self.bump();
                    if f == "aone" {
                        aone = true;
                    } else {
                        eprintln!("предупреждение: неизвестный флаг каста `--{f}`, пропущено");
                    }
                }
                e = Expr::Cast { expr: Box::new(e), ty, aone };
            } else {
                break;
            }
        }
        Ok(e)
    }
    fn parse_primary(&mut self) -> Result<Expr, String> {
        match self.bump() {
            Tok::Int(v) => Ok(Expr::IntLit(v)),
            Tok::Str(s) => Ok(Expr::StrLit(s)),
            Tok::LParen => {
                let e = self.parse_expr()?;
                self.expect(Tok::RParen, "`)`")?;
                Ok(e)
            }
            Tok::Ident(name) => {
                // rdl keyword
                if name == "rdl" {
                    // `rdl [ :ty ] ( )`, optional --aone after `)`
                    let mut ret = Type::Str;
                    if *self.peek() == Tok::Colon {
                        self.bump();
                        ret = self.parse_type()?;
                        if ret == Type::Void {
                            return Err("rdl не может возвращать void".into());
                        }
                    }
                    self.expect(Tok::LParen, "`(`")?;
                    self.expect(Tok::RParen, "`)`")?;
                    let mut aone = false;
                    while let Tok::Flag(f) = self.peek().clone() {
                        self.bump();
                        if f == "aone" {
                            aone = true;
                        } else {
                            eprintln!("предупреждение: неизвестный флаг `--{f}` у rdl, пропущено");
                        }
                    }
                    return Ok(Expr::Rdl { ret, aone });
                }
                // function call
                if *self.peek() == Tok::LParen {
                    self.bump();
                    let mut args = Vec::new();
                    if *self.peek() != Tok::RParen {
                        loop {
                            args.push(self.parse_expr()?);
                            if *self.peek() == Tok::Comma {
                                self.bump();
                                continue;
                            }
                            break;
                        }
                    }
                    self.expect(Tok::RParen, "`)`")?;
                    Ok(Expr::Call { name, args })
                } else {
                    Ok(Expr::Var(name))
                }
            }
            other => Err(format!("ожидалось выражение, нашёл {other:?}")),
        }
    }
}

// ---------------------------------------------------------------------------
// Resolution + type inference
// ---------------------------------------------------------------------------

#[derive(Clone, Debug)]
struct Sig {
    #[allow(dead_code)]
    name: String,
    params: Vec<(String, Type)>,
    ret: Type,
}

// score for inference
#[derive(Default, Clone, Copy)]
struct Score {
    int_score: i32,
    str_score: i32,
}

fn expr_mentions(e: &Expr, name: &str) -> bool {
    match e {
        Expr::Var(n) => n == name,
        Expr::Cast { expr, .. } => expr_mentions(expr, name),
        Expr::UnOp { expr, .. } => expr_mentions(expr, name),
        Expr::BinOp { lhs, rhs, .. } => expr_mentions(lhs, name) || expr_mentions(rhs, name),
        Expr::Call { args, .. } => args.iter().any(|a| expr_mentions(a, name)),
        _ => false,
    }
}

fn scan_expr(e: &Expr, name: &str, s: &mut Score, ret_ty: Type) {
    match e {
        Expr::Var(_) | Expr::IntLit(_) | Expr::StrLit(_) | Expr::Rdl { .. } => {}
        Expr::Cast { expr, ty, .. } => {
            if expr_mentions(expr, name) {
                match ty {
                    Type::Int => s.int_score += 2,
                    Type::Str => s.str_score += 2,
                    Type::Void => {}
                }
            }
            scan_expr(expr, name, s, ret_ty);
        }
        Expr::UnOp { op, expr } => {
            if matches!(op, UnOp::Neg) && expr_mentions(expr, name) {
                s.int_score += 1;
            }
            scan_expr(expr, name, s, ret_ty);
        }
        Expr::BinOp { op, lhs, rhs } => {
            let arith = matches!(op, BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::Mod);
            if arith && (expr_mentions(lhs, name) || expr_mentions(rhs, name)) {
                s.int_score += 1;
            }
            scan_expr(lhs, name, s, ret_ty);
            scan_expr(rhs, name, s, ret_ty);
        }
        Expr::Call { args, .. } => {
            for a in args {
                scan_expr(a, name, s, ret_ty);
            }
        }
    }
}

fn scan_stmts(stmts: &[Stmt], name: &str, s: &mut Score, ret_ty: Type) {
    for st in stmts {
        match st {
            Stmt::Let { init, .. } => {
                if let Some(e) = init {
                    scan_expr(e, name, s, ret_ty);
                }
            }
            Stmt::Expr(e) => scan_expr(e, name, s, ret_ty),
            Stmt::Assign { expr, .. } => scan_expr(expr, name, s, ret_ty),
            Stmt::Wrtl { out_ty, args } => {
                for a in args {
                    if expr_mentions(a, name) {
                        match out_ty {
                            Some(Type::Str) => s.str_score += 1,
                            Some(Type::Int) => s.int_score += 1,
                            _ => {}
                        }
                    }
                    scan_expr(a, name, s, ret_ty);
                }
            }
            Stmt::Rtn(e) => {
                if let Some(e) = e {
                    if expr_mentions(e, name) {
                        match ret_ty {
                            Type::Int => s.int_score += 1,
                            Type::Str => s.str_score += 1,
                            Type::Void => {}
                        }
                    }
                    scan_expr(e, name, s, ret_ty);
                }
            }
        }
    }
}

fn resolve_sigs(fns: &[Fn]) -> Result<HashMap<String, Sig>, String> {
    // raw map
    let raw: HashMap<String, Fn> = fns.iter().map(|f| (f.name.clone(), f.clone())).collect();

    // recursive resolution with inheritance
    fn resolve_one(
        name: &str,
        raw: &HashMap<String, Fn>,
        done: &HashMap<String, Sig>,
        stack: &mut Vec<String>,
    ) -> Result<Sig, String> {
        if let Some(s) = done.get(name) {
            return Ok(s.clone());
        }
        if stack.iter().any(|x| x == name) {
            return Err(format!("цикл наследования функции `{name}`"));
        }
        let f = raw.get(name).ok_or_else(|| format!("неизвестная функция `{name}`"))?;
        stack.push(name.to_string());

        // resolve parent first
        let parent_sig = match &f.parent {
            Some(p) => {
                let pname = p.clone();
                let ps = resolve_one(&pname, raw, done, stack)?;
                // NOTE: can't mutate `done` inside; caller inserts. We re-resolve later cheaply.
                Some(ps)
            }
            None => None,
        };

        // params
        let mut params: Vec<(String, Type)> = Vec::new();
        let mut any_untyped = false;
        if f.params.is_empty() {
            if let Some(ps) = &parent_sig {
                params = ps.params.clone(); // inherit
            }
        } else {
            for p in &f.params {
                match p.ty_ann {
                    Some(t) => params.push((p.name.clone(), t)),
                    None => {
                        any_untyped = true;
                        params.push((p.name.clone(), Type::Int)); // placeholder, inferred later
                    }
                }
            }
        }

        // return type
        let ret = f
            .ret_ann
            .or_else(|| parent_sig.as_ref().map(|p| p.ret))
            .unwrap_or(Type::Void);

        let mut sig = Sig { name: name.to_string(), params, ret };

        // infer untyped params from body
        if any_untyped {
            for (idx, p) in f.params.iter().enumerate() {
                if p.ty_ann.is_none() {
                    let mut score = Score::default();
                    scan_stmts(&f.body, &p.name, &mut score, sig.ret);
                    let inferred = if score.int_score == 0 && score.str_score > 0 {
                        Type::Str
                    } else {
                        Type::Int
                    };
                    if let Some(slot) = sig.params.get_mut(idx) {
                        slot.1 = inferred;
                    }
                }
            }
        }

        stack.pop();
        Ok(sig)
    }

    let mut done: HashMap<String, Sig> = HashMap::new();
    // iterate to a fixed point so inheritance order doesn't matter
    let names: Vec<String> = fns.iter().map(|f| f.name.clone()).collect();
    let mut changed = true;
    let mut rounds = 0;
    while changed && rounds < names.len() + 2 {
        changed = false;
        rounds += 1;
        for n in &names {
            if done.contains_key(n) {
                continue;
            }
            let mut stack = Vec::new();
            match resolve_one(n, &raw, &done, &mut stack) {
                Ok(sig) => {
                    done.insert(n.clone(), sig);
                    changed = true;
                }
                Err(_) => {
                    // maybe parent not resolved yet; retry next round
                }
            }
        }
    }
    // final attempt to surface real errors
    for n in &names {
        if !done.contains_key(n) {
            let mut stack = Vec::new();
            let sig = resolve_one(n, &raw, &done, &mut stack)?;
            done.insert(n.clone(), sig);
        }
    }

    // check main exists
    if !done.contains_key("main") {
        return Err("нет точки входа `fn main`".into());
    }
    Ok(done)
}

// ---------------------------------------------------------------------------
// Type checking helpers (for codegen)
// ---------------------------------------------------------------------------

fn expr_ty(e: &Expr, scope: &[HashMap<String, Type>], sigs: &HashMap<String, Sig>) -> Type {
    match e {
        Expr::IntLit(_) => Type::Int,
        Expr::StrLit(_) => Type::Str,
        Expr::Var(n) => {
            for frame in scope.iter().rev() {
                if let Some(t) = frame.get(n) {
                    return *t;
                }
            }
            Type::Int
        }
        Expr::Cast { ty, .. } => *ty,
        Expr::UnOp { .. } => Type::Int,
        Expr::BinOp { .. } => Type::Int,
        Expr::Call { name, .. } => sigs.get(name).map(|s| s.ret).unwrap_or(Type::Int),
        Expr::Rdl { ret, .. } => *ret,
    }
}

// ---------------------------------------------------------------------------
// C codegen
// ---------------------------------------------------------------------------

const C_RUNTIME: &str = r#"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>

typedef long srg_int;
typedef char *srg_str;

static void srg_runtime_error(const char *msg) {
    fprintf(stderr, "srg runtime error: %s\n", msg);
    exit(1);
}

static srg_str srg_strdup(const char *s) {
    size_t n = strlen(s);
    char *d = (char *)malloc(n + 1);
    if (!d) srg_runtime_error("out of memory");
    memcpy(d, s, n + 1);
    return d;
}

static srg_str srg_int_to_str(srg_int n) {
    char buf[32];
    snprintf(buf, sizeof buf, "%ld", n);
    return srg_strdup(buf);
}

/* str -> int conversion.
   - trim spaces
   - if the whole string parses as an integer, use it
   - else if aone != 0: build a digit string. digits are kept; a letter a/A=1..z/Z=26
     its alphabet number is appended (multi-digit numbers are concatenated);
     other chars are skipped; parse result as int; empty -> 0
   - else runtime error
*/
static srg_int srg_str_to_int(const char *s, int aone) {
    if (!s) return 0;
    while (isspace((unsigned char)*s)) s++;
    size_t len = strlen(s);
    while (len > 0 && isspace((unsigned char)s[len - 1])) len--;
    if (len == 0) {
        if (aone) return 0;
        srg_runtime_error("cannot convert empty string to int");
    }
    char *t = (char *)malloc(len + 1);
    memcpy(t, s, len);
    t[len] = 0;

    /* try full integer parse */
    char *end = NULL;
    long v = strtol(t, &end, 10);
    if (end != t && *end == 0) { free(t); return (srg_int)v; }

    if (aone) {
        size_t cap = len * 3 + 8;
        char *d = (char *)malloc(cap);
        size_t dn = 0;
        for (const char *p = t; *p; p++) {
            unsigned char c = (unsigned char)*p;
            if (isdigit(c)) {
                d[dn++] = (char)c;
            } else if (isalpha(c)) {
                int pos = tolower(c) - 'a' + 1; /* a=1 .. z=26 */
                int written = snprintf(d + dn, cap - dn, "%d", pos);
                if (written > 0) dn += (size_t)written;
            }
        }
        d[dn] = 0;
        long r = dn ? strtol(d, NULL, 10) : 0;
        free(d); free(t);
        return (srg_int)r;
    }

    free(t);
    srg_runtime_error("cannot convert string to int (non-numeric; need --aone?)");
    return 0;
}

static srg_str srg_rdl(void) {
    size_t cap = 128, len = 0;
    char *buf = (char *)malloc(cap);
    int c;
    while ((c = getchar()) != EOF && c != '\n') {
        if (len + 1 >= cap) { cap *= 2; buf = (char *)realloc(buf, cap); }
        buf[len++] = (char)c;
    }
    if (len > 0 && buf[len - 1] == '\r') len--; /* strip CR */
    buf = (char *)realloc(buf, len + 1);
    buf[len] = 0;
    return buf;
}

static void srg_w_str(srg_str s) { printf("%s", s ? s : ""); }
static void srg_w_int(srg_int n) { printf("%ld", n); }
static void srg_wnl(void) { putchar('\n'); }
"#;

fn c_ident(s: &str) -> String {
    // mangle to a safe C identifier
    let mut out = String::from("v_");
    for ch in s.chars() {
        if ch.is_ascii_alphanumeric() || ch == '_' {
            out.push(ch);
        } else {
            out.push('_');
        }
    }
    out
}

fn fn_c_name(name: &str) -> String {
    let mut out = String::from("srg_fn_");
    for ch in name.chars() {
        if ch.is_ascii_alphanumeric() || ch == '_' {
            out.push(ch);
        } else {
            out.push('_');
        }
    }
    out
}

fn c_escape(s: &str) -> String {
    let mut out = String::new();
    for ch in s.chars() {
        match ch {
            '\\' => out.push_str("\\\\"),
            '"' => out.push_str("\\\""),
            '\n' => out.push_str("\\n"),
            '\t' => out.push_str("\\t"),
            '\r' => out.push_str("\\r"),
            '\0' => out.push_str("\\0"),
            c if (c as u32) < 0x20 => out.push_str(&format!("\\x{:02x}", c as u32)),
            c => out.push(c),
        }
    }
    out
}

fn conv(code: &str, from: Type, to: Type, aone: bool) -> String {
    if from == to {
        return code.to_string();
    }
    match (from, to) {
        (Type::Int, Type::Str) => format!("srg_int_to_str({code})"),
        (Type::Str, Type::Int) => format!("srg_str_to_int(({code}), {})", if aone { 1 } else { 0 }),
        _ => code.to_string(),
    }
}

struct Cg<'a> {
    sigs: &'a HashMap<String, Sig>,
}

impl<'a> Cg<'a> {
    fn emit_expr(&self, e: &Expr, scope: &[HashMap<String, Type>]) -> String {
        match e {
            Expr::IntLit(v) => format!("{v}L"),
            Expr::StrLit(s) => format!("\"{}\"", c_escape(s)),
            Expr::Var(n) => c_ident(n),
            Expr::Cast { expr, ty, aone } => {
                let inner_code = self.emit_expr(expr, scope);
                let inner_ty = expr_ty(expr, scope, self.sigs);
                conv(&inner_code, inner_ty, *ty, *aone)
            }
            Expr::UnOp { op, expr } => {
                let inner = self.emit_expr(expr, scope);
                match op {
                    UnOp::Neg => format!("(-{inner})"),
                    UnOp::Not => format!("(!{inner})"),
                }
            }
            Expr::BinOp { op, lhs, rhs } => {
                let l = self.emit_expr(lhs, scope);
                let r = self.emit_expr(rhs, scope);
                let sym = match op {
                    BinOp::Add => "+",
                    BinOp::Sub => "-",
                    BinOp::Mul => "*",
                    BinOp::Div => "/",
                    BinOp::Mod => "%",
                    BinOp::Eq => "==",
                    BinOp::Ne => "!=",
                    BinOp::Lt => "<",
                    BinOp::Le => "<=",
                    BinOp::Gt => ">",
                    BinOp::Ge => ">=",
                    BinOp::And => "&&",
                    BinOp::Or => "||",
                };
                format!("({l} {sym} {r})")
            }
            Expr::Call { name, args } => {
                let sig = self.sigs.get(name);
                let mut arg_strs = Vec::new();
                for (i, a) in args.iter().enumerate() {
                    let code = self.emit_expr(a, scope);
                    let from = expr_ty(a, scope, self.sigs);
                    let to = sig.and_then(|s| s.params.get(i).map(|p| p.1)).unwrap_or(from);
                    arg_strs.push(conv(&code, from, to, false));
                }
                format!("{}({})", fn_c_name(name), arg_strs.join(", "))
            }
            Expr::Rdl { ret, aone } => {
                let raw = "srg_rdl()".to_string();
                match ret {
                    Type::Str => raw,
                    Type::Int => conv(&raw, Type::Str, Type::Int, *aone),
                    Type::Void => raw,
                }
            }
        }
    }

    fn emit_stmt(&self, st: &Stmt, scope: &mut Vec<HashMap<String, Type>>, ret_ty: Type, out: &mut String, indent: usize) {
        let pad = "    ".repeat(indent);
        match st {
            Stmt::Let { name, ty_ann, init, .. } => {
                // determine type
                let ty = match ty_ann {
                    Some(t) => *t,
                    None => init.as_ref().map(|e| expr_ty(e, scope, self.sigs)).unwrap_or(Type::Int),
                };
                let cname = c_ident(name);
                out.push_str(&format!("{pad}{} {cname};\n", ty.c_name()));
                if let Some(init) = init {
                    let code = self.emit_expr(init, scope);
                    let from = expr_ty(init, scope, self.sigs);
                    let rhs = conv(&code, from, ty, false);
                    out.push_str(&format!("{pad}{cname} = {rhs};\n"));
                } else {
                    let zero = match ty {
                        Type::Int => "0L",
                        Type::Str => "\"\"",
                        Type::Void => "0",
                    };
                    out.push_str(&format!("{pad}{cname} = {zero};\n"));
                }
                scope.last_mut().unwrap().insert(name.clone(), ty);
            }
            Stmt::Expr(e) => {
                let code = self.emit_expr(e, scope);
                out.push_str(&format!("{pad}{code};\n"));
            }
            Stmt::Assign { name, expr } => {
                // conversion to the variable's declared type
                let vname = c_ident(name);
                let code = self.emit_expr(expr, scope);
                let from = expr_ty(expr, scope, self.sigs);
                let to = {
                    let mut t = from;
                    for frame in scope.iter().rev() {
                        if let Some(d) = frame.get(name) {
                            t = *d;
                            break;
                        }
                    }
                    t
                };
                let rhs = conv(&code, from, to, false);
                out.push_str(&format!("{pad}{vname} = {rhs};\n"));
            }
            Stmt::Wrtl { out_ty, args } => {
                // wrtl = write line: all args concatenated, one trailing newline.
                for a in args {
                    let code = self.emit_expr(a, scope);
                    let from = expr_ty(a, scope, self.sigs);
                    match out_ty {
                        Some(Type::Str) => {
                            let s = conv(&code, from, Type::Str, false);
                            out.push_str(&format!("{pad}srg_w_str({s});\n"));
                        }
                        Some(Type::Int) => {
                            let s = conv(&code, from, Type::Int, false);
                            out.push_str(&format!("{pad}srg_w_int({s});\n"));
                        }
                        _ => match from {
                            Type::Str => out.push_str(&format!("{pad}srg_w_str({code});\n")),
                            _ => out.push_str(&format!("{pad}srg_w_int({code});\n")),
                        },
                    }
                }
                out.push_str(&format!("{pad}srg_wnl();\n"));
            }
            Stmt::Rtn(e) => match e {
                Some(e) => {
                    let code = self.emit_expr(e, scope);
                    let from = expr_ty(e, scope, self.sigs);
                    let rhs = conv(&code, from, ret_ty, false);
                    out.push_str(&format!("{pad}return {rhs};\n"));
                }
                None => out.push_str(&format!("{pad}return;\n")),
            },
        }
    }

    fn emit_fn(&self, f: &Fn, sig: &Sig, out: &mut String) {
        let mut s = String::new();
        s.push_str(&format!("{} {}(", sig.ret.c_name(), fn_c_name(&f.name)));
        if sig.params.is_empty() {
            s.push_str("void");
        } else {
            let ps: Vec<String> = sig
                .params
                .iter()
                .map(|(n, t)| format!("{} {}", t.c_name(), c_ident(n)))
                .collect();
            s.push_str(&ps.join(", "));
        }
        s.push_str(") {\n");
        let mut scope = vec![HashMap::new()];
        for (n, t) in &sig.params {
            scope.last_mut().unwrap().insert(n.clone(), *t);
        }
        for st in &f.body {
            self.emit_stmt(st, &mut scope, sig.ret, &mut s, 1);
        }
        s.push_str("}\n\n");
        out.push_str(&s);
    }
}

// ---------------------------------------------------------------------------
// Driver
// ---------------------------------------------------------------------------

fn generate_c(fns: &[Fn], sigs: &HashMap<String, Sig>) -> String {
    let cg = Cg { sigs };
    let mut out = String::new();
    out.push_str(C_RUNTIME);
    out.push('\n');

    // forward declarations
    for f in fns {
        if let Some(sig) = sigs.get(&f.name) {
            let params = if sig.params.is_empty() {
                "void".to_string()
            } else {
                sig.params.iter().map(|(n, t)| format!("{} {}", t.c_name(), c_ident(n))).collect::<Vec<_>>().join(", ")
            };
            out.push_str(&format!("{} {}({});\n", sig.ret.c_name(), fn_c_name(&f.name), params));
        }
    }
    out.push('\n');

    for f in fns {
        if let Some(sig) = sigs.get(&f.name) {
            cg.emit_fn(f, sig, &mut out);
        }
    }

    // C entry point
    let main_name = fn_c_name("main");
    out.push_str(&format!("int main(void) {{ {main_name}(); return 0; }}\n"));
    out
}

fn run() -> Result<(), String> {
    let args: Vec<String> = env::args().collect();
    let mut input: Option<PathBuf> = None;
    let mut output: Option<PathBuf> = None;
    let mut emit_c = false;
    let mut i = 1;
    while i < args.len() {
        match args[i].as_str() {
            "-o" => {
                i += 1;
                output = Some(PathBuf::from(args.get(i).ok_or("после -o нужен путь")?));
            }
            "--emit-c" => emit_c = true,
            "-h" | "--help" => {
                println!("srgc — компилятор srg -> нативный бинарник\n\nИспользование:\n  srgc <input.srg> [-o output] [--emit-c]");
                return Ok(());
            }
            other => {
                if other.starts_with('-') {
                    return Err(format!("неизвестный флаг `{other}`"));
                }
                input = Some(PathBuf::from(other));
            }
        }
        i += 1;
    }

    let input = input.ok_or("не указан входной файл .srg (см. --help)")?;
    let src = fs::read_to_string(&input).map_err(|e| format!("не читается {}: {e}", input.display()))?;

    let toks = lex(&src)?;
    let mut parser = Parser::new(toks);
    let (fns, _mut_default) = parser.parse_program()?;
    let sigs = resolve_sigs(&fns)?;
    let c_code = generate_c(&fns, &sigs);

    if emit_c {
        let stem = input.file_stem().and_then(|s| s.to_str()).unwrap_or("out");
        let c_path = input.with_file_name(format!("{stem}.c"));
        fs::write(&c_path, &c_code).map_err(|e| format!("не пишется {}: {e}", c_path.display()))?;
        eprintln!("C сгенерирован: {}", c_path.display());
    }

    let output = output.unwrap_or_else(|| {
        let stem = input.file_stem().and_then(|s| s.to_str()).unwrap_or("a.out").to_string();
        input.with_file_name(stem)
    });

    // write C to temp and invoke cc
    let tmp_dir = env::temp_dir();
    let stem = input.file_stem().and_then(|s| s.to_str()).unwrap_or("srg").to_string();
    let c_tmp = tmp_dir.join(format!("srgc_{stem}_{}.c", std::process::id()));
    fs::write(&c_tmp, &c_code).map_err(|e| format!("не пишется {}: {e}", c_tmp.display()))?;

    let cc = env::var("CC").unwrap_or_else(|_| "cc".to_string());
    let status = Command::new(&cc)
        .arg(&c_tmp)
        .arg("-o")
        .arg(&output)
        .arg("-O2")
        .status()
        .map_err(|e| format!("не запустить `{cc}`: {e}"))?;
    let _ = fs::remove_file(&c_tmp);
    if !status.success() {
        return Err(format!("C-компилятор `{cc}` вернул ошибку"));
    }
    eprintln!("нативный бинарник: {}", output.display());
    Ok(())
}

fn main() {
    if let Err(e) = run() {
        eprintln!("srgc: ошибка: {e}");
        std::process::exit(1);
    }
}
