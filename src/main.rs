use std::collections::HashMap;
use std::env;
use std::error::Error;
use std::iter::Peekable;
use std::vec::IntoIter;

#[derive(Clone)]
struct LispFn<'a> {
    args: Vec<&'a str>,
    body: Expr<'a>,
}
#[derive(Clone)]
enum Func<'a> {
    Builtin(fn(&mut Expr<'a>,&mut FuncTable<'a>,&mut VarTable<'a>)->Result<(),&'a str>),
    Defined(LispFn<'a>),
}
type FuncTable<'a> = HashMap<&'a str,Func<'a>>;
type VarTable<'a> = HashMap<&'a str, Expr<'a>>;

#[derive(Debug)]
enum Token<'a> {
    LeftParen,
    RightParen,
    Number(i64),
    String(&'a str),
    Symbol(&'a str),
    Quote,
}
fn tokenize(source: &'_ str) -> Vec<Token<'_>> {
    let mut tokens = Vec::new();
    let mut chars = source.char_indices().peekable();

    while let Some((i,ch)) = chars.next() {
        // println!("proccessing {ch}");
        match ch {
            '(' => tokens.push(Token::LeftParen),
            '\'' => tokens.push(Token::Quote),
            ')' => tokens.push(Token::RightParen),
            '"' => {
                while let Some((j,c)) = chars.next() {
                    if c == '\\' { chars.next(); }
                    if c == '"' { 
                        tokens.push(Token::String(&source[i+1..j]));
                        break;
                    }
                }
            },
            c if c.is_ascii_digit() => {
                let mut num = c.to_digit(10).unwrap() as i64;
                while let Some((_,c)) = chars.peek() {
                    if !c.is_ascii_digit() { break; }
                    num = num * 10 + c.to_digit(10).unwrap() as i64;
                    chars.next();
                }
                tokens.push(Token::Number(num));
            },
            c if c.is_whitespace() => {},
            _ => {
                let mut end = source.len();
                while let Some(&(j,nc)) = chars.peek() {
                    if nc.is_whitespace() || nc=='(' || nc==')' || nc=='\'' {
                        end = j;
                        break;
                    }
                    chars.next();
                }
                tokens.push(Token::Symbol(&source[i..end]));
            },
        }
    } 
    tokens
}

#[derive(Debug, Clone, PartialEq, Eq)]
enum Expr<'a> {
    Number(i64),
    String(&'a str),
    Symbol(&'a str),
    List(Vec<Expr<'a>>),
}

fn parse_exp<'a>(tokens: &mut Peekable<IntoIter<Token<'a>>>) -> Result<Expr<'a>,&'a str> {
    match tokens.next() {
        Some(Token::Number(n)) => Ok(Expr::Number(n)),
        Some(Token::String(s)) => Ok(Expr::String(s)),
        Some(Token::Symbol(s)) => Ok(Expr::Symbol(s)),
        Some(Token::Quote) => {
            let inner = parse_exp(tokens)?;
            Ok(Expr::List(vec![Expr::Symbol("quote"),inner]))
        },
        Some(Token::LeftParen) => {
            let mut list = Vec::new();
            loop {
                match tokens.peek() {
                    Some(Token::RightParen) => {
                        tokens.next();
                        return Ok(Expr::List(list));
                    },
                    Some(_) => list.push(parse_exp(tokens)?),
                    None => return Err("Unclosed left paren"),
                }
            }
        },
        _ => Err("Unexpected token"),
    }
}
fn parse<'a>(tokens: Vec<Token<'a>>) -> Result<Vec<Expr<'a>>, &'a str> {
    let mut iter = tokens.into_iter().peekable();
    let mut exprs = Vec::new();
    while iter.peek().is_some() {
        exprs.push(parse_exp(&mut iter)?);
    }
    Ok(exprs)
}

fn defun<'a>(expr: &mut Expr<'a>, func_table: &mut FuncTable<'a>, var_table: &mut VarTable<'a>) -> Result<(),&'a str>{
    if let Expr::List(list) = expr {
        if list.len() != 4 {
            return Err("invalid arg count");
        }
        let mut func = LispFn {
            args: Vec::new(),
            body: list[3].clone(), 
        };
        if let Expr::List(args) = &list[2] {
            for arg in args {
                if let Expr::Symbol(def) = arg {
                    func.args.push(def);
                } else {
                    return Err("wrong arg defination");
                }
            }
            if let Expr::Symbol(name) = &list[1] {
                func_table.insert(name, Func::Defined(func));
                Ok(())
            } else {
                Err("func name not found")
            }
        } else {
            Err("wrong arg defination")
        }
    } else {
        Err("failed to call")
    }
}

fn quote<'a>(expr: &mut Expr<'a>, func_table: &mut FuncTable<'a>, var_table: &mut VarTable<'a>) -> Result<(),&'a str>{
    if let Expr::List(list) = expr {
        if list.len() == 1 {
            *expr = Expr::List(Vec::new());
        } else {
            *expr = list[1].clone();
        }
        Ok(())
    } else {
        Err("failed call quote")
    }
}
fn eq<'a>(expr: &mut Expr<'a>, func_table: &mut FuncTable<'a>, var_table: &mut VarTable<'a>) -> Result<(),&'a str> {
    if let Expr::List(list) = expr {
        if list.len() <=1 {
            *list = vec![Expr::Number(1)];
            return Ok(())
        }
        eval(&mut list[1], func_table, var_table)?;
        for i in 2..list.len() {
            eval(&mut list[i], func_table, var_table)?;
            if list[i]!=list[1] {
                *list = Vec::new();
                return Ok(())
            }
        }
        *list = vec![Expr::Number(1)];
        Ok(())
    } else {
        Err("call eq failed: not a list")
    }
}

fn func_if<'a>(expr: &mut Expr<'a>, func_table: &mut FuncTable<'a>, var_table: &mut VarTable<'a>) -> Result<(),&'a str>{
    if let Expr::List(list) = expr {
        if list.len() != 4 {
            return Err("uncorrect arg count");
        }
        eval(&mut list[1],func_table,var_table)?;
        if list[1] != Expr::List(Vec::new()) {
            eval(&mut list[2], func_table, var_table)?;
            *expr = list[2].clone();
        } else {
            eval(&mut list[3], func_table, var_table)?;
            *expr = list[3].clone();
        }
        Ok(())
    } else {
        Err("call if faile: not a list")
    }
}
fn plus<'a>(expr: &mut Expr<'a>, func_table: &mut FuncTable<'a>, var_table: &mut VarTable<'a>) -> Result<(),&'a str>{
    if let Expr::List(list) = expr {
        let mut res = 0;
        for i in 1..list.len() {
            eval(&mut list[i], func_table, var_table)?;
            if let Expr::Number(n) = list[i] {
                res+=n;
            }
        }
        *expr = Expr::Number(res);
        Ok(())
    } else {
        Err("call if faile: not a list")
    }
}
fn minus<'a>(expr: &mut Expr<'a>, func_table: &mut FuncTable<'a>, var_table: &mut VarTable<'a>) -> Result<(),&'a str>{
    if let Expr::List(list) = expr {
        let mut res = 0;
        for i in 1..list.len() {
            eval(&mut list[i], func_table, var_table)?;
            if let Expr::Number(n) = list[i] {
                res-=n;
            }
        }
        *expr = Expr::Number(res);
        Ok(())
    } else {
        Err("call if faile: not a list")
    }
}
fn eval<'a>(
    expr: &mut Expr<'a>, 
    func_table: &mut FuncTable<'a>, 
    var_table: &mut VarTable<'a>,
) -> Result<(),&'a str> {
    match expr { Expr::Symbol(s) => { if let Some(val) = var_table.get(*s) {
                *expr = val.clone();
            }
            Ok(())
        },
        Expr::List(list) => {
            match list.first_mut() {
                None => return Ok(()),
                Some(Expr::Symbol(_)) => {}
                Some(head) => eval(head, func_table, var_table)?,
            }
            let Some(Expr::Symbol(s)) = list.first() else {
                return Ok(());
            };
            let s = *s;
            let Some(func) = func_table.get(s).cloned() else {
                // if let Some(var) = var_table.get(s).cloned() {
                //
                // }
                return Ok(());
            };
            match func {
                Func::Defined(f) => {
                    if list.len() != f.args.len() + 1 {
                        return Err("invalid arg count");
                    }
                    for arg in list.iter_mut().skip(1) {
                        eval(arg, func_table, var_table)?;
                    }
                    for i in 0..f.args.len() {
                        var_table.insert(f.args[i], list[i+1].clone());
                    }
                    let mut res = f.body.clone();
                    eval(&mut res, func_table, var_table)?;
                    for i in 0..f.args.len() {
                        var_table.remove(f.args[i]);
                    }
                    *expr = res;
                    Ok(())
                },
                Func::Builtin(f) => f(expr, func_table, var_table),
            }
        },
        _ => Ok(()),
    }
}
fn main() -> Result<(),Box<dyn Error>>{
    let source = env::args().nth(1).expect("need lisp source");
    let tokens = tokenize(&source);
    let mut exprs = parse(tokens)?;
    let mut func_table = FuncTable::new();
    let mut var_table = VarTable::new();
    func_table.insert("if", Func::Builtin(func_if));
    func_table.insert("eq", Func::Builtin(eq));
    func_table.insert("defun", Func::Builtin(defun));
    func_table.insert("quote", Func::Builtin(quote));
    func_table.insert("+", Func::Builtin(plus));
    func_table.insert("-", Func::Builtin(minus));
    for expr in &mut exprs {
        eval(expr, &mut func_table, &mut var_table)?;
    }
    for expr in exprs {
        match expr {
            Expr::Number(n) => println!("{n}"),
            Expr::String(s) => println!("{s}"),
            _ => {}
        }
    }
    Ok(())
}
