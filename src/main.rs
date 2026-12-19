use std::collections::HashMap;
use std::env;
use std::error::Error;
use std::iter::Peekable;
use std::rc::Rc;
use std::vec::IntoIter;

#[derive(Clone)]
struct LispFn<'a> {
    args: Vec<&'a str>,
    body: Expr<'a>,
}
#[derive(Clone)]
enum Func<'a> {
    Special(fn(&[Expr<'a>],&mut FuncTable<'a>, &VarTable<'a>) -> Result<Value<'a>,String>),
    Builtin(fn(&[Value<'a>],&mut FuncTable<'a>, &VarTable<'a>) -> Result<Value<'a>,String>),
    Defined(Rc<LispFn<'a>>),
}
type FuncTable<'a> = HashMap<&'a str, Func<'a>>;
type VarTable<'a> = HashMap<&'a str, Value<'a>>;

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
#[derive(Clone,PartialEq,Eq,Debug)]
enum Value<'a> {
    Number(i64),
    String(&'a str),
    Symbol(&'a str),
    List(Rc<Vec<Value<'a>>>),
}
fn eval_batch<'a>(
    exprs: &[Expr<'a>],
    func_table: &mut FuncTable<'a>,
    var_table: &VarTable<'a>,
) -> Result<Vec<Value<'a>>,String> {
    exprs
        .iter()
        .map(|e| eval(e, func_table, var_table))
        .collect()
}
fn eval<'a>(
    expr: &Expr<'a>,
    func_table: &mut FuncTable<'a>,
    var_table: &VarTable<'a>,
) -> Result<Value<'a>,String>{
    match expr {
        Expr::Number(n) => Ok(Value::Number(*n)),
        Expr::String(s) => Ok(Value::String(s)),
        Expr::Symbol(name) => {
            if let Some(v) = var_table.get(name).cloned() {
                Ok(v)
            } else {
                Err(format!("var not found in this scope: `{name}`").to_string())
            }
        },
        Expr::List(list) => {
            let Some((head,args)) = list.split_first() else {
                return Ok(Value::List(Rc::new(eval_batch(list, func_table, var_table)?)));
            };
            let func_name = match head {
                Expr::Symbol(s) => *s,
                other => match eval(other, func_table, var_table)? {
                    Value::Symbol(s) => s,
                    _ => return Err("head not a function".to_string()),
                },
            };
            let func = func_table
                .get(func_name)
                .cloned()
                .ok_or_else(|| format!("unkown func name `{func_name}`"))?;
            match func {
                Func::Special(sf) => sf(args, func_table, var_table),
                Func::Builtin(bf) => bf(&eval_batch(args, func_table, var_table)?, func_table, var_table),
                Func::Defined(df) => {
                    if df.args.len() != args.len() {
                        return Err(format!(
                            "expect {} args, but found {}",
                            df.args.len(),
                            args.len()
                        ));
                    }
                    let args = eval_batch(args, func_table, var_table)?;
                    let mut local_var = VarTable::new();
                    for (name, val) in df.args.iter().zip(args) {
                        local_var.insert(*name, val);
                    }
                    eval(&df.body, func_table, &local_var)
                }
            }
        },
    }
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

fn calc<'a>(expr: &Expr<'a>) -> Value<'a> {
    match expr {
        Expr::Number(n) => Value::Number(*n),
        Expr::String(s) => Value::String(s),
        Expr::Symbol(s) => Value::Symbol(s),
        Expr::List(list) => {
            let items = list.iter().map(calc).collect();
            Value::List(Rc::new(items))
        }
    }
}
fn defun<'a>(exprs: &[Expr<'a>], func_table: &mut FuncTable<'a>, _var_table: &VarTable<'a>) -> Result<Value<'a>,String>{
    let [name_expr, args_expr, body] = exprs else {
        return Err(format!("defun expects 3 arguments, found {}", exprs.len()));
    };
    let Expr::Symbol(name) = *name_expr else {
        return Err("defun expects a symbol as function name".to_string());
    };

    let Expr::List(args) = args_expr else {
        return Err("defun expects a parameter list".to_string());
    };

    let mut arg_names = Vec::with_capacity(args.len());
    for arg in args {
        match *arg {
            Expr::Symbol(s) => arg_names.push(s),
            _ => return Err("defun parameter must be a symbol".to_string()),
        }
    }
    func_table.insert(
        name,
        Func::Defined(Rc::new(LispFn {
            args: arg_names,
            body: body.clone(),
        })),
    );
    Ok(Value::Symbol(name))
}

fn quote<'a>(exprs: &[Expr<'a>], _func_table: &mut FuncTable<'a>, _var_table: &VarTable<'a>) -> Result<Value<'a>,String>{
    let [target] = exprs else {
        return Err(format!("quote expects 1 argument, found {}", exprs.len()));
    };
    Ok(calc(target))
}
impl<'a> Value<'a> {
    fn nil() -> Value<'a> {
        Value::List(Rc::new(Vec::new()))
    } 
} 
fn eq<'a>(args: &[Value<'a>], _func_table: &mut FuncTable<'a>, _var_table: &VarTable<'a>) -> Result<Value<'a>,String> {
    let Some((head,left)) = args.split_first() else {
        return Err("".to_string());
    };
    for e in left {
        if head != e {
            return Ok(Value::nil());
        }
    }
    Ok(Value::Symbol("true"))
}

fn func_if<'a>(exprs: &[Expr<'a>], func_table: &mut FuncTable<'a>, var_table: &VarTable<'a>) -> Result<Value<'a>,String>{
    let [cond, tb, fb] = exprs else {
        return Err("this is not a if expression".to_string());
    };
    if eval(cond, func_table, var_table)? != Value::nil() {
        eval(tb, func_table, var_table)
    } else {
        eval(fb, func_table, var_table)
    }
}
fn plus<'a>(args: &[Value<'a>], _func_table: &mut FuncTable<'a>, _var_table: &VarTable<'a>) -> Result<Value<'a>,String>{
    let mut res = 0;
    for arg in args {
        let Value::Number(n) = arg else {
            return Err("plus needs numbers".to_string());
        };
        res += n;
    }
    Ok(Value::Number(res))
}
fn minus<'a>(args: &[Value<'a>], _func_table: &mut FuncTable<'a>, _var_table: &VarTable<'a>) -> Result<Value<'a>,String>{
    let mut res = 0;
    for arg in args {
        let Value::Number(n) = arg else {
            return Err("plus needs numbers".to_string());
        };
        res -= n;
    }
    Ok(Value::Number(res))
}
fn main() -> Result<(),Box<dyn Error>>{
    let source = env::args().nth(1).expect("need lisp source");
    let tokens = tokenize(&source);
    let exprs = parse(tokens)?;
    let mut func_table = FuncTable::new();
    let var_table = VarTable::new();
    func_table.insert("if", Func::Special(func_if));
    func_table.insert("eq", Func::Builtin(eq));
    func_table.insert("defun", Func::Special(defun));
    func_table.insert("quote", Func::Special(quote));
    func_table.insert("+", Func::Builtin(plus));
    func_table.insert("-", Func::Builtin(minus));
    for v in eval_batch(&exprs, &mut func_table, &var_table)? {
        println!("{:?}", v);
    }
    Ok(())
}
