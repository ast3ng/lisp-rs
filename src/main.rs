use std::collections::HashMap;
use std::{env, fs};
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
    Builtin(fn(&[Expr<'a>],&mut FuncTable<'a>, &VarTable<'a>) -> Result<Expr<'a>,String>),
    Defined(Rc<LispFn<'a>>),
}
type FuncTable<'a> = HashMap<&'a str, Func<'a>>;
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
            ';' => {
                for (_,c) in chars.by_ref() {
                    if c=='\n' {
                        break;
                    }
                }
            },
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
    List(Rc::<Vec<Expr<'a>>>),
}

fn eval_batch<'a>(
    exprs: &[Expr<'a>],
    func_table: &mut FuncTable<'a>,
    var_table: &VarTable<'a>,
) -> Result<Vec<Expr<'a>>,String> {
    exprs
        .iter()
        .map(|e| eval(e, func_table, var_table))
        .collect()
}
fn eval<'a>(
    expr: &Expr<'a>,
    func_table: &mut FuncTable<'a>,
    var_table: &VarTable<'a>,
) -> Result<Expr<'a>,String>{
    match expr {
        Expr::Symbol(name) => {
            if let Some(v) = var_table.get(name).cloned() {
                Ok(v)
            } else {
                Err(format!("var not found in this scope: `{name}`").to_string())
            }
        },
        Expr::List(list) => {
            let Some((head,args)) = list.split_first() else {
                return Ok(Expr::List(Rc::new(eval_batch(list, func_table, var_table)?)));
            };
            let func_name = match head {
                Expr::Symbol(s) => *s,
                other => match eval(other, func_table, var_table)? {
                    Expr::Symbol(s) => s,
                    _ => return Err("head not a function".to_string()),
                },
            };
            let func = func_table
                .get(func_name)
                .cloned()
                .ok_or_else(|| format!("unkown func name `{func_name}`"))?;
            match func {
                Func::Builtin(bf) => bf(args, func_table, var_table),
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
	_ => Ok(expr.clone()),
    }
}
fn parse_exp<'a>(tokens: &mut Peekable<IntoIter<Token<'a>>>) -> Result<Expr<'a>,&'a str> {
    match tokens.next() {
        Some(Token::Number(n)) => Ok(Expr::Number(n)),
        Some(Token::String(s)) => Ok(Expr::String(s)),
        Some(Token::Symbol(s)) => Ok(Expr::Symbol(s)),
        Some(Token::Quote) => {
            let inner = parse_exp(tokens)?;
            Ok(Expr::List(Rc::new(vec![Expr::Symbol("quote"),inner])))
        },
        Some(Token::LeftParen) => {
            let mut list = Vec::new();
            loop {
                match tokens.peek() {
                    Some(Token::RightParen) => {
                        tokens.next();
                        return Ok(Expr::List(Rc::new(list)));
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

fn defun<'a>(exprs: &[Expr<'a>], func_table: &mut FuncTable<'a>, _var_table: &VarTable<'a>) -> Result<Expr<'a>,String>{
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
    for arg in args.as_ref() {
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
    Ok(Expr::Symbol(name))
}

fn quote<'a>(exprs: &[Expr<'a>], _func_table: &mut FuncTable<'a>, _var_table: &VarTable<'a>) -> Result<Expr<'a>,String>{
    let [target] = exprs else {
        return Err(format!("quote expects 1 argument, found {}", exprs.len()));
    };
    Ok(target.clone())
}
impl<'a> Expr<'a> {
    fn nil() -> Expr<'a> {
        Expr::List(Rc::new(Vec::new()))
    } 
} 
fn eq<'a>(args: &[Expr<'a>], func_table: &mut FuncTable<'a>, var_table: &VarTable<'a>) -> Result<Expr<'a>,String> {
    let args = eval_batch(args, func_table, var_table)?;
    let Some((head,left)) = args.split_first() else {
        return Err("".to_string());
    };
    for e in left {
        if head != e {
            return Ok(Expr::nil());
        }
    }
    Ok(Expr::Symbol("true"))
}

fn func_if<'a>(exprs: &[Expr<'a>], func_table: &mut FuncTable<'a>, var_table: &VarTable<'a>) -> Result<Expr<'a>,String>{
    // let exprs = eval_batch(exprs,func_table,var_table)?;
    let [ref cond,ref tb,ref fb] = exprs[..] else {
        return Err("this is not a if expression".to_string());
    };
    if eval(cond, func_table, var_table)? != Expr::nil() {
        eval(tb, func_table, var_table)
    } else {
        eval(fb, func_table, var_table)
    }
}
fn plus<'a>(args: &[Expr<'a>], func_table: &mut FuncTable<'a>, var_table: &VarTable<'a>) -> Result<Expr<'a>,String>{
    let args = eval_batch(args,func_table,var_table)?;
    let mut res = 0;
    for arg in args {
        let Expr::Number(n) = arg else {
            return Err("plus needs numbers".to_string());
        };
        res += n;
    }
    Ok(Expr::Number(res))
}
fn minus<'a>(args: &[Expr<'a>], func_table: &mut FuncTable<'a>, var_table: &VarTable<'a>) -> Result<Expr<'a>,String>{
    let args = eval_batch(args,func_table,var_table)?;
    let mut res = 0;
    for arg in args {
        let Expr::Number(n) = arg else {
            return Err("plus needs numbers".to_string());
        };
        res -= n;
    }
    Ok(Expr::Number(res))
}
fn car<'a>(args: &[Expr<'a>], func_table: &mut FuncTable<'a>, var_table: &VarTable<'a>) -> Result<Expr<'a>,String>{
    let args = eval_batch(args, func_table, var_table)?;
    let Some(Expr::List(list)) = args.into_iter().next() else {
        return Err("need list arg".to_string());
    };
    let Some(head) = list.first() else {
        return Err("empty list".to_string());
    };
    Ok(head.clone())
}
fn cdr<'a>(args: &[Expr<'a>], func_table: &mut FuncTable<'a>, var_table: &VarTable<'a>) -> Result<Expr<'a>,String>{
    let args = eval_batch(args, func_table, var_table)?;
    let Some(Expr::List(list)) = args.into_iter().next() else {
        return Err("need list arg".to_string());
    };
    let Some((_,tail)) = list.split_first() else {
        return Err("empty list".to_string());
    };
    Ok(Expr::List(Rc::new(tail.iter().map(Clone::clone).collect())))
}
fn cons<'a>(args: &[Expr<'a>], func_table: &mut FuncTable<'a>, var_table: &VarTable<'a>) -> Result<Expr<'a>,String>{
    let args = eval_batch(args, func_table, var_table)?;
    let Ok([el,Expr::List(list)]) = <[_;2]>::try_from(args) else {
        return Err("need 2 args".to_string());
    };
    let mut list = list.as_ref().clone();
    list.insert(0, el);
    Ok(Expr::List(Rc::new(list)))
}
fn print_expr<'a>(expr: &Expr<'a>) {
    match expr {
        Expr::Number(n) => print!("{},",n),
        Expr::String(s) => print!("\"{s}\","),
        Expr::Symbol(s) => print!("{},",s),
        Expr::List(list) => {
            print!("[");
            for e in list.iter() {
                print_expr(e);
            }
            print!("]");
        }
    }
}
fn print<'a>(args: &[Expr<'a>], func_table: &mut FuncTable<'a>, var_table: &VarTable<'a>) -> Result<Expr<'a>,String>{
    let args = eval_batch(args, func_table, var_table)?;
    let Some(e) = args.first() else {
        return Err("needs 1 arg".to_string());
    };
    print_expr(e);
    println!();
    Ok(Expr::nil())
}
fn eval_func<'a>(args: &[Expr<'a>], func_table: &mut FuncTable<'a>, var_table: &VarTable<'a>) -> Result<Expr<'a>,String>{
    if args.is_empty() {
        return Err("needs 1 arg".to_string());
    }
    let args = eval_batch(args, func_table, var_table)?;
    eval(&args[0], func_table, var_table)
}
fn run<'a>(code: &'a str) -> Result<Vec<Expr<'a>>,String> {
    let tokens = tokenize(code);
    let exprs = parse(tokens)?;
    let mut func_table = FuncTable::new();
    let var_table = VarTable::new();
    func_table.insert("if", Func::Builtin(func_if));
    func_table.insert("eq", Func::Builtin(eq));
    func_table.insert("defun", Func::Builtin(defun));
    func_table.insert("quote", Func::Builtin(quote));
    func_table.insert("+", Func::Builtin(plus));
    func_table.insert("-", Func::Builtin(minus));
    func_table.insert("car", Func::Builtin(car));
    func_table.insert("cdr", Func::Builtin(cdr));
    func_table.insert("cons", Func::Builtin(cons));
    func_table.insert("print", Func::Builtin(print));
    func_table.insert("eval", Func::Builtin(eval_func));
    eval_batch(&exprs, &mut func_table, &var_table)
}
fn main() -> Result<(),Box<dyn Error>>{
    let path = env::args().nth(1).expect("need lisp source");
    let code = fs::read_to_string(path)?;
    run(&code)?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use std::assert_matches;
    use super::{Expr, run};
    #[test]
    fn plus(){
        assert_eq!(run("(+ 1 2)"), Ok(vec![Expr::Number(3)]));
        assert_eq!(run("(+ 1)"), Ok(vec![Expr::Number(1)]));
        assert_eq!(run("(+ 1 2 3)"), Ok(vec![Expr::Number(6)]));
        assert_eq!(run("(+)"), Ok(vec![Expr::Number(0)]));

        assert_matches!(run("(+ 1 -1)"), Err(_));
        assert_matches!(run("(+ \"a\")"), Err(_));
    }
    #[test]
    fn minus(){
        assert_eq!(run("(- 1 2)"), Ok(vec![Expr::Number(-3)]));
        assert_eq!(run("(- 1)"), Ok(vec![Expr::Number(-1)]));
        assert_eq!(run("(- 1 2 3)"), Ok(vec![Expr::Number(-6)]));
        assert_eq!(run("(-)"), Ok(vec![Expr::Number(0)]));

        assert_matches!(run("(- 1 -1)"), Err(_));
        assert_matches!(run("(- \"a\")"), Err(_));
    }
    #[test]
    fn defun(){
        assert_eq!(run("(defun plus3 (x) (+ x 3)) (plus3 3)"), Ok(vec![Expr::Symbol("plus3"),Expr::Number(6)]));
        assert_eq!(run("(defun three () 3) (three)"), Ok(vec![Expr::Symbol("three"),Expr::Number(3)]));

        //todo more
    }
}
