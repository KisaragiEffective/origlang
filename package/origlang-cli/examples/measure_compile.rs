use origlang_ir::{IntoVerbatimSequencedIR, IR1, IR2};
use origlang_ir_optimizer::lower::{LowerStep, TheTranspiler};
use origlang_ir_optimizer::preset::{OptimizationPreset, SimpleOptimization};
use origlang_lexer::Lexer;
use origlang_parser::parser::Parser;
use origlang_typecheck::type_check::TypeChecker;
use std::error::Error;
use std::io::{self, Write};
use std::path::Path;
use std::time::Instant;

type CompileResult = Result<(), Box<dyn Error + Send + Sync>>;

fn time<T>(phase: &str, run: impl FnOnce() -> T) -> T {
    let start = Instant::now();
    let result = run();
    println!("{phase}\t{:.6}", start.elapsed().as_secs_f64() * 1_000.0);
    io::stdout().flush().expect("cannot write timing results");
    result
}

fn measure(path: &Path) -> CompileResult {
    let source = std::fs::read_to_string(path)?;
    let tokens = time("lex", || Lexer::create(&source).into());
    let ast = time("parse", || Parser::new(tokens).parse())?;
    let typed = time("typecheck", || TypeChecker::new().check(ast))?;
    let ir = time("ir", || typed.into_ir());
    let transpiler = TheTranspiler::new(&SimpleOptimization);
    let ir = time("optimize_ir1", || {
        OptimizationPreset::<IR1>::optimize(&SimpleOptimization, ir)
    });
    let ir = time("lower", || transpiler.lower(ir));
    let ir = time("optimize_ir2", || {
        OptimizationPreset::<IR2>::optimize(&SimpleOptimization, ir)
    });
    drop(ir);
    Ok(())
}

fn main() -> CompileResult {
    let mut args = std::env::args_os().skip(1);
    let (Some(input), Some(stack)) = (args.next(), args.next()) else {
        return Err("usage: measure_compile <file> <stack-bytes>".into());
    };
    if args.next().is_some() {
        return Err("usage: measure_compile <file> <stack-bytes>".into());
    }
    let stack = stack
        .to_str()
        .ok_or("invalid stack size")?
        .parse::<usize>()?;
    if stack == 0 {
        return Err("stack size must be positive".into());
    }

    match std::thread::Builder::new()
        .stack_size(stack)
        .spawn(move || measure(Path::new(&input)))?
        .join()
    {
        Ok(result) => result,
        Err(_) => Err("compiler thread panicked".into()),
    }
}
