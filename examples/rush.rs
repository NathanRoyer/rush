use std::fs::read_to_string;
use std::io::Write;

use rush::{Context, Engine};

fn log(_func: &str, _line: usize, _level: u8, msg: &str) {
    println!("{msg}");
}

fn run(src: &str) -> bool {
    let mut context = Context::new();
    if let Err(error) = context.define("test", src) {
        println!("syntax error: {} (line {})", error.message, error.line);
        return true;
    }

    let main_func = context.find_func("test", "main").unwrap();

    let mut engine = Engine::new(context, log);

    if let Err(panic) = engine.call_nice::<()>(main_func, &[]) {
        println!("--------------------------------");
        println!("{panic}");
        return true;
    }

    let report = engine.collect_forgotten();

    if !report.is_empty() {
        println!("warning: items were missed by dropped value collection:\n{}", report);
    }

    false
}

fn main() {
    let mut argv = std::env::args();
    let mut scripts = Vec::new();
    let _rush = argv.next();

    while let Some(path) = argv.next() {
        match read_to_string(&path) {
            Ok(script) => scripts.push(script),
            Err(error) => {
                println!("failed to read {path}: {error}");
                return;
            },
        };
    }

    for script in &scripts {
        run(&script);
    }

    if !scripts.is_empty() {
        return;
    }

    let mut input = String::new();
    let mut stdout = std::io::stdout();
    let stdin = std::io::stdin();

    loop {
        stdout.write_all(b"> ").expect("failed to write prompt");
        stdout.flush().expect("failed to write prompt");
        let prev_len = input.len();

        stdin
            .read_line(&mut input)
            .expect("failed to read line");

        if &input[prev_len..] == "exit\n" {
            break;
        }

        let script = format!("fn main(){{ info({{ {input} }}?); }}");

        if run(&script) {
            input.truncate(prev_len);
        } else if !input.trim_end().ends_with(";") {
            input.push(';');
        }
    }
}
