use rush::Context;

fn log(func: &str, line: usize, level: u8, msg: &str) {
    let levels = ["error", " warn", " info", "debug", "trace"];
    let level_str = levels[level as usize];
    println!("[{func}:{line} {level_str}] {msg}");
}

fn main() {
    let mut context = Context::new();
    let src = include_str!("test.rush");
    if let Err(error) = context.define("test", src) {
        println!("syntax error: {} (line {})", error.message, error.line);
        return;
    }

    if let Err(panic) = context.run(log) {
        println!("--------------------------------");
        println!("{panic}");
    }
}
