## rush

Rush is a programming language with the following features:

- interpreted; this library implements the interpreter
- most of the syntax imitates rust
- in function calls, primitives are passed by value and the rest is passed by reference
- let bindings, function arguments and struct fields can be type-restricted (somewhat strong typing)
- only dependency is `litemap` (and `alloc`) and it works in no_std

It was designed for plugin systems.

The language doesn't have a specification or reference at the moment.

Take a look at `examples/test.rush` or `src/std.rush` to see more rush code.

### How to use

```rust
fn logger(_func: &str, _line: usize, _level: u8, msg: &str) {
    println!("{msg}");
}

let mut context = Context::new();
let src = "fn main() { info(\"hello world!\"); }";

if let Err(error) = context.define("test", src) {
    println!("syntax error: {} (line {})", error.message, error.line);
    return;
}

let Some(func_index) = context.find_func("test", "main") else {
    println!("failed to find test::main()");
    return;
};

let mut engine = Engine::new(context, logger);

if let Err(panic) = engine.call_nice::<()>(func_index, &[]) {
    println!("{panic}");
}
```
