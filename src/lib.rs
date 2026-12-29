#![doc = include_str!("../README.md")]
#![no_std]

extern crate alloc;

use alloc::string::{String, ToString};
use litemap::LiteMap;
use core::fmt::Write;
use alloc::sync::Arc;
use alloc::vec::Vec;

mod tokenizer;
mod builtin;
mod engine;
mod parser;
mod names;

use engine::Expression;
use names::Names;

pub use builtin::{BuiltIn, Stores, ValueMap, StrIndex, VecIndex, MapIndex};
pub use parser::Error as ParsingError;
pub use engine::Engine;

const VOID_TYPE: TypeIndex = builtin::BuiltInType::Void as TypeIndex;
const VOID_CANDIDATE: FilterCandidate = FilterCandidate::Type(VOID_TYPE);

pub type Logger = fn(func: &str, line: usize, level: u8, message: &str);

/// Rust functions exposed to rush code
pub type BuiltInFunc = fn(&mut Engine, Vec<Value>) -> FuncRes;
type FuncRes = Result<Value, Panic>;

pub type TypeFilter = Arc<[FilterCandidate]>;

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum FilterCandidate {
    Type(TypeIndex),
    Alias(AliasIndex),
    Trait(TraitIndex),
}

/// Index to an alias in a [`Context`]
pub type AliasIndex = usize;
/// Index to a struct in a [`Context`]
pub type TypeIndex = usize;
/// Index to a trait in a [`Context`]
pub type TraitIndex = usize;

/// Index to a function in a [`Context`]
pub type FuncIndex = usize;
/// Index to an identifier in a [`Context`]
pub type NameIndex = usize;
/// Index to a constant expression in a [`Context`]
pub type ConstIndex = usize;

/// Object that can represent any rush value
#[derive(Clone, Debug)]
pub struct Value {
    pub built_in: BuiltIn,
    pub type_index: TypeIndex,
}

impl Default for Value {
    fn default() -> Self {
        Self::from(BuiltIn::None)
    }
}

/// Runtime failure
pub struct Panic {
    call_stack: Vec<(String, usize)>,
    message: &'static str,
    data: Vec<Value>,
}

impl Panic {
    pub fn new<const N: usize>(message: &'static str, data: [Value; N]) -> Self {
        Self {
            message,
            call_stack: Vec::new(),
            data: data.into(),
        }
    }

    fn add_to_call_stack(&mut self, step: String, line: usize) {
        self.call_stack.push((step, line));
    }

    pub fn dump(&self, engine: &Engine) -> String {
        let mut out = String::new();

        let _ = writeln!(out, "panic: {}", self.message);

        let _ = writeln!(out, "\nbacktrace:");
        let mut i = self.call_stack.len();
        for (step, line) in &self.call_stack {
            let _ = writeln!(out, "{i}. {step} (line {line})");
            i -= 1;
        }

        if !self.data.is_empty() {
            let _ = writeln!(out, "\ndebugging values:");
        }

        let ctx = &engine.context;

        i = self.data.len();
        for value in &self.data {
            let fg_type = &ctx.types[value.type_index];
            let path = &fg_type.canonical_path;
            let mut repr = String::new();
            ctx.stringify_path(path, &mut repr);
            repr += "] ";

            builtin::dump(&mut repr, &engine.stores, &engine.context, &value);

            let mut truncated = false;

            while repr.len() > 80 {
                truncated = true;
                repr.pop();
            }

            if truncated {
                repr.push('…');
            }

            let _ = writeln!(out, "{i}. [{repr}");
            i -= 1;
        }

        out
    }
}

// sorted by name charstring value (not raw name index)
type Fields = Vec<(NameIndex, TypeFilter)>;

struct Type {
    methods: LiteMap<NameIndex, FuncIndex>,
    traits: LiteMap<TypeIndex, ()>,
    canonical_path: ItemPath,
    fields: Fields,
}

#[derive(Clone)]
enum FuncData {
    BuiltIn(BuiltInFunc),
    Redirect(FuncIndex),
    Rush(engine::Block),
}

#[derive(Clone)]
struct Function {
    parameters: Vec<(NameIndex, TypeFilter)>,
    canonical_path: ItemPath,
    return_type: TypeFilter,
    from_trait: bool,
    data: FuncData,
}

#[derive(Clone)]
struct Trait {
    provided: LiteMap<NameIndex, FuncIndex>,
    required: Vec<NameIndex>,
    canonical_path: ItemPath,
}

#[derive(Clone, Debug, PartialEq, Eq)]
enum Item {
    Type(TypeIndex),
    Function(FuncIndex),
    Redirect(ItemPath),
    Const(ConstIndex),
    Trait(TraitIndex),
    Alias(AliasIndex),
    Group,
}

type ItemPath = Arc<[NameIndex]>;
type Resolver = LiteMap<ItemPath, Item>;

/// Registry of all defined items (function, type or constant)
pub struct Context {
    built_in_funcs: LiteMap<&'static str, BuiltInFunc>,
    constants: Vec<Expression>,
    traits: Vec<Trait>,
    functions: Vec<Function>,
    aliases: Vec<TypeFilter>,
    types: Vec<Type>,
    names: Names,
    resolver: Resolver,
}

impl Context {
    fn empty() -> Self {
        Self {
            built_in_funcs: LiteMap::new(),
            resolver: LiteMap::new(),
            names: Names::empty(),
            constants: Vec::new(),
            functions: Vec::new(),
            aliases: Vec::new(),
            traits: Vec::new(),
            types: Vec::new(),
        }
    }

    pub fn new() -> Self {
        let std_code = include_str!("std.rush");
        let mut this = Self::empty();
        this.names = Names::default();
        builtin::init(&mut this);
        this.define("std", std_code).unwrap();
        builtin::check_builtin_types(&this);
        this
    }

    pub fn add_builtin(&mut self, name: &'static str, ptr: BuiltInFunc) {
        if self.built_in_funcs.try_insert(name, ptr).is_some() {
            panic!("this name is already occupied by another built-in function");
        }
    }

    fn stringify_path(&self, path: &[NameIndex], out: &mut String) {
        for index in path {
            *out += &self.names[*index];
            *out += "::";
        }

        out.pop();
        out.pop();
    }

    fn tag_trait_fellows(&mut self) {
        for (trait_index, trait_def) in self.traits.iter().enumerate() {
            for type_def in self.types.iter_mut() {
                let has_method = |name| type_def.methods.contains_key(name);
                let is_fellow = trait_def.required.iter().all(has_method);

                if !is_fellow {
                    continue;
                }

                type_def.traits.insert(trait_index, ());

                for (name, func_index) in &trait_def.provided {
                    type_def.methods.try_insert(*name, *func_index);
                }
            }
        }
    }

    fn trait_cleanup(&mut self) {
        let not_from_trait = |_: &NameIndex, i: &FuncIndex| {
            !self.functions[*i].from_trait
        };

        for type_def in self.types.iter_mut() {
            type_def.methods.retain(not_from_trait);
            type_def.traits.clear();
        }
    }

    fn is_trait_fellow(&self, value_type: TypeIndex, trait_type: TypeIndex) -> bool {
        self.types[value_type].traits.contains_key(&trait_type)
    }

    pub fn define(&mut self, mod_name: &str, module: &str) -> Result<(), ParsingError> {
        let mut slice = module;
        let Ok(tokens) = tokenizer::tokenize(&mut slice) else {
            let tokenized_len = module.len() - slice.len();
            let tokenized = &module[..tokenized_len];
            let line = tokenized.lines().count();

            return Err(ParsingError {
                message: "failed to tokenize",
                line,
            });
        };

        parser::define(self, mod_name, &tokens)
    }

    pub fn find_func(&self, module: &str, function: &str) -> Option<FuncIndex> {
        let mut main_i = None;

        let module = self.names.find(module)?;
        let function = self.names.find(function)?;

        for (i, func) in self.functions.iter().enumerate() {
            let [m, f] = &*func.canonical_path else {
                continue;
            };

            if [*m, *f] == [module, function] {
                let None = main_i.replace(i) else {
                    return None;
                };
            }
        }

        main_i
    }
}
