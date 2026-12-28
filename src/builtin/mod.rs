use super::{NameIndex, TypeIndex, FuncIndex, Context, Value, FuncRes, Panic, Item};
use super::engine::{Engine, Expression};
use alloc::string::String;
use core::cmp::Ordering;
use core::fmt::Write;
use alloc::sync::Arc;
use alloc::vec::Vec;

pub use store::{Stores, ValueMap, StrIndex, VecIndex, MapIndex, RefCount};
pub use util::{dump, map_find};

use util::{type_of, println, dump_entry, get, set, ordering};
use util::{push, len, has, nth, find, copy_str, cut_str};
use math::{add, subtract, multiply, divide, clamp, abs};

use math::{OP_ROUND, OP_FLOOR, OP_FRACT, OP_CEIL, f64_op};
use util::{BOOL_AND, BOOL_XOR, BOOL_OR, bool_op};
use util::{T_F64, T_REG, T_INT, num_from};

mod store;
mod math;
mod util;

/// Core underlying object of all [`Value`]s
#[derive(Clone, Debug, Default)]
pub enum BuiltIn {
    #[default]
    None,
    Bool(bool),
    Int(i128),
    Reg(usize),
    Float(f64),
    Str(StrIndex, RefCount),
    Vec(VecIndex, RefCount),
    Map(MapIndex, RefCount),
    Type(TypeIndex),
    Func(FuncIndex),
    Name(NameIndex),
}

// note: order matters
#[repr(usize)]
pub enum BuiltInType {
    Void = 0,
    Bool,
    Int,
    Reg,
    Float,
    Str,
    Vec,
    Map,
    Type,
    Func,
    Name,
}

pub fn init(ctx: &mut Context) {
    ctx.built_in_funcs.insert("error", println::<0>);
    ctx.built_in_funcs.insert("warn", println::<1>);
    ctx.built_in_funcs.insert("info", println::<2>);
    ctx.built_in_funcs.insert("debug", println::<3>);
    ctx.built_in_funcs.insert("trace", println::<4>);

    ctx.built_in_funcs.insert("greater_equal", ordering::<1, 0>);
    ctx.built_in_funcs.insert("less_equal", ordering::<-1, 0>);
    ctx.built_in_funcs.insert("different", ordering::<-1, 1>);
    ctx.built_in_funcs.insert("greater", ordering::<1, 1>);
    ctx.built_in_funcs.insert("equal", ordering::<0, 0>);
    ctx.built_in_funcs.insert("less", ordering::<-1, -1>);

    ctx.built_in_funcs.insert("subtract", subtract);
    ctx.built_in_funcs.insert("multiply", multiply);
    ctx.built_in_funcs.insert("type_of", type_of);
    ctx.built_in_funcs.insert("dump", dump_entry);
    ctx.built_in_funcs.insert("divide", divide);
    ctx.built_in_funcs.insert("clamp", clamp);
    ctx.built_in_funcs.insert("push", push);
    ctx.built_in_funcs.insert("add", add);
    ctx.built_in_funcs.insert("get", get);
    ctx.built_in_funcs.insert("set", set);
    ctx.built_in_funcs.insert("abs", abs);
    ctx.built_in_funcs.insert("len", len);
    ctx.built_in_funcs.insert("has", has);
    ctx.built_in_funcs.insert("find", find);
    ctx.built_in_funcs.insert("copy", copy_str);
    ctx.built_in_funcs.insert("cut", cut_str);

    ctx.built_in_funcs.insert("and", bool_op::<BOOL_AND>);
    ctx.built_in_funcs.insert("xor", bool_op::<BOOL_XOR>);
    ctx.built_in_funcs.insert("or", bool_op::<BOOL_OR>);

    ctx.built_in_funcs.insert("nth_key", nth::<true>);
    ctx.built_in_funcs.insert("nth_value", nth::<false>);

    ctx.built_in_funcs.insert("round", f64_op::<OP_ROUND>);
    ctx.built_in_funcs.insert("floor", f64_op::<OP_FLOOR>);
    ctx.built_in_funcs.insert("fract", f64_op::<OP_FRACT>);
    ctx.built_in_funcs.insert("ceil", f64_op::<OP_CEIL>);

    ctx.built_in_funcs.insert("reg_from", num_from::<T_REG>);
    ctx.built_in_funcs.insert("int_from", num_from::<T_INT>);
    ctx.built_in_funcs.insert("f64_from", num_from::<T_F64>);

    let mut push_const = |name: &str, expr: Expression| {
        let item = Item::Const(ctx.constants.len());
        ctx.constants.push(expr);
        let path = [ctx.names.get(name)];
        ctx.resolver.insert(path.into(), item);
    };

    push_const("false", Expression::Bool(false));
    push_const("true", Expression::Bool(true));
    push_const("NONE", Expression::None);
}

// makes sure the stdlib maps well with the internal constants
pub fn check_builtin_types(ctx: &Context) {
    let check = |name: &str, index: TypeIndex| {
        let Some(n) = ctx.types[index].canonical_path.last() else {
            panic!("No canonical_path for built-in type {name}");
        };

        let item = &ctx.names[*n];

        if name != item {
            panic!("built-in type {name} has unexpected name: {item}");
        }
    };

    assert_eq!(super::VOID_TYPE, BuiltInType::Void as _);

    check("void", BuiltInType::Void as _);
    check("bool", BuiltInType::Bool as _);
    check("int", BuiltInType::Int as _);
    check("reg", BuiltInType::Reg as _);
    check("f64", BuiltInType::Float as _);
    check("Str", BuiltInType::Str as _);
    check("Vec", BuiltInType::Vec as _);
    check("Map", BuiltInType::Map as _);
    check("type_ref", BuiltInType::Type as _);
    check("func_ref", BuiltInType::Func as _);
    check("name_ref", BuiltInType::Name as _);
}

pub fn equal_test(engine: &Engine, a: &Value, b: &Value) -> bool {
    util::cmp(engine, a, b) == Ordering::Equal
}

enum Pair {
    Int(i128, i128),
    Reg(usize, usize),
    Float(f64, f64),
}

fn prep_num(a: &BuiltIn, b: &BuiltIn) -> Option<Pair> {
    use BuiltIn::*;

    // | +   | int | reg | f64 |
    // | int | int | int | f64 |
    // | reg | int | reg | f64 |
    // | f64 | f64 | f64 | f64 |

    match (a, b) {
        (Int(a), Int(b)) => Some(Pair::Int(*a, *b)),
        (Int(a), Reg(b)) => Some(Pair::Int(*a, *b as i128)),
        (Int(a), Float(b)) => Some(Pair::Float(*a as f64, *b)),

        (Reg(a), Int(b)) => Some(Pair::Int(*a as i128, *b)),
        (Reg(a), Reg(b)) => Some(Pair::Reg(*a, *b)),
        (Reg(a), Float(b)) => Some(Pair::Float(*a as f64, *b)),

        (Float(a), Int(b)) => Some(Pair::Float(*a, *b as f64)),
        (Float(a), Reg(b)) => Some(Pair::Float(*a, *b as f64)),
        (Float(a), Float(b)) => Some(Pair::Float(*a, *b)),

        _ => Option::None,
    }
}

impl BuiltIn {
    pub fn type_index(&self) -> TypeIndex {
        match self {
            BuiltIn::None => BuiltInType::Void as _,
            BuiltIn::Bool(_) => BuiltInType::Bool as _,
            BuiltIn::Int(_) => BuiltInType::Int as _,
            BuiltIn::Reg(_) => BuiltInType::Reg as _,
            BuiltIn::Float(_) => BuiltInType::Float as _,
            BuiltIn::Str(_, _) => BuiltInType::Str as _,
            BuiltIn::Vec(_, _) => BuiltInType::Vec as _,
            BuiltIn::Map(_, _) => BuiltInType::Map as _,
            BuiltIn::Type(_) => BuiltInType::Type as _,
            BuiltIn::Func(_) => BuiltInType::Func as _,
            BuiltIn::Name(_) => BuiltInType::Name as _,
        }
    }

    fn as_usize(&self) -> Option<usize> {
        match self {
            BuiltIn::None => None,
            BuiltIn::Bool(_) => None,
            BuiltIn::Int(n) => usize::try_from(*n).ok(),
            BuiltIn::Reg(n) => Some(*n),
            BuiltIn::Float(_) => None,
            BuiltIn::Str(_, _) => None,
            BuiltIn::Vec(_, _) => None,
            BuiltIn::Map(_, _) => None,
            BuiltIn::Type(_) => None,
            BuiltIn::Func(_) => None,
            BuiltIn::Name(_) => None,
        }
    }
}

pub trait Param {
    fn into_value(&self, engine: &mut Engine) -> Value;
}

impl Param for &str {
    fn into_value(&self, engine: &mut Engine) -> Value {
        let mut string = engine.stores.string();
        string += self;
        engine.stores.new_string(string)
    }
}

impl<T: Param> Param for [T] {
    fn into_value(&self, engine: &mut Engine) -> Value {
        let mut vec = engine.value_vec([]);

        for item in self.iter() {
            vec.push(item.into_value(engine));
        }

        engine.stores.new_vec(vec)
    }
}

impl Param for f64 {
    fn into_value(&self, _engine: &mut Engine) -> Value {
        Value::from(BuiltIn::Float(*self))
    }
}

impl Param for f32 {
    fn into_value(&self, _engine: &mut Engine) -> Value {
        Value::from(BuiltIn::Float(*self as f64))
    }
}

pub trait RetVal: Sized {
    fn from_value(value: Value, engine: &mut Engine) -> Option<Self>;
}

impl RetVal for String {
    fn from_value(value: Value, engine: &mut Engine) -> Option<Self> {
        let BuiltIn::Str(i, _rc) = &value.built_in else {
            return None;
        };

        let mut out = engine.stores.string();
        out += engine.stores.get_str(*i).unwrap();
        engine.stores.collect(value);
        Some(out)
    }
}

impl<T: RetVal> RetVal for Vec<T> {
    fn from_value(value: Value, engine: &mut Engine) -> Option<Self> {
        let BuiltIn::Vec(vec_i, _rc) = &value.built_in else {
            return None;
        };

        let len =  engine.stores.get_vec(*vec_i).unwrap().len();

        let mut vec = Vec::with_capacity(len);

        for i in 0..len {
            let input = engine.stores.get_vec(*vec_i).unwrap();
            let value = input[i].clone();
            let thing = T::from_value(value, engine)?;
            vec.push(thing);
        }

        engine.stores.collect(value);
        Some(vec)
    }
}

impl RetVal for f64 {
    fn from_value(value: Value, _engine: &mut Engine) -> Option<Self> {
        match &value.built_in {
            BuiltIn::Int(i) if (*i as f64) as i128 == *i => Some(*i as f64),
            BuiltIn::Reg(r) if (*r as f64) as usize == *r => Some(*r as f64),
            BuiltIn::Float(f) => Some(*f),
            _ => None,
        }
    }
}

impl RetVal for f32 {
    fn from_value(value: Value, engine: &mut Engine) -> Option<Self> {
        let f = f64::from_value(value, engine)?;
        (((f as f32) as f64) == f).then_some(f as f32)
    }
}

impl RetVal for () {
    fn from_value(value: Value, engine: &mut Engine) -> Option<Self> {
        engine.stores.collect(value);
        Some(())
    }
}

macro_rules! ext_num {
    ($number:ty) => {
        impl Param for $number {
            fn into_value(&self, _engine: &mut Engine) -> Value {
                match (*self as usize) as $number == *self {
                    true => Value::from(BuiltIn::Reg(*self as usize)),
                    false => Value::from(BuiltIn::Int(*self as i128)),
                }
            }
        }

        impl RetVal for $number {
            fn from_value(value: Value, _engine: &mut Engine) -> Option<Self> {
                match &value.built_in {
                    BuiltIn::Int(i) if (*i as $number) as i128 == *i => Some(*i as $number),
                    BuiltIn::Reg(r) if (*r as $number) as usize == *r => Some(*r as $number),
                    BuiltIn::Float(f) if (*f as $number) as f64 == *f => Some(*f as $number),
                    _ => None,
                }
            }
        }
    }
}

ext_num!(u8); ext_num!(u16); ext_num!(u32); ext_num!(u64); ext_num!(u128); ext_num!(usize);
ext_num!(i8); ext_num!(i16); ext_num!(i32); ext_num!(i64); ext_num!(i128); ext_num!(isize);
