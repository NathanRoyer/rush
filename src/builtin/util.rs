use alloc::string::String;
use core::mem::replace;
use alloc::vec::Vec;
use alloc::format;
use super::*;

pub fn type_of(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let [value] = parameters.as_slice() else {
        return Err(Panic::new("bad parameters", []));
    };

    let built_in = BuiltIn::Type(value.type_index);
    engine.collect_value_vec(parameters);

    Ok(built_in.into())
}

pub fn println<const MODE: u8>(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    if let [Value { built_in: BuiltIn::Str(i, _rc), .. }] = parameters.as_slice() {
        engine.log(MODE, &engine.stores.get_str(*i).unwrap());
        engine.collect_value_vec(parameters);
        return Ok(Value::default());
    }

    let mut tmp = engine.stores.string();

    for value in parameters.iter() {
        dump(&mut tmp, &engine.stores, &engine.context, value);
    }

    engine.log(MODE, &tmp);
    engine.stores.collect_string(tmp);
    engine.collect_value_vec(parameters);

    Ok(Value::default())
}

pub fn dump_entry(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let [value] = parameters.as_slice() else {
        return Err(Panic::new("bad parameters", []));
    };

    let mut repr = engine.stores.string();
    dump(&mut repr, &engine.stores, &engine.context, value);
    engine.collect_value_vec(parameters);
    Ok(engine.stores.new_string(repr))
}

pub fn dump(dst: &mut String, stores: &Stores, context: &Context, value: &Value) {
    match &value.built_in {
        BuiltIn::None => *dst += "<none>",
        BuiltIn::Int(inner) => _ = write!(dst, "{inner}"),
        BuiltIn::Reg(inner) => _ = write!(dst, "{inner}"),
        BuiltIn::Bool(inner) => _ = write!(dst, "{inner}"),
        BuiltIn::Float(inner) => _ = write!(dst, "{inner}"),
        BuiltIn::Str(i, _rc) => *dst += stores.get_str(*i).unwrap(),
        BuiltIn::Vec(i, _rc) => {
            let vec = stores.get_vec(*i).unwrap();
            *dst += "[ ";

            for i in 0..vec.len() {
                dump(dst, stores, context, &vec[i]);

                if i + 1 != vec.len() {
                    *dst += ", ";
                }
            }

            *dst += " ]";
        },
        BuiltIn::Map(i, _rc) => {
            if value.type_index != value.built_in.type_index() {
                let type_info = &context.types[value.type_index];
                let path = &type_info.canonical_path;
                let name = path.last().expect("no struct name?");
                *dst += &context.names[*name];
                *dst += " ";
            }

            *dst += "{ ";
            let map = stores.get_map(*i).unwrap();
            let len = map.values.len();

            for i in 0..len {
                dump(dst, stores, context, &map.keys[i]);
                *dst += ": ";
                dump(dst, stores, context, &map.values[i]);

                if i + 1 != len {
                    *dst += ", ";
                }
            }

            *dst += " }";
        },
        BuiltIn::Type(i) => {
            *dst += "<";
            let path = &context.types[*i].canonical_path;
            context.stringify_path(path, dst);
            *dst += ">";
        },
        BuiltIn::Func(i) => {
            *dst += "<";
            let path = &context.functions[*i].canonical_path;
            context.stringify_path(path, dst);
            *dst += ">";
        },
        BuiltIn::Name(i) => *dst += &context.names[*i],
    }
}

pub fn ordering<const O1: i8, const O2: i8>(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let [a, b] = parameters.as_slice() else {
        return Err(Panic::new("bad parameters", []));
    };

    let o = cmp(&engine, a, b) as i8;
    engine.collect_value_vec(parameters);
    Ok(Value::from(BuiltIn::Bool(o == O1 || o == O2)))
}

pub fn map_find(engine: &Engine, map: MapIndex, index: &Value) -> Result<usize, usize> {
    let map = engine.stores.get_map(map).unwrap();
    let entry_cmp = |key: &Value| cmp(engine, &key, index);
    map.keys.binary_search_by(entry_cmp)
}

pub fn cmp(engine: &Engine, a_val: &Value, b_val: &Value) -> Ordering {
    let (a, b) = (&a_val.built_in, &b_val.built_in);
    let stores = &engine.stores;

    // is this a pair of numbers?

    if let Some(pair) = prep_num(a, b) {
        return match pair {
            Pair::Int(a, b) => i128::cmp(&a, &b),
            Pair::Reg(a, b) => usize::cmp(&a, &b),
            Pair::Float(a, b) if a == b => Ordering::Equal,
            Pair::Float(a, b) => f64::total_cmp(&a, &b),
        };
    }

    // maybe a pair of strings?

    if let (BuiltIn::Name(a), BuiltIn::Str(b, _rc2)) = (a, b) {
        let a = &engine.context.names[*a];
        let b = stores.get_str(*b).unwrap();
        return str::cmp(a, b);
    }

    if let (BuiltIn::Str(a, _rc1), BuiltIn::Name(b)) = (a, b) {
        let a = stores.get_str(*a).unwrap();
        let b = &engine.context.names[*b];
        return str::cmp(a, b);
    }

    // other values cannot be cast-compared

    let a_type = a.type_index();
    let b_type = b.type_index();
    let type_cmp = TypeIndex::cmp(&a_type, &b_type);

    let Ordering::Equal = type_cmp else {
        return type_cmp;
    };

    if let (BuiltIn::Name(a), BuiltIn::Name(b)) = (a, b) {
        let a = &engine.context.names[*a];
        let b = &engine.context.names[*b];
        return str::cmp(a, b);
    }

    if let (BuiltIn::None, BuiltIn::None) = (a, b) {
        return Ordering::Equal;
    }

    if let (BuiltIn::Type(a), BuiltIn::Type(b)) = (a, b) {
        return usize::cmp(a, b);
    }

    if let (BuiltIn::Func(a), BuiltIn::Func(b)) = (a, b) {
        return usize::cmp(a, b);
    }

    if let (BuiltIn::Bool(a), BuiltIn::Bool(b)) = (a, b) {
        return bool::cmp(a, b);
    }

    if let (BuiltIn::Str(a, _rc1), BuiltIn::Str(b, _rc2)) = (a, b) {
        let a = stores.get_str(*a).unwrap();
        let b = stores.get_str(*b).unwrap();
        return str::cmp(a, b);
    }

    if let (BuiltIn::Vec(a, _rc1), BuiltIn::Vec(b, _rc2)) = (a, b) {
        let a = stores.get_vec(*a).unwrap();
        let b = stores.get_vec(*b).unwrap();
        let mut i = 0;

        return loop {
            match (a.get(i), b.get(i)) {
                (Some(a), Some(b)) => match cmp(engine, a, b) {
                    Ordering::Equal => i += 1,
                    other => break other,
                },
                (Some(_), None) => break Ordering::Greater,
                (None, Some(_)) => break Ordering::Less,
                (None, None) => break Ordering::Equal,
            }
        };
    }

    let (BuiltIn::Map(a, _rc1), BuiltIn::Map(b, _rc2)) = (a, b) else {
        engine.log(1, &format!("internal cmp error: {:?} & {:?}", a, b));
        return Ordering::Equal;
    };

    let type_order = TypeIndex::cmp(&a_val.type_index, &b_val.type_index);

    if type_order != Ordering::Equal {
        return type_order;
    }

    let a = &stores.get_map(*a).unwrap();
    let b = &stores.get_map(*b).unwrap();
    let len_order = usize::cmp(&a.values.len(), &b.values.len());

    if len_order != Ordering::Equal {
        return len_order;
    }

    for i in 0..a.values.len() {
        let (key_a, key_b) = (&a.keys[i], &b.keys[i]);
        let (val_a, val_b) = (&a.values[i], &b.values[i]);

        if cmp(engine, &key_a, &key_b) != Ordering::Equal {
            return len_order;
        }

        if cmp(engine, &val_a, &val_b) != Ordering::Equal {
            return len_order;
        }
    }

    Ordering::Equal
}

fn first_class_map(this: &Value) -> bool {
    this.type_index == (BuiltInType::Map as TypeIndex)
}

pub fn get(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    if parameters.len() == 3 {
        return substring(engine, parameters);
    }

    let [this, index] = parameters.as_slice() else {
        return Err(Panic::new("bad parameters", []));
    };

    if let BuiltIn::Vec(i, _rc) = &this.built_in {
        let vec = engine.stores.get_vec(*i).unwrap();

        let Some(j) = index.built_in.as_usize() else {
            return Err(Panic::new("invalid vector index", []));
        };

        return Ok(vec.get(j).cloned().unwrap_or_default());
    }

    let BuiltIn::Map(i, _rc) = &this.built_in else {
        return Err(Panic::new("unsupported value", []));
    };

    let index_i = map_find(engine, *i, index);
    let map = engine.stores.get_map(*i).unwrap();

    let result = match index_i {
        Ok(i) => Ok(map.values[i].clone()),
        Err(_) if first_class_map(&this) => Ok(Value::default()),
        Err(_) => Err(Panic::new("get: no such field", [index.clone()])),
    };

    engine.collect_value_vec(parameters);
    result
}

pub fn set(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let Some([this, index, mut new_value]) = engine.unpack(parameters) else {
        return Err(Panic::new("bad parameters", []));
    };

    // should we collect `this`?

    if let BuiltIn::Vec(i, _rc) = &this.built_in {
        let vec = engine.stores.get_vec_mut(*i).unwrap();

        let Some(j) = index.built_in.as_usize() else {
            engine.stores.collect(index);
            return Err(Panic::new("invalid vector index", []));
        };

        let Some(slot) = vec.get_mut(j) else {
            return Err(Panic::new("no slot at index", []));
        };

        return Ok(replace(slot, new_value));
    }

    let BuiltIn::Map(map_i, _rc) = &this.built_in else {
        return Err(Panic::new("unsupported value", []));
    };

    if this.built_in.type_index() != this.type_index {
        let ctx = &engine.context.clone();
        let field_map = &ctx.types[this.type_index].fields;

        let entry_cmp = |(name, _spec): &_| {
            let found = BuiltIn::Name(*name);
            cmp(engine, &found.into(), &index)
        };

        let Ok(field_index) = field_map.binary_search_by(entry_cmp) else {
            return Err(Panic::new("not a field of this struct", []));
        };

        let (_name, spec) = &field_map[field_index];
        let panic_msg = "value did not pass field type check";
        new_value = engine.type_check(new_value, spec, panic_msg)?;
    }

    let entry_i = map_find(engine, *map_i, &index);
    let map = engine.stores.get_map_mut(*map_i).unwrap();

    match entry_i {
        Ok(entry_i) => {
            let slot = &mut map.values[entry_i];
            let result = Ok(replace(slot, new_value));
            engine.stores.collect(index);
            result
        },
        Err(entry_i) if first_class_map(&this) => {
            map.keys.insert(entry_i, index);
            map.values.insert(entry_i, new_value);
            Ok(Value::default())
        },
        Err(_) => {
            engine.stores.collect(new_value);
            Err(Panic::new("set: no such field", [index]))
        },
    }
}

pub fn push(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let Some([this, new_value]) = engine.unpack(parameters) else {
        return Err(Panic::new("bad parameters", []));
    };

    let BuiltIn::Vec(i, _rc) = &this.built_in else {
        return Err(Panic::new("unsupported value", []));
    };

    let vec = engine.stores.get_vec_mut(*i).unwrap();
    let prev_len = vec.len();
    vec.push(new_value);

    engine.stores.collect(this);
    Ok(Value::from(BuiltIn::Reg(prev_len)))
}

pub fn len(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let [this] = parameters.as_slice() else {
        return Err(Panic::new("bad parameters", []));
    };

    let s = &engine.stores;

    let result = match &this.built_in {
        BuiltIn::Vec(i, _rc) => s.get_vec(*i).unwrap().len(),
        BuiltIn::Str(i, _rc) => s.get_str(*i).unwrap().len(),
        _ => return Err(Panic::new("unsupported value", [])),
    };

    engine.collect_value_vec(parameters);
    Ok(Value::from(BuiltIn::Reg(result)))
}

pub fn has(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let [this, index] = parameters.as_slice() else {
        return Err(Panic::new("bad parameters", []));
    };

    let s = &engine.stores;

    let result = match &this.built_in {
        BuiltIn::Vec(i, _rc) => {
            let Some(j) = index.built_in.as_usize() else {
                return Ok(Value::from(BuiltIn::Bool(false)));
            };

            j < s.get_vec(*i).unwrap().len()
        },
        BuiltIn::Map(i, _rc) => map_find(engine, *i, index).is_ok(),
        _ => return Err(Panic::new("unsupported value", [])),
    };

    engine.collect_value_vec(parameters);
    Ok(Value::from(BuiltIn::Bool(result)))
}

pub fn nth<const KEY: bool>(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let [this, index] = parameters.as_slice() else {
        return Err(Panic::new("bad parameters", []));
    };

    let Some(j) = index.built_in.as_usize() else {
        return Err(Panic::new("unsupported value", []));
    };

    let result = {
        let BuiltIn::Map(i, _rc) = &this.built_in else {
            return Err(Panic::new("unsupported value", []));
        };

        let map = engine.stores.get_map(*i).unwrap();

        let value_vec = match KEY {
            true => &map.keys,
            false => &map.values,
        };

        value_vec.get(j).cloned().unwrap_or_default()
    };

    engine.collect_value_vec(parameters);
    Ok(result)
}

pub const T_F64: usize = 0;
pub const T_REG: usize = 1;
pub const T_INT: usize = 2;

pub fn num_from<const T: usize>(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let [value] = parameters.as_slice() else {
        return Err(Panic::new("bad parameters", []));
    };

    let built_in = match () {
        () if T == T_F64 => match &value.built_in {
            BuiltIn::Reg(reg) => BuiltIn::Float(*reg as f64),
            BuiltIn::Int(int) => BuiltIn::Float(*int as f64),
            BuiltIn::Float(f) => BuiltIn::Float(*f),
            _ => BuiltIn::None,
        },
        () if T == T_INT => match &value.built_in {
            BuiltIn::Reg(reg) => BuiltIn::Int(*reg as i128),
            BuiltIn::Float(f) => {
                let trial = *f as i128;
                (trial as f64 == *f)
                    .then_some(BuiltIn::Int(trial))
                    .unwrap_or_default()
            },
            BuiltIn::Int(int) => BuiltIn::Int(*int),
            _ => BuiltIn::None,
        },
        () if T == T_REG => match &value.built_in {
            BuiltIn::Int(int) => {
                let trial = *int as usize;
                (trial as i128 == *int)
                    .then_some(BuiltIn::Reg(trial))
                    .unwrap_or_default()
            },
            BuiltIn::Float(f) => {
                let trial = *f as usize;
                (trial as f64 == *f)
                    .then_some(BuiltIn::Reg(trial))
                    .unwrap_or_default()
            },
            BuiltIn::Reg(reg) => BuiltIn::Reg(*reg),
            _ => BuiltIn::None,
        },
        _ => BuiltIn::None,
    };

    engine.collect_value_vec(parameters);
    Ok(Value::from(built_in))
}

pub const BOOL_AND: usize = 0;
pub const BOOL_XOR: usize = 1;
pub const BOOL_OR: usize = 2;

pub fn bool_op<const OP: usize>(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let Some([a, b]) = engine.unpack(parameters) else {
        return Err(Panic::new("bad parameters", []));
    };

    let (BuiltIn::Bool(a), BuiltIn::Bool(b)) = (a.built_in, b.built_in) else {
        return Err(Panic::new("bad parameters", []));
    };

    let result = match OP {
        BOOL_AND => a & b,
        BOOL_XOR => a ^ b,
        BOOL_OR => a | b,
        _ => unreachable!(),
    };

    Ok(Value::from(BuiltIn::Bool(result)))
}

pub fn find(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let [this, other] = parameters.as_slice() else {
        return Err(Panic::new("bad parameters", []));
    };

    let s = &engine.stores;

    let result = match (&this.built_in, &other.built_in) {
        (BuiltIn::Vec(i, _rc), _) => {
            let vec = s.get_vec(*i).unwrap();
            vec.iter().position(|value| cmp(engine, value, other) == Ordering::Equal)
        },
        (BuiltIn::Str(a, _rc1), BuiltIn::Str(b, _rc2)) => {
            let a = s.get_str(*a).unwrap();
            let b = s.get_str(*b).unwrap();
            a.find(&b)
        },
        _ => return Err(Panic::new("unsupported value", [])),
    };

    let built_in = match result {
        Some(reg) => BuiltIn::Reg(reg),
        None => BuiltIn::None,
    };

    engine.collect_value_vec(parameters);
    Ok(Value::from(built_in))
}

pub fn substring(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let [this, start, stop] = parameters.as_slice() else {
        return Err(Panic::new("bad parameters", []));
    };

    let BuiltIn::Str(this, _rc) = &this.built_in else {
        return Err(Panic::new("unsupported parameters", []));
    };

    let string = engine.stores.get_str(*this).unwrap();

    let Some(start) = start.built_in.as_usize() else {
        return Err(Panic::new("unsupported start value", []));
    };

    let Some(stop) = stop.built_in.as_usize() else {
        return Err(Panic::new("unsupported stop value", []));
    };

    let Some(excerpt) = string.get(start..stop) else {
        return Ok(Value::from(BuiltIn::None));
    };

    Ok(engine.stores.new_string(excerpt.into()))
}

pub fn str_remove(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let [this, start, stop] = parameters.as_slice() else {
        return Err(Panic::new("bad parameters", []));
    };

    let BuiltIn::Str(this, _rc) = &this.built_in else {
        return Err(Panic::new("unsupported parameters", []));
    };

    let string = engine.stores.get_str_mut(*this).unwrap();

    let Some(start) = start.built_in.as_usize() else {
        return Err(Panic::new("unsupported start value", []));
    };

    let Some(stop) = stop.built_in.as_usize() else {
        return Err(Panic::new("unsupported stop value", []));
    };

    if string.get(start..stop).is_some() {
        string.drain(start..stop);
    };

    engine.collect_value_vec(parameters);
    Ok(Value::default())
}
