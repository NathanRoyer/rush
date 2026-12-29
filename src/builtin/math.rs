use alloc::string::ToString;
use alloc::vec::Vec;
use super::*;

pub fn add(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    use BuiltIn::*;

    let [a, b] = parameters.as_slice() else {
        return Err(Panic::new("bad parameters", []));
    };

    if let Some(pair) = prep_num(&a.built_in, &b.built_in) {
        let result = match pair {
            Pair::Int(a, b) => a.checked_add(b).map(BuiltIn::Int),
            Pair::Reg(a, b) => a.checked_add(b).map(BuiltIn::Reg),
            Pair::Float(a, b) => Some(BuiltIn::Float(a + b)),
        };

        return Ok(Value::from(result.unwrap_or_default()));
    }

    let ret = match (&a.built_in, &b.built_in) {
        (Str(a, _rc1), Str(b, _rc2)) => {
            let get = |i| engine.stores.get_str(i).unwrap();
            let string = get(*a).to_string() + get(*b);
            Ok(engine.stores.new_string(string))
        },
        (Vec(a, _rc1), Vec(b, _rc2)) => {
            let get = |i| engine.stores.get_vec(i).unwrap();
            let mut vec = get(*a).to_vec();
            vec.extend_from_slice(get(*b));
            Ok(engine.stores.new_vec(vec))
        },
        _other => Err(Panic::new("unsupported values", [])),
    };

    engine.collect_value_vec(parameters);
    ret
}

pub fn subtract(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let Some([a, b]) = engine.unpack(parameters) else {
        return Err(Panic::new("bad parameters", []));
    };

    let Some(pair) = prep_num(&a.built_in, &b.built_in) else {
        return Err(Panic::new("unsupported values", []));
    };

    let result = match pair {
        Pair::Int(a, b) => a.checked_sub(b).map(BuiltIn::Int),
        Pair::Reg(a, b) => a.checked_sub(b).map(BuiltIn::Reg),
        Pair::Float(a, b) => Some(BuiltIn::Float(a - b)),
    };

    Ok(Value::from(result.unwrap_or_default()))
}

pub fn multiply(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let Some([a, b]) = engine.unpack(parameters) else {
        return Err(Panic::new("bad parameters", []));
    };

    let Some(pair) = prep_num(&a.built_in, &b.built_in) else {
        return Err(Panic::new("unsupported values", []));
    };

    let result = match pair {
        Pair::Int(a, b) => a.checked_mul(b).map(BuiltIn::Int),
        Pair::Reg(a, b) => a.checked_mul(b).map(BuiltIn::Reg),
        Pair::Float(a, b) => Some(BuiltIn::Float(a * b)),
    };

    Ok(Value::from(result.unwrap_or_default()))
}

pub fn divide(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let Some([a, b]) = engine.unpack(parameters) else {
        return Err(Panic::new("bad parameters", []));
    };

    let Some(pair) = prep_num(&a.built_in, &b.built_in) else {
        return Err(Panic::new("unsupported values", []));
    };

    let result = match pair {
        Pair::Int(a, b) => a.checked_div(b).map(BuiltIn::Int),
        Pair::Reg(a, b) => a.checked_div(b).map(BuiltIn::Reg),
        Pair::Float(a, b) => Some(BuiltIn::Float(a / b)),
    };

    Ok(Value::from(result.unwrap_or_default()))
}

pub fn clamp(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let Some([this, min, max]) = engine.unpack(parameters) else {
        return Err(Panic::new("bad parameters", []));
    };

    let Some(pair) = prep_num(&this.built_in, &max.built_in) else {
        return Err(Panic::new("unsupported values", []));
    };

    let result = match pair {
        Pair::Int(this, max) => BuiltIn::Int(i128::min(this, max)),
        Pair::Reg(this, max) => BuiltIn::Reg(usize::min(this, max)),
        Pair::Float(this, max) => BuiltIn::Float(f64::min(this, max)),
    };

    let Some(pair) = prep_num(&result, &min.built_in) else {
        return Err(Panic::new("unsupported values", []));
    };

    let result = match pair {
        Pair::Int(this, min) => BuiltIn::Int(i128::max(this, min)),
        Pair::Reg(this, min) => BuiltIn::Reg(usize::max(this, min)),
        Pair::Float(this, min) => BuiltIn::Float(f64::max(this, min)),
    };

    Ok(Value::from(result))
}

pub fn abs(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let Some([this]) = engine.unpack(parameters) else {
        return Err(Panic::new("bad parameters", []));
    };

    let result = match &this.built_in {
        BuiltIn::Float(num) => BuiltIn::Float(num.abs()),
        BuiltIn::Int(num) => BuiltIn::Int(num.abs()),
        BuiltIn::Reg(num) => BuiltIn::Reg(*num),
        _other => return Err(Panic::new("unsupported values", [])),
    };

    Ok(Value::from(result))
}

pub const OP_ROUND: usize = 0;
pub const OP_FLOOR: usize = 1;
pub const OP_CEIL: usize = 2;
pub const OP_FRACT: usize = 3;

pub fn f64_op<const OP: usize>(engine: &mut Engine, parameters: Vec<Value>) -> FuncRes {
    let Some([this]) = engine.unpack(parameters) else {
        return Err(Panic::new("bad parameters", []));
    };

    let BuiltIn::Float(this) = &this.built_in else {
        return Err(Panic::new("unsupported values", []));
    };

    let float = match () {
        () if OP == OP_ROUND => float::f64_round(*this),
        () if OP == OP_FLOOR => float::f64_floor(*this),
        () if OP == OP_CEIL => float::f64_ceil(*this),
        () if OP == OP_FRACT => {
            let built_in = BuiltIn::Float(float::f64_fract(*this));
            return Ok(Value::from(built_in));
        },
        _ => unreachable!(),
    };

    let reg = float as usize;
    let int = float as i128;

    let result = if (reg as f64) == float {
        BuiltIn::Reg(reg)
    } else if (int as f64) == float {
        BuiltIn::Int(int)
    } else {
        BuiltIn::Float(float)
    };

    Ok(Value::from(result))
}

mod float {
    const SIG_BITS: u64 = 52;
    const SIG_MASK: u64 = (1 << SIG_BITS) - 1;
    const EXP_BITS: u64 = 64 - SIG_BITS - 1;
    const EXP_SAT: u32 = (1 << EXP_BITS) - 1;
    const EXP_BIAS: u32 = EXP_SAT >> 1;
    const SIGN_MASK: u64 = 1 << (64 - 1);

    // adapted from libm
    fn f64_trunc(n: f64) -> f64 {
        let bits = n.to_bits();

        let raw_exponent = (n.to_bits() >> SIG_BITS) as u32 & EXP_SAT;
        let exp_unbiased = (raw_exponent as i32) - (EXP_BIAS as i32);

        // The represented value has no fractional part, so no truncation is needed
        if exp_unbiased >= (SIG_BITS as i32) {
            return n;
        }

        let mask = match exp_unbiased < 0 {
            // If the exponent is negative, the result will be zero so we mask out everything except the sign.
            true => SIGN_MASK,
            // Otherwise, we mask out the last `e` bits of the significand.
            false => !(SIG_MASK >> (exp_unbiased.unsigned_abs() as u64)),
        };

        // If the to-be-masked-out portion is already zero, we have an exact result
        if (bits & !mask) == 0u64 {
            return n;
        }

        // Otherwise the result is inexact and we will truncate.
        f64::from_bits(bits & mask)
    }

    fn f64_zero_nan(n: f64) -> bool {
        n == 0.0 || n.is_nan()
    }

    pub fn f64_fract(n: f64) -> f64 {
        n - f64_trunc(n)
    }

    pub fn f64_floor(n: f64) -> f64 {
        match f64_fract(n) {
            f if f64_zero_nan(f) => n,
            f if n < 0.0 => n - f - 1.0,
            f => n - f,
        }
    }

    pub fn f64_ceil(n: f64) -> f64 {
        match f64_fract(n) {
            f if f64_zero_nan(f) => n,
            f if n > 0.0 => n - f + 1.0,
            f => n - f,
        }
    }

    pub fn f64_round(n: f64) -> f64 {
        match f64_fract(n) {
            f if f64_zero_nan(f) => n,
            f if n > 0.0 => match f < 0.5 {
                true => n - f,
                false => n - f + 1.0,
            },
            f => match -f < 0.5 {
                true => n - f,
                false => n - f - 1.0,
            },
        }
    }

    #[test]
    fn sanity_check_f64() {
        assert_eq!(f64_trunc(1.1f64), 1.0);
        assert_eq!(f64_trunc(2.9f64), 2.0);
        assert_eq!(f64_fract(1.25f64), 0.25);
        assert_eq!(f64_fract(2.75f64), 0.75);
    }
}
