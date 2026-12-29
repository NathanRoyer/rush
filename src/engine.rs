use super::builtin::{BuiltIn, Param, RetVal, Stores, equal_test, map_find};
use super::tokenizer::CodeStr;
use alloc::string::String;
use alloc::boxed::Box;
use alloc::sync::Arc;
use alloc::vec::Vec;
use core::mem::take;

use super::{
    TypeIndex, FuncIndex, NameIndex, ConstIndex, TypeFilter, Context,
    FuncData, Value, FuncRes, Panic, Logger, FilterCandidate,
};

pub type MatchArm = (Vec<Expression>, Expression);
pub type Block = Vec<Statement>;
pub type LocalIndex = usize;

#[allow(dead_code)]
#[derive(Clone, Debug, Default)]
pub enum Expression {
    Assignment(Box<Expression>, Box<Expression>, Option<NameIndex>),
    Method(Box<Expression>, NameIndex, Vec<Expression>),
    If(Vec<(Expression, Block)>, Option<Block>),
    ConstStr(CodeStr<LocalIndex, NameIndex>),
    FnCall(Box<Expression>, Vec<Expression>),
    Index(Box<Expression>, Box<Expression>),
    Match(Box<Expression>, Vec<MatchArm>),
    Field(Box<Expression>, NameIndex),
    Struct(TypeIndex, Vec<Expression>),
    Map(Vec<(NameIndex, Expression)>),
    Array(Vec<Expression>),
    Const(ConstIndex),
    Local(LocalIndex),
    Type(TypeIndex),
    Func(FuncIndex),
    Block(Block),
    Loop(Block),
    Integer(i128),
    Float(f64),
    Bool(bool),
    #[default]
    None,
}

#[derive(Clone, Debug)]
pub enum StatementData {
    LocalPush(TypeFilter, Option<Expression>),
    Return(Option<Expression>),
    Break(Option<Expression>),
    While(Expression, Block),
    For(Expression, Block),
    Final(Expression),
    Eval(Expression),
    Continue,
}

#[derive(Clone, Debug)]
pub struct Statement {
    pub data: StatementData,
    pub line: usize,
}

/// Executor for functions from a [`Context`]
pub struct Engine {
    pub call_stack: Vec<FuncIndex>,
    pub context: Arc<Context>,
    pub stores: Stores,
    frames: Vec<usize>,
    locals: Vec<(Value, TypeFilter)>,
    logger: Logger,
    line: usize,
}

pub enum BlockExit {
    Return(Value),
    Panic(Panic),
    Break(Value),
    Continue,
}

impl Panic {
    fn as_exit<T>(self) -> Result<T, BlockExit> {
        Err(BlockExit::Panic(self))
    }
}

impl From<Panic> for BlockExit {
    fn from(res: Panic) -> Self {
        BlockExit::Panic(res)
    }
}

impl Clone for Engine {
    fn clone(&self) -> Self {
        Self {
            context: self.context.clone(),
            stores: Stores::default(),
            call_stack: Vec::new(),
            locals: Vec::new(),
            frames: Vec::new(),
            logger: self.logger,
            line: 0,
        }
    }
}

impl Engine {
    pub fn new(mut context: Context, logger: Logger) -> Self {
        context.tag_trait_fellows();

        Self {
            context: Arc::new(context),
            stores: Stores::default(),
            call_stack: Vec::new(),
            locals: Vec::new(),
            frames: Vec::new(),
            logger,
            line: 0,
        }
    }

    pub fn set_logger(&mut self, logger: Logger) {
        self.logger = logger;
    }

    pub fn into_context(self) -> Option<Context> {
        let mut context = Arc::into_inner(self.context);

        if let Some(context) = context.as_mut() {
            context.trait_cleanup();
        }

        context
    }

    pub fn value_vec<I: IntoIterator<Item = Value>>(&mut self, src: I) -> Vec<Value> {
        self.stores.value_vec(src)
    }

    pub fn collect_value_vec(&mut self, vec: Vec<Value>) {
        self.stores.collect_value_vec(vec)
    }

    pub fn unpack<const N: usize>(&mut self, vec: Vec<Value>) -> Option<[Value; N]> {
        self.stores.unpack(vec)
    }

    pub fn collect_forgotten(&mut self) -> String {
        self.stores.collect_forgotten(&self.context)
    }

    pub fn log(&self, level: u8, message: &str) {
        let mut iter = self.call_stack.iter().rev();
        let mut name_index = None;
        let _print = iter.next();

        if let Some(i) = iter.next() {
            let func = &self.context.functions[*i];
            name_index = func.canonical_path.last().copied();
        }

        if let Some(index) = name_index {
            let fname = &self.context.names[index];
            (self.logger)(fname, self.line, level, message);
        } else {
            (self.logger)("???", self.line, level, message);
        }
    }

    pub fn call_nice<R: RetVal>(&mut self, i: FuncIndex, parameters: &[&dyn Param]) -> Result<R, String> {
        let mut p_vec = self.value_vec([]);
        p_vec.extend(parameters.iter().map(|p| p.into_value(self)));
        let value = self.call(i, p_vec).map_err(|p| p.dump(self))?;
        match R::from_value(value, self) {
            None => Err(String::from("failed to convert result to nice type")),
            Some(ret) => Ok(ret),
        }
    }

    pub fn call(&mut self, i: FuncIndex, mut parameters: Vec<Value>) -> FuncRes {
        let ctx = self.context.clone();
        let mut func = &ctx.functions[i];
        let line_bck = self.line;
        self.call_stack.push(i);

        while let FuncData::Redirect(i) = &func.data {
            func = &ctx.functions[*i];
        }

        let ret = match &func.data {
            FuncData::Redirect(_) => unreachable!(/* handled earlier */),
            FuncData::Rush(body) => {
                self.frames.push(self.locals.len());
                let mut param_iter = parameters.drain(..);

                let msg = "value did not pass parameter type check";

                for (_name, spec) in &func.parameters {
                    let value = param_iter.next();
                    let value = value.unwrap_or_default();
                    let value = self.type_check(value, &spec, msg)?;
                    self.locals.push((value, spec.clone()));
                }

                let _extra = param_iter.count();
                let panic = |msg| Err(Panic::new(msg, []));

                self.collect_value_vec(parameters);

                let ret = match self.run_block(body) {
                    Ok(ret) => Ok(ret),
                    Err(BlockExit::Return(ret)) => Ok(ret),
                    Err(BlockExit::Panic(panic)) => Err(panic),
                    Err(BlockExit::Break(_)) => panic("unexpected 'break'"),
                    Err(BlockExit::Continue) => panic("unexpected 'continue'"),
                };

                let frame_offset = self.frames.pop().unwrap();
                let param_iter = self.locals.drain(frame_offset..);

                // collect parameters
                for (value, _spec) in param_iter {
                    self.stores.collect(value);
                }

                ret
            },
            FuncData::BuiltIn(cb) => cb(self, parameters),
        };

        let msg = "value did not pass return type check";

        let mut ret = match ret {
            Ok(value) => self.type_check(value, &func.return_type, msg),
            Err(x) => Err(x),
        };

        if let Err(panic) = &mut ret {
            let path = &func.canonical_path;
            let mut path_str = self.stores.string();
            self.context.stringify_path(path, &mut path_str);
            panic.add_to_call_stack(path_str, self.line);
        }

        self.line = line_bck;
        self.call_stack.pop();
        ret
    }

    fn run_block(&mut self, block: &Block) -> Result<Value, BlockExit> {
        let local_offset = self.locals.len();
        let mut iter = block.iter();

        let ret = 'outer: loop {
            let Some(statement) = iter.next() else {
                break Ok(Value::from(BuiltIn::None));
            };

            self.line = statement.line;

            match &statement.data {
                StatementData::LocalPush(spec, maybe_expr) => {
                    let value = match maybe_expr {
                        Some(expr) => self.eval(expr)?,
                        None => Value::default(),
                    };

                    let msg = "value did not pass let binding type check";
                    let value = self.type_check(value, &spec, msg)?;
                    self.locals.push((value, spec.clone()));
                },
                StatementData::For(iter, body) => {
                    let iter_val = self.eval(iter)?;

                    // todo: check if iter method exists

                    loop {
                        let this = iter_val.clone();
                        let method = self.context.names.next;
                        let item = self.method(this, method, [])?;

                        if let BuiltIn::None = item.built_in {
                            break;
                        }

                        self.locals.push((item, Arc::default()));
                        let exit = self.run_block(body);
                        let (item, _spec) = self.locals.pop().unwrap();
                        self.stores.collect(item);

                        match exit {
                            Ok(value) => self.stores.collect(value),
                            Err(BlockExit::Continue) => (),
                            Err(BlockExit::Break(value)) => {
                                self.stores.collect(value);
                                break;
                            },
                            Err(ret) => {
                                self.stores.collect(iter_val);
                                break 'outer Err(ret)
                            },
                        }
                    }

                    self.stores.collect(iter_val);
                },
                StatementData::While(cond_expr, body) => loop {
                    let condition = self.eval(cond_expr)?;

                    let BuiltIn::Bool(cond_bool) = &condition.built_in else {
                        let msg = "non-boolean condition value";
                        return Panic::new(msg, []).as_exit();
                    };

                    let cond_bool = *cond_bool;
                    self.stores.collect(condition);

                    if !cond_bool {
                        break;
                    };

                    match self.run_block(body) {
                        Ok(value) => self.stores.collect(value),
                        Err(BlockExit::Break(value)) => {
                            self.stores.collect(value);
                            break
                        },
                        Err(BlockExit::Continue) => continue,
                        Err(ret) => break 'outer Err(ret),
                    }
                },
                StatementData::Eval(expr) => {
                    let dropped = self.eval(expr)?;
                    self.stores.collect(dropped);
                },
                StatementData::Final(expr) => break self.eval(expr),
                StatementData::Return(maybe_expr) => {
                    let value = match maybe_expr {
                        Some(expr) => self.eval(expr)?,
                        None => Value::default(),
                    };

                    break Err(BlockExit::Return(value));
                },
                StatementData::Break(maybe_expr) => {
                    let value = match maybe_expr {
                        Some(expr) => self.eval(expr)?,
                        None => Value::default(),
                    };

                    break Err(BlockExit::Break(value));
                },
                StatementData::Continue => break Err(BlockExit::Continue),
            }
        };

        let block_vars = self.locals.drain(local_offset..);

        for (dropped, _spec) in block_vars {
            self.stores.collect(dropped);
        }

        ret
    }

    fn eval(&mut self, expr: &Expression) -> Result<Value, BlockExit> {
        let value = match expr {
            Expression::Assignment(dst, src, operation) => {
                self.assign(dst, src, *operation)?;
                Value::from(BuiltIn::None)
            },
            Expression::Match(subject, arms) => {
                let subject = self.eval(subject)?;
                let mut ret = None;

                for (candidates, expr) in arms {
                    let mut has_match = false;

                    for expr in candidates {
                        let value = self.eval(expr)?;

                        if equal_test(self, &subject, &value) {
                            has_match = true;
                            break;
                        }
                    }

                    if has_match | candidates.is_empty() {
                        ret = Some(self.eval(expr)?);
                        break;
                    }
                }

                let Some(ret) = ret else {
                    return Panic::new("no match found", []).as_exit();
                };

                ret
            },
            Expression::Method(subject, name, parameters) => {
                let this = self.eval(subject)?;
                let mut out_param = self.value_vec([]);

                for expr in parameters {
                    out_param.push(self.eval(expr)?);
                }

                self.method_vec(this, *name, out_param)?
            },
            Expression::FnCall(expr, parameters) => {
                let func = self.eval(expr)?;
                let mut out_param = self.value_vec([]);

                let BuiltIn::Func(func_i) = func.built_in else {
                    return Panic::new("not a function", []).as_exit();
                };

                for expr in parameters {
                    out_param.push(self.eval(expr)?);
                }

                self.call(func_i, out_param)?
            },
            Expression::Index(subject, index) => {
                let this = self.eval(subject)?;
                let index = self.eval(index)?;
                self.method(this, self.context.names.get, [index])?
            },
            Expression::Field(subject, name) => {
                let this = self.eval(subject)?;
                let index = Value::from(BuiltIn::Name(*name));
                self.method(this, self.context.names.get, [index])?
            },
            Expression::If(checks, fallback) => {
                let mut ret = None;

                for (condition, then) in checks {
                    let cond_value = self.eval(condition)?.built_in;

                    let BuiltIn::Bool(condition) = cond_value else {
                        let msg = "non-boolean condition value";
                        return Panic::new(msg, []).as_exit();
                    };

                    if condition {
                        ret = Some(self.run_block(then)?);
                        break;
                    }
                }

                match ret {
                    Some(value) => value,
                    None => match fallback {
                        Some(block) => self.run_block(block)?,
                        None => Value::default(),
                    },
                }
            },
            Expression::Array(items) => {
                let mut out = self.value_vec([]);

                for expr in items {
                    out.push(self.eval(expr)?);
                }

                self.stores.new_vec(out)
            },
            Expression::Struct(type_index, fields) => {
                let ctx = self.context.clone();
                let handle = &ctx.types[*type_index];

                let mut keys = self.value_vec([]);
                let mut values = self.value_vec([]);

                assert_eq!(fields.len(), handle.fields.len());
                let mut expr_iter = fields.iter();

                for (name, spec) in &handle.fields {
                    let expr = expr_iter.next().unwrap();
                    let value = self.eval(expr)?;

                    let msg = "value did not pass field type check";
                    let value = self.type_check(value, &spec, msg)?;

                    keys.push(Value::from(BuiltIn::Name(*name)));
                    values.push(value);
                }

                let mut value = self.stores.new_map(keys, values);
                value.type_index = *type_index;
                value
            },
            Expression::Map(fields) => {
                let mut keys = self.value_vec([]);
                let mut values = self.value_vec([]);

                for (name, expr) in fields {
                    keys.push(Value::from(BuiltIn::Name(*name)));
                    values.push(self.eval(expr)?);
                }

                self.stores.new_map(keys, values)
            },
            Expression::ConstStr(data) => {
                let mut string = self.stores.string();
                string.reserve(data.lit_end.len());

                for part in &data.dyn_parts {
                    string += &part.prefix;

                    let frame_offset = self.frames.last().unwrap_or(&0);
                    let index = *frame_offset + part.local;
                    let (subject, _spec) = &self.locals[index];
                    let mut subject = subject.clone();

                    for field in &part.fields {
                        let p = [BuiltIn::Name(*field).into()];
                        subject = self.method(subject, self.context.names.get, p)?;
                    }

                    let tmp = self.method(subject, self.context.names.dump, [])?;

                    let BuiltIn::Str(i, _rc) = &tmp.built_in else {
                        let msg = "dump method returned non-string";
                        return Panic::new(msg, []).as_exit();
                    };

                    string += self.stores.get_str(*i).unwrap();
                    self.stores.collect(tmp);
                }

                string += &data.lit_end;
                self.stores.new_string(string)
            },
            Expression::Local(i) => {
                let frame_offset = self.frames.last().unwrap_or(&0);
                let (value, _spec) = &self.locals[*frame_offset + *i];
                value.clone()
            },
            Expression::Const(i) => {
                let ctx = self.context.clone();
                self.eval(&ctx.constants[*i])?
            },
            Expression::Type(index) => BuiltIn::Type(*index).into(),
            Expression::Func(index) => BuiltIn::Func(*index).into(),
            Expression::Block(body) => self.run_block(body)?,
            Expression::Loop(body) => loop {
                match self.run_block(body) {
                    Ok(_value) => (),
                    Err(BlockExit::Break(value)) => break value,
                    Err(BlockExit::Continue) => (),
                    Err(ret) => return Err(ret),
                }
            },
            Expression::Integer(int) => BuiltIn::Int(*int).into(),
            Expression::Float(float) => BuiltIn::Float(*float).into(),
            Expression::Bool(inner) => BuiltIn::Bool(*inner).into(),
            Expression::None => BuiltIn::None.into(),
        };

        Ok(value)
    }

    fn assign(&mut self, dst: &Expression, src: &Expression, operation: Option<NameIndex>) -> Result<(), BlockExit> {
        let mut new_value = self.eval(src)?;

        if let Expression::Local(i) = dst {
            let frame_offset = self.frames.last().unwrap_or(&0);
            let index = *frame_offset + *i;

            let (old_value, spec) = take(&mut self.locals[index]);

            if let Some(operation) = operation {
                new_value = self.method(old_value, operation, [new_value])?;
            } else {
                self.stores.collect(old_value);
            }

            let panic_msg = "value did not pass variable type check";
            let new_value = self.type_check(new_value, &spec, panic_msg)?;

            self.locals[index] = (new_value, spec);
            return Ok(());
        }

        let (subject, index) = match dst {
            Expression::Field(subject, name) => (subject, Value::from(BuiltIn::Name(*name))),
            Expression::Index(subject, index) => (subject, self.eval(index)?),
            _other => {
                let msg = "cannot assign to this";
                return Panic::new(msg, []).as_exit();
            },
        };

        let this = self.eval(subject)?;

        if let Some(operation) = operation {
            let old_value = self.method(this.clone(), self.context.names.get, [index.clone()])?;
            new_value = self.method(old_value, operation, [new_value])?;
        }

        // the set method is supposed to check the value type for struct fields
        let old_value = self.method(this, self.context.names.set, [index, new_value])?;
        self.stores.collect(old_value);

        Ok(())
    }

    fn method<I: IntoIterator<Item = Value>>(&mut self, this: Value, name: NameIndex, src: I) -> FuncRes {
        let parameters = self.value_vec(src);
        self.method_vec(this, name, parameters)
    }

    fn method_vec(&mut self, this: Value, name: NameIndex, mut parameters: Vec<Value>) -> FuncRes {
        let bg_type_index = this.built_in.type_index();
        let fg_type_index = this.type_index;
        parameters.insert(0, this);

        let fg_type = &self.context.types[fg_type_index];
        let bg_type = &self.context.types[bg_type_index];

        if let Some(func_i) = fg_type.methods.get(&name) {
            return self.call(*func_i, parameters);
        }

        if let Some(func_i) = bg_type.methods.get(&name) {
            return self.call(*func_i, parameters);
        }

        let type_val = Value::from(BuiltIn::Type(fg_type_index));
        let name_val = Value::from(BuiltIn::Name(name));

        Err(Panic::new("method not found", [type_val, name_val]))
    }

    fn struct_cast(&mut self, map_value: Value, spec: &[FilterCandidate], panic_msg: &'static str) -> Option<Value> {
        let BuiltIn::Map(map_i, _rc) = &map_value.built_in else {
            return None;
        };

        let ctx = self.context.clone();
        let mut keys = self.value_vec([]);
        let mut values = self.value_vec([]);

        for candidate in spec {
            let FilterCandidate::Type(type_index) = candidate else {
                continue;
            };

            let type_info = &ctx.types[*type_index];

            for (name, spec) in type_info.fields.iter() {
                let key = BuiltIn::Name(*name).into();

                let Ok(entry_i) = map_find(self, *map_i, &key) else {
                    break;
                };

                let map = self.stores.get_map(*map_i).unwrap();
                let entry_value = map.values[entry_i].clone();

                let Ok(value) = self.type_check(entry_value, spec, panic_msg) else {
                    break;
                };

                keys.push(key);
                values.push(value);
            }

            if values.len() != type_info.fields.len() {
                self.collect_value_vec(keys);
                self.collect_value_vec(values);
                values = self.value_vec([]);
                keys = self.value_vec([]);
                continue;
            }

            let mut map = self.stores.new_map(keys, values);
            map.type_index = *type_index;
            return Some(map);
        }

        self.collect_value_vec(keys);
        self.collect_value_vec(values);
        None
    }

    pub(crate) fn type_check(&mut self, value: Value, spec: &[FilterCandidate], panic_msg: &'static str) -> FuncRes {
        if spec.is_empty() {
            return Ok(value);
        }

        if spec.contains(&FilterCandidate::Type(value.type_index)) {
            return Ok(value);
        }

        let inner_type_index = value.built_in.type_index();

        if spec.contains(&FilterCandidate::Type(inner_type_index)) {
            return Ok(Value::from(value.built_in));
        }

        if let BuiltIn::Map(..) = value.built_in {
            if let Some(struct_value) = self.struct_cast(value.clone(), spec, panic_msg) {
                return Ok(struct_value);
            }
        }

        let ctx = self.context.clone();
        let from = &ctx.names.from;

        for candidate in spec {
            if let FilterCandidate::Trait(trait_index) = candidate {
                let a = ctx.is_trait_fellow(value.type_index, *trait_index);
                let b = ctx.is_trait_fellow(inner_type_index, *trait_index);

                match (a, b) {
                    (true, _) => return Ok(value),
                    (_, true) => return Ok(Value::from(value.built_in)),
                    (false, false) => continue,
                }
            }

            if let FilterCandidate::Alias(alias_index) = candidate {
                let list = &ctx.aliases[*alias_index];

                match self.type_check(value.clone(), list, panic_msg) {
                    Err(panic) if panic.message == panic_msg => continue,
                    other => return other,
                };
            }

            let FilterCandidate::Type(type_index) = candidate else {
                unreachable!();
            };

            let type_def = &ctx.types[*type_index];

            let Some(func_i) = type_def.methods.get(from) else {
                continue;
            };

            let parameters = self.value_vec([value.clone()]);
            let ret = self.call(*func_i, parameters)?;

            if ret.type_index == super::VOID_TYPE {
                continue;
            }

            if ret.type_index != *type_index {
                let type_val = Value::from(BuiltIn::Type(*type_index));
                let values = [type_val, value.clone(), ret];
                let message = "unexpected 'from' method return value";
                return Err(Panic::new(message, values));
            }

            return Ok(ret);
        }

        Err(Panic::new(panic_msg, [value]))
    }
}

impl From<BuiltIn> for Value {
    fn from(built_in: BuiltIn) -> Self {
        let type_index = built_in.type_index();

        Self {
            built_in,
            type_index,
        }
    }
}
