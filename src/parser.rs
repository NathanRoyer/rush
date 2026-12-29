use super::tokenizer::{Token, TokenData, CodeStr, DynPart};
use super::builtin::BuiltInType;

use super::engine::{
    LocalIndex, Statement, StatementData, Expression, MatchArm
};

use super::{
    Context, TypeIndex, FuncData, Type, FilterCandidate, Item,
    Function, NameIndex, ItemPath, Names, TypeFilter, Trait,
};

use alloc::string::{String, ToString};
use core::mem::replace;
use alloc::boxed::Box;
use litemap::LiteMap;
use alloc::sync::Arc;
use alloc::vec::Vec;
use alloc::format;
use alloc::vec;

const PRIO_LIMIT: u8 = 8;

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
enum MathOp {
    Different,
    Equal,
    GreaterEqual,
    LessEqual,
    Greater,
    Less,
    Divide,
    Multiply,
    Subtract,
    Add,
    And,
    Or,
    Xor,
    And2,
    Or2,
}

struct ExprPart {
    left_hand: Expression,
    math_op: MathOp,
}

type Tokens<'a> = core::slice::Iter<'a, TokenData<'a>>;
type MaybeToken<'a> = Option<&'a Token<'a>>;
type ParamDef = (NameIndex, TypeFilter);

fn tok<'a, 'b>(data: &'b TokenData<'a>) -> &'b Token<'a> {
    &**data
}

#[derive(Debug)]
pub struct Error {
    pub line: usize,
    pub message: &'static str,
}

type Res<T> = Result<T, Error>;

pub fn define(
    ctx: &mut Context,
    mod_name: &str,
    tokens: &[TokenData],
) -> Res<()> {
    let context = replace(ctx, Context::empty());

    let mut parser = Parser {
        context,
        current_path: Vec::new(),
        locals: Vec::new(),
        line: 1,
    };

    let mod_name = parser.get_name(mod_name)?;
    parser.set_mod_path(&[mod_name]);
    parser.declare_items(&mut tokens.iter())?;
    parser.declare_methods(&mut tokens.iter())?;
    parser.define_types(&mut tokens.iter())?;
    parser.define_other(&mut tokens.iter())?;

    *ctx = parser.context;

    Ok(())
}

struct Parser {
    current_path: Vec<NameIndex>,
    locals: Vec<String>,
    context: Context,
    line: usize,
}

type Decl = fn(&mut Parser) -> Item;

impl Parser {
    fn set_mod_path(&mut self, mod_path: &[NameIndex]) {
        self.current_path = mod_path.to_vec();
    }

    fn error<T>(&self, message: &'static str) -> Res<T> {
        Err(Error {
            line: self.line,
            message,
        })
    }

    fn declare_items(&mut self, iter: &mut Tokens) -> Res<()> {
        while let Some(token) = iter.next() {
            self.line = token.line;

            let maybe_decl = match &**token {
                Token::Struct => Some(Self::decl_struct as Decl),
                Token::Const => Some(Self::decl_const as Decl),
                Token::Trait => Some(Self::decl_trait as Decl),
                Token::Type => Some(Self::decl_alias as Decl),
                Token::Fn => Some(Self::decl_fn as Decl),
                Token::Impl => None,
                Token::Use => {
                    self.parse_use(iter)?;
                    continue;
                },
                _other => return self.error("unexpected token"),
            };

            if let Some(decl) = maybe_decl {
                let name = self.parse_name(iter)?;
                let path = self.rel_path(name);
                let item_link = decl(self);
                if self.context.resolver.insert(path, item_link).is_some() {
                    return self.error("another item already has this name");
                }
            }

            self.skip_item(iter)?;
        }

        Ok(())
    }

    fn decl_fn(&mut self) -> Item {
        let dummy = Function {
            canonical_path: ItemPath::default(),
            data: FuncData::Rush(Vec::new()),
            return_type: Arc::default(),
            parameters: Vec::new(),
            from_trait: false,
        };

        let index = self.context.functions.len();
        self.context.functions.push(dummy);
        Item::Function(index)
    }

    fn decl_struct(&mut self) -> Item {
        let dummy = Type {
            canonical_path: ItemPath::default(),
            methods: LiteMap::new(),
            traits: LiteMap::new(),
            fields: Vec::new(),
        };

        let index = self.context.types.len();
        self.context.types.push(dummy);
        Item::Type(index)
    }

    fn decl_alias(&mut self) -> Item {
        let index = self.context.aliases.len();
        self.context.aliases.push(TypeFilter::default());
        Item::Alias(index)
    }

    fn decl_trait(&mut self) -> Item {
        let dummy = Trait {
            canonical_path: ItemPath::default(),
            provided: LiteMap::new(),
            required: Vec::new(),
        };

        let index = self.context.traits.len();
        self.context.traits.push(dummy);
        Item::Trait(index)
    }

    fn decl_const(&mut self) -> Item {
        let index = self.context.constants.len();
        self.context.constants.push(Expression::None);
        Item::Const(index)
    }

    fn index_of(&mut self, name: NameIndex) -> usize {
        self.current_path.push(name);
        let slice = self.current_path.as_slice();
        let index = self.context.resolver.get(slice).unwrap();
        self.current_path.pop();

        match index {
            Item::Function(index) => *index,
            Item::Const(index) => *index,
            Item::Trait(index) => *index,
            Item::Alias(index) => *index,
            Item::Type(index) => *index,
            _other => unreachable!(),
        }
    }

    fn declare_methods(&mut self, iter: &mut Tokens) -> Res<()> {
        while let Some(token) = iter.next() {
            self.line = token.line;

            match &**token {
                Token::Impl => {
                    self.decl_impl(iter)?;
                    continue;
                },
                Token::Struct => (),
                Token::Trait => (),
                Token::Const => (),
                Token::Type => (),
                Token::Use => (),
                Token::Fn => (),
                _other => return self.error("unexpected token"),
            }

            self.skip_item(iter)?;
        }

        Ok(())
    }

    fn decl_impl(&mut self, iter: &mut Tokens) -> Res<()> {
        let index = self.parse_type_ref(iter)?;

        let Some(Token::Braced(tokens)) = iter.next().map(tok) else {
            return self.error("expected '{'");
        };

        let mut iter = tokens.iter();

        while let Some(token) = iter.next() {
            self.line = token.line;

            let Token::Fn = &**token else {
                return self.error("expected 'fn'");
            };

            let name = self.parse_name(&mut iter)?;
            self.skip_item(&mut iter)?;

            let Item::Function(func_index) = self.decl_fn() else {
                unreachable!();
            };

            let handle = &mut self.context.types[index];
            if handle.methods.insert(name, func_index).is_some() {
                return self.error("another method already has this name");
            }
        }

        Ok(())
    }

    fn define_types(&mut self, iter: &mut Tokens) -> Res<()> {
        while let Some(token) = iter.next() {
            self.line = token.line;

            match &**token {
                Token::Struct => self.define_struct(iter)?,
                Token::Type => self.define_alias(iter)?,
                _other => (),
            }
        }

        Ok(())
    }

    fn define_other(&mut self, iter: &mut Tokens) -> Res<()> {
        while let Some(token) = iter.next() {
            self.line = token.line;

            match &**token {
                Token::Trait => self.define_trait(iter)?,
                Token::Const => self.define_const(iter)?,
                Token::Impl => self.define_impl(iter)?,
                Token::Fn => self.define_fn(iter, None)?,
                Token::Use => self.skip_item(iter)?,
                _other => (),
            }
        }

        Ok(())
    }

    fn parse_name(&mut self, iter: &mut Tokens) -> Res<NameIndex> {
        let Some(Token::Alphanumeric(name)) = iter.next().map(tok) else {
            return self.error("expected name");
        };

        self.get_name(name)
    }

    fn get_name(&mut self, name: &str) -> Res<NameIndex> {
        let first_char = name.chars().next().unwrap();

        if first_char != '_' && !first_char.is_alphabetic() {
            return self.error("invalid name");
        }

        Ok(self.context.names.get(name))
    }

    fn rel_path(&mut self, name: NameIndex) -> ItemPath {
        self.current_path.push(name);
        let ret = self.current_path.as_slice().into();
        self.current_path.pop();
        ret
    }

    fn skip_item(&mut self, iter: &mut Tokens) -> Res<()> {
        loop {
            let Some(next) = iter.next() else {
                return self.error("unexpected end of file");
            };

            match &**next {
                Token::Braced(_) => break,
                Token::Semi => break,
                _other => (),
            }
        }

        Ok(())
    }

    fn parse_use(&mut self, iter: &mut Tokens) -> Res<()> {
        let mut target = Vec::new();

        let last = loop {
            let name = self.parse_name(iter)?;
            target.push(name);

            match iter.next().map(tok) {
                Some(Token::Semi) => break name,
                Some(Token::Path) => (),
                _other => return self.error("expected ';' or '::'"),
            }
        };

        let target = target.as_slice().into();
        let item = Item::Redirect(target);
        let path = self.rel_path(last);

        if self.context.resolver.insert(path, item).is_some() {
            return self.error("another item already has this name");
        }

        Ok(())
    }

    fn define_const(&mut self, iter: &mut Tokens) -> Res<()> {
        let name = self.parse_name(iter)?;
        let index = self.index_of(name);

        let Some(Token::Equal) = iter.next().map(tok) else {
            return self.error("expected '='");
        };

        let (expr, Some(Token::Semi)) = self.parse_expr(iter)? else {
            return self.error("expected ';'");
        };

        self.context.constants[index] = expr;

        Ok(())
    }

    fn define_alias(&mut self, iter: &mut Tokens) -> Res<()> {
        let name = self.parse_name(iter)?;
        let index = self.index_of(name);

        let Some(Token::Equal) = iter.next().map(tok) else {
            return self.error("expected '='");
        };

        let (list, Some(Token::Semi)) = self.parse_type_filter(iter)? else {
            return self.error("expected '|' or ';'");
        };

        if list.is_empty() {
            return self.error("cannot alias 'any'");
        }

        self.context.aliases[index] = list;

        Ok(())
    }

    fn define_impl(&mut self, iter: &mut Tokens) -> Res<()> {
        let type_index = self.parse_type_ref(iter)?;

        let Some(Token::Braced(tokens)) = iter.next().map(tok) else {
            return self.error("expected '{'");
        };

        let mut iter = tokens.iter();

        while let Some(token) = iter.next() {
            self.line = token.line;

            let Token::Fn = &**token else {
                return self.error("expected 'fn'");
            };

            self.define_fn(&mut iter, Some(type_index))?;
        }

        Ok(())
    }

    fn define_trait(&mut self, iter: &mut Tokens) -> Res<()> {
        let name = self.parse_name(iter)?;
        let path = self.rel_path(name);
        let index = self.index_of(name);

        self.context.traits[index].canonical_path = path;

        let Some(Token::Braced(tokens)) = iter.next().map(tok) else {
            return self.error("expected '{'");
        };

        let mut iter = tokens.iter();
        let mut required = Vec::new();
        let mut provided = LiteMap::new();

        while let Some(token) = iter.next() {
            self.line = token.line;

            let Token::Fn = &**token else {
                return self.error("expected 'fn'");
            };

            let method_name = self.parse_name(&mut iter)?;
            let next = iter.next().map(tok);

            if let Some(Token::Semi) = next {
                required.push(method_name);
                continue;
            };

            let candidate = Some(FilterCandidate::Trait(index));

            let func = self.parse_function(
                method_name,
                next,
                &mut iter,
                candidate,
            )?;

            let func_index = self.context.functions.len();
            provided.insert(method_name, func_index);
            self.context.functions.push(func);
        }

        self.context.traits[index].required = required;
        self.context.traits[index].provided = provided;

        Ok(())
    }

    fn define_struct(&mut self, iter: &mut Tokens) -> Res<()> {
        let name = self.parse_name(iter)?;
        let canonical_path = self.rel_path(name);
        let index = self.index_of(name);

        let Some(Token::Braced(tokens)) = iter.next().map(tok) else {
            return self.error("expected '{'");
        };

        let mut iter = tokens.iter();
        let mut fields = Vec::new();

        while iter.len() != 0 {
            let name = self.parse_name(&mut iter)?;

            let Some(Token::Colon) = iter.next().map(tok) else {
                return self.error("expected ':'");
            };

            let (spec, Some(Token::Comma)) = self.parse_type_filter(&mut iter)? else {
                return self.error("expected '|' or ','");
            };

            fields.push((name, spec));
        }

        let names = &self.context.names;
        fields.sort_by_key(|(name_i, _)| &names[*name_i]);

        let handle = &mut self.context.types[index];
        handle.canonical_path = canonical_path;
        handle.fields = fields;

        Ok(())
    }

    fn define_fn(&mut self, iter: &mut Tokens, current_impl: Option<TypeIndex>) -> Res<()> {
        let name = self.parse_name(iter)?;
        let types = &self.context.types;

        let index = match current_impl {
            Some(type_i) => types[type_i].methods[&name],
            None => self.index_of(name),
        };

        let allow_import = current_impl.is_some();
        let mut next = iter.next().map(tok);
        let mut target = name;

        if let Some(Token::Equal) = next {
            target = self.parse_name(iter)?;
            next = iter.next().map(tok);

            let Some(Token::Semi) = next else {
                return self.error("expected ';'");
            };
        }

        if let (Some(Token::Semi), true) = (next, allow_import) {
            let item = self.resolve(target, &mut [].iter());

            let Ok(Some(Item::Function(src_i))) = item else {
                return self.error("imported function not found");
            };

            let data = FuncData::Redirect(src_i);
            self.context.functions[index].data = data;
            return Ok(());
        }

        let func = self.parse_function(
            name,
            next,
            iter,
            current_impl.map(FilterCandidate::Type),
        )?;

        self.context.functions[index] = func;

        Ok(())
    }

    fn parse_function(
        &mut self,
        name: NameIndex,
        next: Option<&Token>,
        iter: &mut Tokens,
        current_impl: Option<FilterCandidate>,
    ) -> Res<Function> {
        let ctx = &self.context;

        let parent_path = match current_impl {
            Some(FilterCandidate::Type(i)) => &*ctx.types[i].canonical_path,
            Some(FilterCandidate::Trait(i)) => &*ctx.traits[i].canonical_path,
            None => self.current_path.as_slice(),
            _other => unreachable!(),
        };

        let from_trait = matches!(current_impl, Some(FilterCandidate::Trait(_)));
        let mut canonical_path = parent_path.to_vec();
        canonical_path.push(name);

        let Some(Token::Tuple(param_tokens)) = next else {
            return self.error("expected parameters");
        };

        let mut par_iter = param_tokens.iter();
        let parameters = self.parse_param_defs(&mut par_iter, current_impl)?;

        let (return_type, next) = match iter.next().map(tok) {
            Some(Token::SigRet) => self.parse_type_filter(iter)?,
            other => (TypeFilter::from([super::VOID_CANDIDATE]), other),
        };

        let data = match next {
            Some(Token::Semi) => {
                let name = &self.context.names[name];
                match self.context.built_in_funcs.get(name) {
                    Some(ptr) => FuncData::BuiltIn(*ptr),
                    None => return self.error("unknown builtin"),
                }
            },
            Some(Token::Braced(body)) => {
                for (name_i, _) in &parameters {
                    let name_str = &self.context.names[*name_i];
                    self.locals.push(name_str.to_string());
                }

                let body = self.parse_block(&body)?;
                self.locals.clear();

                FuncData::Rush(body)
            },
            _other => return self.error("invalid body"),
        };

        Ok(Function {
            canonical_path: canonical_path.into(),
            from_trait,
            parameters,
            return_type,
            data,
        })
    }

    fn parse_param_defs(&mut self, iter: &mut Tokens, current_impl: Option<FilterCandidate>) -> Res<Vec<ParamDef>> {
        let mut params = Vec::new();

        while iter.len() != 0 {
            let name = self.parse_name(iter)?;
            let next = iter.next().map(tok);

            let is_self = name == self.context.names.this;
            let valid_self = is_self && params.is_empty();

            let tuple = (&next, current_impl, valid_self);
            if let (None | Some(Token::Comma), Some(candidate), true) = tuple {
                params.push((name, TypeFilter::from([candidate])));
                continue;
            }

            let (list, next) = match next {
                Some(Token::Colon) => self.parse_type_filter(iter)?,
                other => (Arc::default(), other),
            };

            params.push((name, list));

            match next {
                Some(Token::Comma) => (),
                Some(_other) => return self.error("unexpected token"),
                None => break,
            }
        }

        Ok(params)
    }

    fn resolve(&mut self, name: NameIndex, iter: &mut Tokens) -> Res<Option<Item>> {
        let mut path = self.current_path.clone();
        let mut in_std = false;
        path.push(name);

        loop {
            let item = loop {
                match self.context.resolver.get(path.as_slice()) {
                    Some(Item::Redirect(dst)) => path = dst.to_vec(),
                    Some(other) => break Some(other),
                    None => break None,
                }
            };

            if item.is_none() && in_std {
                return Ok(None);
            }

            // fallback: look in std (prelude effect)
            let Some(item) = item else {
                let std_name = self.get_name("std")?;

                path.clear();
                path.push(std_name);
                path.push(name);

                in_std = true;
                continue;
            };

            if item != &Item::Group {
                break Ok(Some(item.clone()));
            }

            let Some(Token::Path) = iter.next().map(tok) else {
                return self.error("expected '::'");
            };

            path.push(self.parse_name(iter)?);
        }
    }

    fn parse_item_ref(&mut self, iter: &mut Tokens) -> Res<Item> {
        let first = match iter.next().map(tok) {
            Some(Token::Alphanumeric(name)) => self.get_name(name)?,
            _other => return self.error("expected type ref"),
        };

        match self.resolve(first, iter)? {
            None => self.error("item not found"),
            Some(item) => Ok(item),
        }
    }

    fn parse_type_ref(&mut self, iter: &mut Tokens) -> Res<TypeIndex> {
        match self.parse_item_ref(iter)? {
            Item::Type(i) => Ok(i),
            _other => return self.error("invalid type"),
        }
    }

    fn parse_type_filter<'b, 'a>(
        &mut self,
        iter: &'b mut Tokens<'a>,
    ) -> Res<(TypeFilter, Option<&'b Token<'a>>)> {
        let mut list = Vec::new();

        let next = loop {
            let item = self.parse_item_ref(iter)?;

            let candidate = match item {
                Item::Type(i) => FilterCandidate::Type(i),
                Item::Trait(i) => FilterCandidate::Trait(i),
                Item::Alias(i) => FilterCandidate::Alias(i),
                _other => {
                    return self.error("invalid type filter");
                },
            };

            list.push(candidate);

            match iter.next().map(tok) {
                Some(Token::Or) => (),
                other => break other,
            }
        };

        Ok((list.into(), next))
    }

    fn parse_block(&mut self, mut body: &[TokenData]) -> Res<Vec<Statement>> {
        let local_offset = self.locals.len();
        let mut statements = Vec::new();

        let advance_consumed = |body: &mut &[TokenData], iter: Tokens| {
            let offset = body.len() - iter.count();
            *body = &body[offset..];
        };

        while let Some(token) = body.first() {
            let mut iter = body[1..].iter();
            self.line = token.line;

            let mut opt_expr = || match iter.next().map(tok) {
                Some(Token::Semi) => Ok(None),
                _ => {
                    iter = body[1..].iter();
                    match self.parse_expr(&mut iter)? {
                        (expr, Some(Token::Semi)) => Ok(Some(expr)),
                        _ => return self.error("expected ';'"),
                    }
                },
            };

            let expr_stmt = |body: &[TokenData], expr: Expression| {
                let constructor = match body.is_empty() {
                    true => StatementData::Final,
                    false => StatementData::Eval,
                };

                constructor(expr)
            };

            let data = match &**token {
                Token::Let => self.parse_let(&mut iter)?,
                Token::For => self.parse_for(&mut iter)?,
                Token::While => self.parse_while(&mut iter)?,
                Token::Break => StatementData::Break(opt_expr()?),
                Token::Return => StatementData::Return(opt_expr()?),
                Token::Continue => match iter.next().map(tok) {
                    Some(Token::Semi) => StatementData::Continue,
                    _other => return self.error("expected ';'"),
                },
                // Ifs can be statements or expressions
                // here we're parsing it as a statement
                // which is a little tricky
                Token::If => {
                    let mut checks = Vec::new();
                    let mut fallback = None;

                    loop {
                        let (condition, next) = self.parse_expr(&mut iter)?;

                        let Some(Token::Braced(block_tokens)) = next else {
                            return self.error("expected '{'");
                        };

                        let block = self.parse_block(&block_tokens)?;
                        checks.push((condition, block));

                        advance_consumed(&mut body, iter);
                        iter = body.iter();

                        let Some(Token::Else) = body.first().map(tok) else {
                            break;
                        };

                        let _else = iter.next();
                        let if_or_block = iter.next().map(tok);

                        if let Some(Token::If) = if_or_block {
                            continue;
                        }

                        let Some(Token::Braced(block_tokens)) = if_or_block else {
                            return self.error("expected 'if' or '{'");
                        };

                        fallback = Some(self.parse_block(&block_tokens)?);
                        advance_consumed(&mut body, iter);
                        iter = body.iter();
                        break;
                    }

                    expr_stmt(body, Expression::If(checks, fallback))
                },
                // Matchs can also be statements or expressions
                Token::Match => {
                    let (subject, next) = self.parse_expr(&mut iter)?;
                    let subject = Box::new(subject);

                    let Some(Token::Braced(arms)) = next else {
                        return self.error("expected '{'");
                    };

                    advance_consumed(&mut body, iter);
                    iter = body.iter();

                    let arm_vec = self.parse_arms(&mut arms.iter())?;
                    expr_stmt(body, Expression::Match(subject, arm_vec))
                },
                // Loops can also be statements or expressions
                Token::Loop => {
                    let Some(Token::Braced(block_stmts)) = iter.next().map(tok) else {
                        return self.error("expected '{'");
                    };

                    advance_consumed(&mut body, iter);
                    iter = body.iter();

                    let block = self.parse_block(block_stmts)?;
                    expr_stmt(body, Expression::Loop(block))
                },
                Token::Semi => {
                    advance_consumed(&mut body, iter);
                    continue;
                },
                _other => {
                    iter = body.iter();
                    let (expr, last_token) = self.parse_expr(&mut iter)?;

                    let constructor = match last_token {
                        Some(Token::Semi) => StatementData::Eval,
                        Some(_other) => return self.error("expected ';'"),
                        None => StatementData::Final,
                    };

                    constructor(expr)
                },
            };

            let statement = Statement {
                data,
                line: token.line,
            };

            advance_consumed(&mut body, iter);
            statements.push(statement);
        }

        self.locals.truncate(local_offset);
        Ok(statements)
    }

    fn parse_let(&mut self, iter: &mut Tokens) -> Res<StatementData> {
        let Some(Token::Alphanumeric(name)) = iter.next().map(tok) else {
            return self.error("expected name");
        };

        let mut expr = None;

        let (spec, mut next) = match iter.next().map(tok) {
            Some(Token::Colon) => self.parse_type_filter(iter)?,
            other => (Arc::default(), other),
        };

        if let Some(Token::Equal) = next {
            let (e, n) = self.parse_expr(iter)?;
            expr = Some(e);
            next = n;
        }

        let Some(Token::Semi) = next else {
            return self.error("expected ';'");
        };

        self.locals.push(name.to_string());
        Ok(StatementData::LocalPush(spec, expr))
    }

    fn parse_for(&mut self, iter: &mut Tokens) -> Res<StatementData> {
        let Some(Token::Alphanumeric(name)) = iter.next().map(tok) else {
            return self.error("expected name");
        };

        let Some(Token::In) = iter.next().map(tok) else {
            return self.error("expected 'in'");
        };

        let (expr, Some(Token::Braced(body))) = self.parse_expr(iter)? else {
            return self.error("expected '{'");
        };

        self.locals.push(name.to_string());
        let body = self.parse_block(body)?;
        let _name = self.locals.pop();

        Ok(StatementData::For(expr, body))
    }

    fn parse_while(&mut self, iter: &mut Tokens) -> Res<StatementData> {
        let (expr, Some(Token::Braced(body))) = self.parse_expr(iter)? else {
            return self.error("expected '{'");
        };

        let body = self.parse_block(body)?;
        Ok(StatementData::While(expr, body))
    }

    fn parse_expr<'a>(&mut self, iter: &mut Tokens<'a>) -> Res<(Expression, MaybeToken<'a>)> {
        let mut parts = Vec::new();

        loop {
            let (first, negate) = match iter.next().map(tok) {
                Some(Token::Minus) => (iter.next().map(tok), true),
                other => (other, false),
            };

            let Some(first) = first else {
                return self.error("expected expression");
            };

            let mut expr = self.parse_expr_base(first, iter)?;

            loop {
                let next = iter.next().map(tok);
                let other = match next {
                    Some(Token::Tuple(tokens)) => {
                        let mut parameters = Vec::new();
                        let mut iter = tokens.iter();

                        while iter.len() != 0 {
                            let expr = match self.parse_expr(&mut iter)? {
                                (expr, None) => expr,
                                (expr, Some(Token::Comma)) => expr,
                                _other => return self.error("expected comma"),
                            };

                            parameters.push(expr);
                        }

                        if let Expression::Field(subject, name) = expr {
                            expr = Expression::Method(subject, name, parameters);
                        } else {
                            expr = Expression::FnCall(Box::new(expr), parameters);
                        }

                        continue;
                    },
                    Some(Token::Path) => {
                        let Expression::Type(index) = expr else {
                            return self.error("unexpected '::'");
                        };

                        let name = self.parse_name(iter)?;
                        let handle = &self.context.types[index];
                        let Some(func_index) = handle.methods.get(&name) else {
                            return self.error("method not found");
                        };

                        expr = Expression::Func(*func_index);
                        continue;
                    },
                    Some(Token::Braced(tokens)) => {
                        let mut iter = tokens.iter();
                        let mut fields = LiteMap::new();

                        let Expression::Type(index) = expr else {
                            // could be 'if condition {'
                            let expr = self.wrap_negate(negate, expr);
                            let expr = self.finalize_expr(parts, expr);
                            return Ok((expr, next));
                        };

                        while iter.len() != 0 {
                            let name = self.parse_name(&mut iter)?;

                            let field_expr = match iter.next().map(tok) {
                                Some(Token::Comma) => {
                                    let text = &self.context.names[name];

                                    match self.find_local(text) {
                                        Some(i) => Expression::Local(i),
                                        _ => return self.error("not a local variable"),
                                    }
                                },
                                Some(Token::Colon) => match self.parse_expr(&mut iter)? {
                                    (field_expr, Some(Token::Comma) | None) => field_expr,
                                    _other => return self.error("expected ','"),
                                },
                                _ => return self.error("expected ':' or ','"),
                            };

                            if fields.insert(name, field_expr).is_some() {
                                return self.error("field already specified");
                            }
                        }

                        let names = &self.context.names;
                        let mut fields = fields.into_tuple_vec();
                        fields.sort_by_key(|(name_i, _)| &names[*name_i]);

                        if index != (BuiltInType::Map as usize) {
                            let field_defs = &self.context.types[index].fields;
                            let reference = field_defs.iter().map(|(k, _)| k);
                            let encountered = fields.iter().map(|(k, _)| k);

                            if Iterator::ne(reference, encountered) {
                                return self.error("fields differ from struct declaration");
                            }

                            let field_exprs = fields.into_iter().map(|(_, e)| e).collect();
                            expr = Expression::Struct(index, field_exprs);
                        } else {
                            expr = Expression::Map(fields);
                        }

                        continue;
                    },
                    Some(Token::Bracketed(tokens)) => {
                        let mut iter = tokens.iter();
                        let subject = Box::new(expr);

                        let (i_expr, None) = self.parse_expr(&mut iter)? else {
                            return self.error("unexpected token");
                        };

                        let index = Box::new(i_expr);
                        expr = Expression::Index(subject, index);
                        continue;
                    },
                    Some(Token::Else) => {
                        let Expression::If(checks, fallback) = &mut expr else {
                            return self.error("unexpected 'else'");
                        };

                        match iter.next().map(tok) {
                            Some(Token::Braced(tokens)) => {
                                let block = self.parse_block(tokens)?;
                                if fallback.replace(block).is_some() {
                                    return self.error("if already has a fallback 'else' block");
                                }
                            },
                            Some(Token::If) => {
                                let (condition, next) = self.parse_expr(iter)?;

                                let Some(Token::Braced(tokens)) = next else {
                                    return self.error("expected '{' after condition");
                                };

                                let block = self.parse_block(tokens)?;
                                checks.push((condition, block));
                            },
                            _other => return self.error("expected '{' or 'if'"),
                        }

                        continue;
                    },
                    Some(Token::Dot) => {
                        let next = iter.next().map(tok);

                        let Some(Token::Alphanumeric(name)) = next else {
                            return self.error("expected name or digits");
                        };

                        if let Expression::Integer(int) = expr {
                            let Ok(maybe_int) = parse_i128(name) else {
                                return self.error("invalid number");
                            };

                            if let Some(frac) = maybe_int {
                                let dec = format!("{int}.{frac}");
                                let float = dec.parse().unwrap();
                                expr = Expression::Float(float);
                                continue;
                            }
                        }

                        let subject = Box::new(expr);
                        let name = self.get_name(name)?;
                        expr = Expression::Field(subject, name);
                        continue;
                    },
                    Some(Token::Equal) => return self.wrap_assign(iter, negate, parts, expr, None),
                    Some(Token::AddAssign) => return self.wrap_assign(iter, negate, parts, expr, Some(MathOp::Add)),
                    Some(Token::SubAssign) => return self.wrap_assign(iter, negate, parts, expr, Some(MathOp::Subtract)),
                    Some(Token::MulAssign) => return self.wrap_assign(iter, negate, parts, expr, Some(MathOp::Multiply)),
                    Some(Token::DivAssign) => return self.wrap_assign(iter, negate, parts, expr, Some(MathOp::Divide)),
                    Some(Token::Question) => {
                        let locals = self.locals.len();
                        expr = try_expression(locals, self.line, expr);
                        continue;
                    }
                    Some(other) => other,
                    None => {
                        let expr = self.wrap_negate(negate, expr);
                        let expr = self.finalize_expr(parts, expr);
                        return Ok((expr, None));
                    },
                };

                let math_op = match other {
                    Token::Different => MathOp::Different,
                    Token::IsEqual => MathOp::Equal,
                    Token::GreaterEqual => MathOp::GreaterEqual,
                    Token::LessEqual => MathOp::LessEqual,
                    Token::Superior => MathOp::Greater,
                    Token::Inferior => MathOp::Less,
                    Token::Slash => MathOp::Divide,
                    Token::Star => MathOp::Multiply,
                    Token::Minus => MathOp::Subtract,
                    Token::Plus => MathOp::Add,
                    Token::And2 => MathOp::And2,
                    Token::And => MathOp::And,
                    Token::Xor => MathOp::Xor,
                    Token::Or2 => MathOp::Or2,
                    Token::Or => MathOp::Or,
                    other => {
                        let expr = self.wrap_negate(negate, expr);
                        let expr = self.finalize_expr(parts, expr);
                        return Ok((expr, Some(other)));
                    },
                };

                let expr = replace(&mut expr, Expression::None);
                let left_hand = self.wrap_negate(negate, expr);

                let part = ExprPart {
                    left_hand,
                    math_op,
                };

                parts.push(part);
                break;
            };
        }
    }

    fn parse_small_expr(&mut self, token: &Token, iter: &mut Tokens) -> Res<Expression> {
        match token {
            Token::Alphanumeric(text) => {
                let Ok(maybe_int) = parse_i128(text) else {
                    return self.error("invalid number");
                };

                if let Some(int) = maybe_int {
                    return Ok(Expression::Integer(int));
                }

                if let Some(i) = self.find_local(text) {
                    return Ok(Expression::Local(i));
                }

                let first = self.get_name(text)?;

                let Some(mut item) = self.resolve(first, iter)? else {
                    return self.error("unknown number, item or local");
                };

                if let Item::Trait(i) = item {
                    let Some(Token::Path) = iter.next().map(tok) else {
                        return self.error("expected '::' after trait");
                    };

                    let method_name = self.parse_name(iter)?;
                    let provided = &self.context.traits[i].provided;

                    match provided.get(&method_name) {
                        Some(func_i) => item = Item::Function(*func_i),
                        None => return self.error("trait method not found"),
                    }
                }

                match item {
                    Item::Function(i) => Ok(Expression::Func(i)),
                    Item::Const(i) => Ok(Expression::Const(i)),
                    Item::Type(i) => Ok(Expression::Type(i)),
                    _other => return self.error("invalid number, item or local"),
                }
            },
            Token::CodeStr(data) => {
                let mut dyn_parts = Vec::new();

                for in_part in &data.dyn_parts {
                    let mut fields = Vec::with_capacity(in_part.fields.len());

                    for in_field in &in_part.fields {
                        fields.push(self.context.names.get(in_field));
                    }

                    let Some(local) = self.find_local(in_part.local) else {
                        return self.error("no such local variable");
                    };

                    let out_part = DynPart {
                        prefix: in_part.prefix.clone(),
                        fields,
                        local,
                    };

                    dyn_parts.push(out_part);
                }

                let code_str = CodeStr {
                    dyn_parts,
                    lit_end: data.lit_end.clone(),
                };

                Ok(Expression::ConstStr(code_str))
            },
            Token::Bracketed(tokens) => {
                let mut items = Vec::new();
                let mut iter = tokens.iter();

                while iter.len() != 0 {
                    let expr = match self.parse_expr(&mut iter)? {
                        (expr, None) => expr,
                        (expr, Some(Token::Comma)) => expr,
                        _other => return self.error("expected comma"),
                    };

                    items.push(expr);
                }

                Ok(Expression::Array(items))
            },
            _other => return self.error("invalid expression / instruction"),
        }
    }

    fn parse_expr_base(&mut self, token: &Token, iter: &mut Tokens) -> Res<Expression> {
        match token {
            Token::Braced(tokens) => {
                let body = self.parse_block(tokens)?;
                Ok(Expression::Block(body))
            },
            Token::Match => {
                let (subject, Some(Token::Braced(arms))) = self.parse_expr(iter)? else {
                    return self.error("expected '{'");
                };

                let mut iter = arms.iter();
                let arm_vec = self.parse_arms(&mut iter)?;

                let subject = Box::new(subject);
                Ok(Expression::Match(subject, arm_vec))
            },
            Token::Loop => {
                let Some(Token::Braced(body)) = iter.next().map(tok) else {
                    return self.error("expected '{'");
                };

                Ok(Expression::Loop(self.parse_block(body)?))
            },
            Token::If => {
                let (condition, Some(Token::Braced(body))) = self.parse_expr(iter)? else {
                    return self.error("expected '{'");
                };

                let block = self.parse_block(body)?;
                let checks = vec![(condition, block)];
                Ok(Expression::If(checks, None))
            },
            _other => self.parse_small_expr(token, iter),
        }
    }

    fn find_local(&self, text: &str) -> Option<LocalIndex> {
        let locals = self.locals.iter().enumerate().rev();

        for (i, name) in locals {
            if name == text {
                return Some(i);
            }
        }

        None
    }

    fn parse_arms(&mut self, iter: &mut Tokens) -> Res<Vec<MatchArm>> {
        let mut arms = Vec::new();

        while iter.len() != 0 {
            let mut candidates = Vec::new();

            loop {
                let (first, negate) = match iter.next().map(tok) {
                    Some(Token::Minus) => (iter.next().map(tok), true),
                    other => (other, false),
                };

                let Some(first) = first else {
                    return self.error("expected an expression");
                };

                if *first != Token::Alphanumeric("_") {
                    let expr = self.parse_small_expr(first, iter)?;
                    candidates.push(self.wrap_negate(negate, expr));
                }

                match iter.next().map(tok) {
                    Some(Token::Then) => break,
                    Some(Token::Or) => continue,
                    _other => return self.error("expected '|' or '=>'"),
                }
            }

            let (expr, Some(Token::Comma)) = self.parse_expr(iter)? else {
                return self.error("expected ','");
            };

            arms.push((candidates, expr));
        }

        Ok(arms)
    }

    fn wrap_assign<'a>(
        &mut self,
        iter: &mut Tokens<'a>,
        negate: bool,
        parts: Vec<ExprPart>,
        subject: Expression,
        operation: Option<MathOp>,
    ) -> Res<(Expression, MaybeToken<'a>)> {
        let operation = match operation {
            Some(op) => Some(op.method_name(&self.context.names)),
            None => None,
        };

        let (src, next) = self.parse_expr(iter)?;
        let dst = Box::new(subject);
        let src = Box::new(src);
        let expr = Expression::Assignment(dst, src, operation);

        match negate || !parts.is_empty() {
            true => self.error("cannot perform math on an assignment"),
            false => Ok((expr, next)),
        }
    }

    fn wrap_negate(&self, negate: bool, expr: Expression) -> Expression {
        let negate_m = self.context.names.negate;

        match negate {
            true => Expression::Method(Box::new(expr), negate_m, Vec::new()),
            false => expr,
        }
    }

    fn finalize_expr(&mut self, mut parts: Vec<ExprPart>, mut last_part: Expression) -> Expression {
        for priority in 0..PRIO_LIMIT {
            if parts.is_empty() {
                break;
            }

            let mut i = 0;

            while i < parts.len() {
                if parts[i].math_op.priority() == priority {
                    let part = parts.remove(i);

                    let right_hand = match i == parts.len() {
                        true => &mut last_part,
                        false => &mut parts[i].left_hand,
                    };

                    let method = part.math_op.method_name(&self.context.names);
                    let left = Box::new(part.left_hand);
                    let right = vec![replace(right_hand, Expression::None)];
                    *right_hand = Expression::Method(left, method, right);
                } else {
                    i += 1;
                }
            }
        }

        assert!(parts.is_empty());
        last_part
    }
}

fn try_expression(locals: usize, line: usize, inner: Expression) -> Expression {
    let store_st = Statement { data: StatementData::LocalPush(Arc::default(), Some(inner)), line };
    let load_ex = Expression::Local(locals);

    let return_st = Statement { data: StatementData::Return(None), line };
    let arm_none = (vec![Expression::None], Expression::Block(vec![return_st]));
    let arm_some = (vec![], load_ex.clone());

    let match_ex = Expression::Match(Box::new(load_ex), vec![arm_none, arm_some]);
    let match_st = Statement { data: StatementData::Final(match_ex), line };
    Expression::Block(vec![store_st, match_st])
}

fn parse_i128(text: &str) -> Result<Option<i128>, ()> {
    let Some(first) = text.chars().next() else {
        return Ok(None);
    };

    if first.is_ascii_digit() {
        let radix = match () {
            () if text.starts_with("0x") => 16,
            () if text.starts_with("0b") => 2,
            () if text.starts_with("0o") => 8,
            _other => 10,
        };

        match i128::from_str_radix(text, radix) {
            Ok(num) => Ok(Some(num)),
            Err(_) => Err(()),
        }
    } else {
        Ok(None)
    }
}

impl MathOp {
    fn method_name(self, names: &Names) -> NameIndex {
        match self {
            Self::Different => names.different,
            Self::Equal => names.equal,
            Self::GreaterEqual => names.greater_equal,
            Self::LessEqual => names.less_equal,
            Self::Greater => names.greater,
            Self::Less => names.less,
            Self::Divide => names.divide,
            Self::Multiply => names.multiply,
            Self::Subtract => names.subtract,
            Self::Add => names.add,
            Self::And2 => names.and,
            Self::And => names.and,
            Self::Xor => names.xor,
            Self::Or2 => names.or,
            Self::Or => names.or,
        }
    }

    fn priority(self) -> u8 {
        match self {
            Self::Divide | Self::Multiply => 0,
            Self::Subtract | Self::Add => 1,
            Self::And => 2,
            Self::Xor => 3,
            Self::Or => 4,
            Self::Different | Self::Equal | Self::GreaterEqual |
            Self::LessEqual | Self::Greater | Self::Less => 5,
            Self::And2 => 6,
            Self::Or2 => 7,
        }
    }
}
