//! `#[contract]` compiles a function as Clang compiles C on Apple's ARM machines.
//!
//! C lets a compiler round `a * b + c` once, not twice, when product and sum stand in one
//! expression, and Clang does so wherever the machine's baseline has the instruction. GNU R's
//! mathematics therefore gives other last digits on such a Mac than on x86-64. Rust never fuses by
//! itself. A function marked `#[contract]` keeps its body everywhere else, and where the C
//! compiler fuses its products it goes through the same rules as Clang's `tryEmitFMulAdd`:
//!
//! - the sum or difference takes in its left operand if that is a product, else its right one;
//! - parentheses and a sign before the product do not matter, a variable in between does;
//! - `s += a * b` counts as `s + a * b`, and so does `.map(|..| a * b).sum()`;
//! - a product of constants is folded before, so it is no product any more.
//!
//! GNU R's Fortran goes through GCC, which also fuses a product with a sum in a later statement if
//! nothing else uses the product. `#[contract(fortran)]` does that for `let t = a * b;`.
//!
//! Clang splits a loop that only adds up products, `s += a * b`, where it turns it into vector
//! code: it rounds every product of the whole blocks of eight terms, and fuses the products of the
//! terms that are left. Blocks of four, `fours(..)`, and sixteen, `sixteens(..)`, are rare, and
//! `blocks_from(18, ..)` is for a loop that only runs as vector code from 18 terms on. Which loops
//! these are depends on what else they do, so each is marked:
//! `for i in blocks(0..n)` and `blocks(0..n).map(|..| a * b).sum()`. `blocks` changes nothing
//! outside of `#[contract]`.
//!
//! `RUSTFLAGS="--cfg fused_products -C target-feature=+fma"` gives the same on x86-64, to compare
//! with a GNU R that Clang built with `-mfma`.

use {
    proc_macro::TokenStream,
    quote::{ToTokens, format_ident, quote},
    syn::{
        BinOp, Block, Expr, ExprBinary, ExprCall, ExprClosure, ExprForLoop, ExprLit,
        ExprMethodCall, Ident, ImplItemFn, Item, Lit, Macro, Pat, PatIdent, Stmt, UnOp,
        parse_macro_input, parse_quote,
        visit_mut::{self, VisitMut},
    },
};

/// Fuses products with sums in the functions of the item, see the crate's description.
#[proc_macro_attribute]
pub fn contract(mode: TokenStream, item: TokenStream) -> TokenStream {
    let across = !mode.is_empty();
    if across && mode.to_string() != "fortran" {
        return quote!(compile_error!("write `contract` or `contract(fortran)`");).into();
    }
    // A method that takes `self` is no item of its own.
    if let Ok(original) = syn::parse::<ImplItemFn>(item.clone()) {
        let mut fused = original.clone();
        Fuse { across }.visit_impl_item_fn_mut(&mut fused);
        return both(&original, &fused);
    }
    let original = parse_macro_input!(item as Item);
    let mut fused = original.clone();
    Fuse { across }.visit_item_mut(&mut fused);
    both(&original, &fused)
}

/// The function as written, and the one the C compiler makes of it, each where it applies.
fn both(original: &impl ToTokens, fused: &impl ToTokens) -> TokenStream {
    quote! {
        #[cfg(not(any(fused_products, all(target_arch = "aarch64", target_vendor = "apple"))))]
        #original
        #[cfg(any(fused_products, all(target_arch = "aarch64", target_vendor = "apple")))]
        #[allow(clippy::all, unused_parens)]
        #fused
    }
    .into()
}

struct Fuse {
    /// Whether a product fuses with a sum in a later statement too.
    across: bool,
}

impl VisitMut for Fuse {
    fn visit_item_const_mut(&mut self, _: &mut syn::ItemConst) {}
    fn visit_item_static_mut(&mut self, _: &mut syn::ItemStatic) {}
    fn visit_expr_const_mut(&mut self, _: &mut syn::ExprConst) {}
    fn visit_type_mut(&mut self, _: &mut syn::Type) {}

    fn visit_block_mut(&mut self, block: &mut Block) {
        if self.across {
            carry_products(block);
        }
        visit_mut::visit_block_mut(self, block);
    }

    fn visit_expr_mut(&mut self, expression: &mut Expr) {
        if let Expr::ForLoop(repeat) = expression
            && in_blocks(&repeat.expr)
        {
            *expression = self.split(repeat.clone());
            return;
        }
        // The operands decide by their own form before they are rewritten.
        let replacement = match expression {
            Expr::Binary(binary) => fuse(binary),
            Expr::MethodCall(call) => fold(call),
            _ => None,
        };
        if let Some(mut replacement) = replacement {
            // Only the arguments: the call itself is new.
            if let Expr::MethodCall(call) = &mut replacement {
                self.visit_expr_mut(&mut call.receiver);
            } else if let Expr::Call(call) = &mut replacement {
                for argument in &mut call.args {
                    self.visit_expr_mut(argument);
                }
            } else if let Expr::Assign(assign) = &mut replacement
                && let Expr::Call(call) = &mut *assign.right
            {
                for argument in &mut call.args {
                    self.visit_expr_mut(argument);
                }
            }
            *expression = replacement;
        } else {
            visit_mut::visit_expr_mut(self, expression);
        }
    }
}

impl Fuse {
    /// A loop over `blocks(..)` with one body for the terms in whole blocks and one for the rest.
    fn split(&mut self, mut repeat: ExprForLoop) -> Expr {
        let mut whole = repeat.body.clone();
        round_products(&mut whole);
        self.visit_block_mut(&mut whole);
        self.visit_block_mut(&mut repeat.body);
        let (size, least) = block_size(&repeat.expr);
        let (pattern, terms, rest) = (&repeat.pat, &repeat.expr, &repeat.body);
        parse_quote!({
            let (terms, whole_blocks) = ::numeric::contraction::whole_blocks(#terms, #size, #least);
            for (position, #pattern) in terms.enumerate() {
                if position < whole_blocks #whole else #rest
            }
        })
    }
}

/// Rounds the products that the statements of a block, and of the plain loops in it, add up.
fn round_products(block: &mut Block) {
    for statement in &mut block.stmts {
        match statement {
            Stmt::Expr(Expr::Binary(sum), _)
                if matches!(sum.op, BinOp::AddAssign(_) | BinOp::SubAssign(_)) =>
            {
                if let Some((a, b, false)) = product(&sum.right) {
                    sum.right = parse_quote!(::numeric::contraction::rounded(#a * #b));
                }
            }
            Stmt::Expr(Expr::ForLoop(inner), _) if !in_blocks(&inner.expr) => {
                round_products(&mut inner.body);
            }
            _ => {}
        }
    }
}

/// The marker, `blocks`, `blocks_from`, `fours` or `sixteens`, that the terms come from.
fn marker(terms: &Expr) -> Option<(String, &ExprCall)> {
    let Expr::Call(call) = terms else {
        return None;
    };
    let Expr::Path(path) = &*call.func else {
        return None;
    };
    let name = path.path.segments.last()?.ident.to_string();
    ["blocks", "blocks_from", "fours", "sixteens"]
        .contains(&name.as_str())
        .then_some((name, call))
}

fn in_blocks(terms: &Expr) -> bool {
    marker(terms).is_some()
}

/// The size of the blocks that the marker names, and the smallest number of terms that is added
/// up in blocks.
fn block_size(terms: &Expr) -> (usize, Expr) {
    match marker(terms) {
        Some((name, call)) if name == "blocks_from" => (8, call.args[0].clone()),
        Some((name, _)) if name == "fours" => (4, parse_quote!(4)),
        Some((name, _)) if name == "sixteens" => (16, parse_quote!(16)),
        _ => (8, parse_quote!(8)),
    }
}

/// Rewrites `let t = a * b;`, where every use of `t` is an operand of a sum in the same block, so
/// that the uses are the product itself.
fn carry_products(block: &mut Block) {
    for index in 0..block.stmts.len() {
        let Stmt::Local(local) = &block.stmts[index] else {
            continue;
        };
        let pattern = match &local.pat {
            Pat::Type(typed) => &*typed.pat,
            pattern => pattern,
        };
        let Pat::Ident(PatIdent {
            mutability: None,
            subpat: None,
            ident,
            ..
        }) = pattern
        else {
            continue;
        };
        let Some((a, b, false)) = local.init.as_ref().and_then(|init| product(&init.expr)) else {
            continue;
        };
        let mut uses = Uses {
            name: ident.clone(),
            all: 0,
            added: 0,
            nested: 0,
            replacement: None,
        };
        let (left, right) = (
            format_ident!("{ident}_left"),
            format_ident!("{ident}_right"),
        );
        let factors: Stmt = parse_quote!(let (#left, #right) = (#a, #b););
        let later = index + 1..block.stmts.len();
        for statement in &mut block.stmts[later.clone()] {
            uses.visit_stmt_mut(statement);
        }
        if uses.all == 0 || uses.all != uses.added {
            continue;
        }
        uses.replacement = Some(parse_quote!((#left * #right)));
        for statement in &mut block.stmts[later] {
            uses.visit_stmt_mut(statement);
        }
        block.stmts[index] = factors;
    }
}

/// Counts the uses of a variable, and those that are operands of a sum outside any inner block,
/// then replaces them.
struct Uses {
    name: Ident,
    all: usize,
    added: usize,
    nested: usize,
    replacement: Option<Expr>,
}

impl Uses {
    fn is_use(&self, expression: &Expr) -> bool {
        matches!(expression, Expr::Path(path) if path.path.is_ident(&self.name))
    }
}

impl VisitMut for Uses {
    fn visit_block_mut(&mut self, block: &mut Block) {
        self.nested += 1;
        visit_mut::visit_block_mut(self, block);
        self.nested -= 1;
    }

    fn visit_expr_closure_mut(&mut self, closure: &mut ExprClosure) {
        self.nested += 1;
        visit_mut::visit_expr_closure_mut(self, closure);
        self.nested -= 1;
    }

    fn visit_macro_mut(&mut self, call: &mut Macro) {
        // What a macro does with the variable is unknown.
        if call.tokens.to_string().contains(&self.name.to_string()) {
            self.all += 1;
        }
    }

    fn visit_expr_mut(&mut self, expression: &mut Expr) {
        if self.is_use(expression) {
            self.all += 1;
            if let Some(replacement) = &self.replacement {
                *expression = replacement.clone();
            }
            return;
        }
        if let Expr::Binary(binary) = expression {
            let sum = matches!(binary.op, BinOp::Add(_) | BinOp::Sub(_));
            let update = matches!(binary.op, BinOp::AddAssign(_) | BinOp::SubAssign(_));
            if self.nested == 0 {
                self.added += usize::from(sum && self.is_use(&binary.left));
                self.added += usize::from((sum || update) && self.is_use(&binary.right));
            }
        }
        visit_mut::visit_expr_mut(self, expression);
    }
}

/// The factors of a product that is no constant, and whether a sign stands before it.
fn product(expression: &Expr) -> Option<(&Expr, &Expr, bool)> {
    match expression {
        // `x.powi(2)` stands for C's `x * x`.
        Expr::MethodCall(call)
            if call.method == "powi"
                && matches!(call.args.first(), Some(Expr::Lit(ExprLit { lit: Lit::Int(power), .. }))
                    if power.base10_digits() == "2") =>
        {
            Some((&call.receiver, &call.receiver, false))
        }
        Expr::Paren(inner) => product(&inner.expr),
        Expr::Group(inner) => product(&inner.expr),
        Expr::Unary(unary) if matches!(unary.op, UnOp::Neg(_)) => {
            // `-a * b` parses as `(-a) * b`, so this is `-(a * b)`.
            product(&unary.expr).map(|(a, b, negative)| (a, b, !negative))
        }
        Expr::Binary(ExprBinary {
            left,
            op: BinOp::Mul(_),
            right,
            ..
        }) if !(is_constant(left) && is_constant(right)) => Some((left, right, false)),
        _ => None,
    }
}

/// `values.map(|value| a * b).sum()`, which stands for a loop with `s += a * b`.
fn fold(sum: &ExprMethodCall) -> Option<Expr> {
    let Expr::MethodCall(map) = &*sum.receiver else {
        return None;
    };
    let (true, true, Some(Expr::Closure(closure))) =
        (sum.method == "sum", map.method == "map", map.args.first())
    else {
        return None;
    };
    let (a, b, false) = product(&closure.body)? else {
        return None;
    };
    let (values, inputs, moves) = (&map.receiver, &closure.inputs, &closure.capture);
    if in_blocks(values) {
        let (size, least) = block_size(values);
        return Some(parse_quote!(
            ::numeric::contraction::add_in_blocks(#values, #size, #least, #moves |#inputs| (#a, #b))
        ));
    }
    Some(parse_quote!(
        #values.map(#moves |#inputs| (#a, #b))
            .fold(::numeric::contraction::Contract::ZERO, |sum, (a, b)| {
                ::numeric::contraction::plus_product(sum, a, b)
            })
    ))
}

fn is_constant(expression: &Expr) -> bool {
    match expression {
        Expr::Lit(_) => true,
        Expr::Paren(inner) => is_constant(&inner.expr),
        Expr::Group(inner) => is_constant(&inner.expr),
        Expr::Unary(unary) => matches!(unary.op, UnOp::Neg(_)) && is_constant(&unary.expr),
        Expr::Binary(binary) => is_constant(&binary.left) && is_constant(&binary.right),
        Expr::Path(path) => path.path.segments.last().is_some_and(|segment| {
            let name = segment.ident.to_string();
            name.len() > 1 && !name.contains(|letter: char| letter.is_lowercase())
        }),
        _ => false,
    }
}

fn fuse(binary: &ExprBinary) -> Option<Expr> {
    let (left, right) = (&binary.left, &binary.right);
    let (subtract, assign) = match binary.op {
        BinOp::Add(_) => (false, false),
        BinOp::Sub(_) => (true, false),
        BinOp::AddAssign(_) => (false, true),
        BinOp::SubAssign(_) => (true, true),
        _ => return None,
    };
    if !assign && let Some((a, b, negative)) = product(left) {
        return Some(match (negative, subtract) {
            (false, false) => parse_quote!(::numeric::contraction::product_plus(#a, #b, #right)),
            (false, true) => parse_quote!(::numeric::contraction::product_minus(#a, #b, #right)),
            (true, false) => parse_quote!(::numeric::contraction::minus_product(#right, #a, #b)),
            (true, true) => {
                parse_quote!(::numeric::contraction::minus_product_minus(#a, #b, #right))
            }
        });
    }
    let (a, b, negative) = product(right)?;
    let sum: Expr = if negative == subtract {
        parse_quote!(::numeric::contraction::plus_product(#left, #a, #b))
    } else {
        parse_quote!(::numeric::contraction::minus_product(#left, #a, #b))
    };
    Some(if assign {
        parse_quote!(#left = #sum)
    } else {
        sum
    })
}
