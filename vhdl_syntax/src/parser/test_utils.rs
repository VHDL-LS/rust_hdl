// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this file,
// You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c)  2025, Lukas Scheller lukasscheller@icloud.com

use crate::parser::error::{display_errors, SyntaxErr};
use crate::parser::{parse_syntax_with_standard, Parser};
use crate::standard::VHDLStandard;
use crate::syntax::node::{SyntaxElement, SyntaxNode};
use crate::syntax::validate::error::Validation;

/// Returns the AST text for snapshot assertions.
pub fn to_test_text<T>(func: impl FnOnce(&mut Parser) -> T, input: &str) -> String {
    to_test_text_with_standard(VHDLStandard::default(), func, input)
}

/// Returns the AST text for snapshot assertions, tokenizing and parsing under `standard`.
pub fn to_test_text_with_standard<T>(
    standard: VHDLStandard,
    func: impl FnOnce(&mut Parser) -> T,
    input: &str,
) -> String {
    let (entity, diagnostics) = parse_syntax_with_standard(standard, input, func);
    assert!(
        diagnostics.is_empty(),
        "got diagnostics:\n{}",
        display_errors(&diagnostics)
    );
    if let Err(err) = entity.validate() {
        println!("Parser <-> AST validation failed: {err}");
        for item in err.items() {
            match item {
                Validation::Missing(missing) => println!(
                    "  missing {:?} in {:?}",
                    missing.kind(),
                    missing.parent().kind()
                ),
                Validation::Extraneous(SyntaxElement::Node(node)) => {
                    println!("  extraneous node {:?}", node.kind())
                }
                Validation::Extraneous(SyntaxElement::Token(token)) => {
                    println!("  extraneous token {:?}", token.kind())
                }
            }
        }
        panic!();
    }
    entity.test_text()
}

pub fn to_test_text_2019<T>(func: impl FnOnce(&mut Parser) -> T, input: &str) -> String {
    to_test_text_with_standard(VHDLStandard::VHDL2019, func, input)
}

pub fn diagnostics_test_text(
    diags: &[SyntaxErr],
    source: &crate::syntax::node::SyntaxNode,
) -> String {
    use crate::fmt::encoding::Utf8Encoder;
    use crate::text::{char_encoding::Utf8, source_loc::SourceLocConverter};
    use std::fmt::Write;

    let conv = SourceLocConverter::new::<Utf8Encoder, Utf8>(source).expect("Expected valid UTF-8");
    let mut out = String::new();
    for d in diags {
        let s = conv.source_loc(d.span().start);
        let e = conv.source_loc(d.span().end);
        if s == e {
            writeln!(out, "{}:{} {}", s.line + 1, s.col + 1, d.err())
        } else {
            writeln!(
                out,
                "{}:{}..{}:{} {}",
                s.line + 1,
                s.col + 1,
                e.line + 1,
                e.col + 1,
                d.err()
            )
        }
        .unwrap();
    }
    out
}

pub fn render_recovery(code: &str, tree: &SyntaxNode, diags: &[SyntaxErr]) -> String {
    format!(
        "== source ==\n{code}\n\n== tree ==\n{}\n== diagnostics ==\n{}",
        tree.test_text(),
        diagnostics_test_text(diags, tree),
    )
}

macro_rules! assert_recovery_snapshot {
    ($code:expr, $parser:expr $(,)?) => {
        assert_recovery_snapshot!($crate::standard::VHDLStandard::default(), $code, $parser)
    };
    ($standard:expr, $code:expr, $parser:expr $(,)?) => {{
        let code = $code;
        let (tree, diags) = $crate::parser::parse_syntax_with_standard($standard, code, $parser);
        insta::assert_snapshot!($crate::parser::test_utils::render_recovery(
            code, &tree, &diags
        ));
    }};
}
