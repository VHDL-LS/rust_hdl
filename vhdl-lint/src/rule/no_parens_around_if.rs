use vhdl_syntax::syntax::{
    valid_nodes::{ValidConditionalExpression, ValidExpression},
    validate::valid_node::Valid,
    ExpressionSyntax, IfStatementSyntax, ParenthesizedExpressionOrAggregateSyntax,
};

use crate::{
    error_code::{Category, ErrorCode},
    fix::Fix,
    rule::{AstRule, Documented},
};

/// Checks that the conditions of an `if` statement have no parenthesis.
///
/// # Non-compliant example
///
/// ```vhdl,sequential-statement,non-compliant
/// if (condition) then
///     foo <= bar;
/// end if;
/// ```
///
/// # Compliant example
///
/// ```vhdl,sequential-statement,compliant
/// if condition then
///     foo <= bar;
/// end if;
/// ```
#[derive(Documented)]
pub struct NoParensAroundIf;

fn emit_redundant_parens(
    condition: &Valid<ParenthesizedExpressionOrAggregateSyntax>,
    ctx: &mut super::AstRuleCtx,
    name: &str,
) {
    let Some(assoc_list) = condition.element_association_list() else {
        return;
    };
    let mut associations = assoc_list.element_associations();
    let Some(association) = associations.next() else {
        return;
    };
    if associations.next().is_some() {
        return;
    }
    if association.element_choices().is_some() {
        return;
    }
    // `if (a when b else c) then` requires the parentheses
    if matches!(
        association.conditional_expression().alternative(),
        ValidConditionalExpression::WhenElseExpression(_)
    ) {
        return;
    }
    let edits = ctx.edits();
    ctx.push(
        condition.text_range(),
        format!("unnecessary parentheses around '{name}' condition"),
    )
    .with_fix(Fix::safe_edits(
        "remove these parentheses",
        vec![
            edits.delete(&condition.left_par_token()),
            edits.delete(&condition.right_par_token()),
        ],
    ));
}

fn as_paren_expression(
    condition: &Valid<ExpressionSyntax>,
) -> Option<Valid<ParenthesizedExpressionOrAggregateSyntax>> {
    match condition.alternative() {
        ValidExpression::ParenthesizedExpressionOrAggregate(expr) => Some(expr),
        _ => None,
    }
}

impl AstRule for NoParensAroundIf {
    type Node = IfStatementSyntax;

    const CODE: ErrorCode = ErrorCode::new(Category::Idiom, 1);

    const DEFAULT_ENABLED: bool = false;

    fn check(&self, node: &Valid<Self::Node>, ctx: &mut super::AstRuleCtx) {
        if let Some(condition) = as_paren_expression(&node.if_statement_preamble().condition()) {
            emit_redundant_parens(&condition, ctx, "if");
        };

        for elsif in node.if_statement_elsifs() {
            let Some(condition) = as_paren_expression(&elsif.condition()) else {
                continue;
            };
            emit_redundant_parens(&condition, ctx, "elsif");
        }
    }
}

#[cfg(test)]
mod tests {
    use annotate_snippets::Renderer;
    use insta::assert_snapshot;
    use vhdl_syntax::standard::VHDLStandard;

    use crate::{
        diagnostic::render_diagnostics,
        parse_and_analyze_file,
        rule::{no_parens_around_if::NoParensAroundIf, registry::ActiveRules},
        AnalysisResult, File, FileId, FileSettings, FileStore,
    };

    // TODO: generalize the lint and assert_no_diagnostics function once more rules want tests.

    fn lint(expr: &str) -> String {
        let file = format!(
            "\
        architecture a of e is
            procedure foo is
            begin
            {expr}
            end;
        begin
        end;
        "
        );
        let mut files = FileStore::new();
        let id = files.insert(
            "<inline>",
            file.as_bytes().to_vec(),
            FileSettings::default(),
        );
        let diagnostics =
            parse_and_analyze_file(files.get(id), id, &ActiveRules::single(&NoParensAroundIf))
                .into_diagnostics();
        let rendered = render_diagnostics(&diagnostics, &files).collect::<Vec<_>>();
        let renderer = Renderer::plain().anonymized_snippet_line_numbers(true);
        renderer.render(&rendered)
    }

    fn assert_no_diagnostics(expr: &str) {
        assert_no_diagnostics_with(expr, FileSettings::default());
    }

    fn assert_no_diagnostics_with(expr: &str, settings: FileSettings) {
        let file = format!(
            "\
            architecture a of e is
                procedure foo is
                begin
                {expr}
                end;
            begin
            end;
        "
        );
        let id = FileId(0);
        let file = File::new("<inline>", file.into_bytes(), settings);
        match parse_and_analyze_file(&file, id, &ActiveRules::single(&NoParensAroundIf)) {
            AnalysisResult::Lints(diagnostics) => assert!(
                diagnostics.is_empty(),
                "Unexpectedly got lints: {:#?}",
                diagnostics
            ),
            AnalysisResult::SyntaxErrs(diagnostics) => assert!(
                diagnostics.is_empty(),
                "Unexpectedly got syntax errors: {:#?}",
                diagnostics
            ),
        };
    }

    #[test]
    fn if_statement_without_parenthesis() {
        assert_no_diagnostics(
            "\
if condition then
    foo <= bar;
end if;
        ",
        )
    }

    #[test]
    fn parentheses_that_are_not_a_single_positional_element_are_kept() {
        // An aggregate, and a named association, are not redundant parentheses
        assert_no_diagnostics("if (a, b) = c then end if;");
        assert_no_diagnostics("if (x => a) = c then end if;");
        // The parentheses only cover part of the condition
        assert_no_diagnostics("if (a) = b then end if;");
        assert_no_diagnostics("if a then elsif (b) and c then end if;");
    }

    #[test]
    fn parentheses_around_conditional_expression_are_kept() {
        let settings = FileSettings {
            standard: VHDLStandard::VHDL2019,
            ..FileSettings::default()
        };
        assert_no_diagnostics_with("if (a when b else c) then end if;", settings);
        assert_no_diagnostics_with("if a then elsif (a when b else c) then end if;", settings);
    }

    #[test]
    fn simple_if_statement() {
        assert_snapshot!(lint("
if (condition) then
    foo <= bar;
end if;
        "), @"
        warning[IDM001]: unnecessary parentheses around 'if' condition
          --> <inline>:5:4
           |
        LL | if (condition) then
           |    ^^^^^^^^^^^
           |
           = help: remove these parentheses
           |
        LL - if (condition) then
        LL + if condition then
           |
        ");
    }

    #[test]
    fn elsif_statement() {
        assert_snapshot!(lint("
if (condition) then
    foo <= bar;
elsif (other_condition) then
    foo <= baz;
end if;
        "), @"
        warning[IDM001]: unnecessary parentheses around 'if' condition
          --> <inline>:5:4
           |
        LL | if (condition) then
           |    ^^^^^^^^^^^
           |
           = help: remove these parentheses
           |
        LL - if (condition) then
        LL + if condition then
           |
        warning[IDM001]: unnecessary parentheses around 'elsif' condition
          --> <inline>:7:7
           |
        LL | elsif (other_condition) then
           |       ^^^^^^^^^^^^^^^^^
           = help: remove these parentheses
           |
        LL - elsif (other_condition) then
        LL + elsif other_condition then
           |
        ");

        assert_snapshot!(lint("
if (condition) then
    foo <= bar;
elsif (other_condition) then
    foo <= baz;
elsif (third_condition) then
    foo <= foobar;
end if;
        "), @"
        warning[IDM001]: unnecessary parentheses around 'if' condition
          --> <inline>:5:4
           |
        LL | if (condition) then
           |    ^^^^^^^^^^^
           |
           = help: remove these parentheses
           |
        LL - if (condition) then
        LL + if condition then
           |
        warning[IDM001]: unnecessary parentheses around 'elsif' condition
          --> <inline>:7:7
           |
        LL | elsif (other_condition) then
           |       ^^^^^^^^^^^^^^^^^
           = help: remove these parentheses
           |
        LL - elsif (other_condition) then
        LL + elsif other_condition then
           |
        warning[IDM001]: unnecessary parentheses around 'elsif' condition
          --> <inline>:9:7
           |
        LL | elsif (third_condition) then
           |       ^^^^^^^^^^^^^^^^^
           = help: remove these parentheses
           |
        LL - elsif (third_condition) then
        LL + elsif third_condition then
           |
        ");
    }
}
