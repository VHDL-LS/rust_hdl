// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this file,
// You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c)  2025, Lukas Scheller lukasscheller@icloud.com

use crate::parser::marker::CompletedMarker;
use crate::parser::marker::Precede;
use crate::parser::Parser;
use crate::syntax::NodeKind;
use crate::syntax::NodeKind::*;
use crate::tokens::Keyword as Kw;
use crate::tokens::TokenKind::*;

fn is_start_of_name(parser: &Parser) -> bool {
    parser.next_is_one_of([LtLt, Identifier, StringLiteral, CharacterLiteral])
}

impl Parser {
    fn resolution_indication(&mut self) {
        if self.next_is(LeftPar) {
            self.node(ParenthesizedElementResolution, |p| {
                p.skip();
                p.element_resolution();
                p.expect_token(RightPar);
            });
        } else {
            self.node(NameResolutionIndication, |p| {
                p.name();
            });
        }
    }

    pub(crate) fn element_resolution(&mut self) {
        self.node(ElementResolutionResolutionIndication, |p| {
            if p.next_is(Identifier)
                && (matches!(
                    p.peek_nth_token(1),
                    LtLt | Identifier | StringLiteral | CharacterLiteral | LeftPar
                ))
            {
                p.node(RecordResolutionElementResolution, |p| {
                    p.record_resolution();
                });
            } else {
                p.resolution_indication();
            }
        });
    }

    pub(crate) fn record_element_resolution(&mut self) {
        self.node(RecordElementResolution, |p| {
            p.identifier();
            p.resolution_indication();
        });
    }

    pub(crate) fn record_resolution(&mut self) {
        self.separated_list(RecordResolution, Parser::record_element_resolution, Comma);
    }

    pub(crate) fn opt_constraint(&mut self) {
        if self.next_is(Keyword(Kw::Range)) {
            self.range_constraint();
        } else if self.next_is(LeftPar) {
            self.element_constraint();
        }
    }

    pub(crate) fn record_element_constraint(&mut self) {
        self.node(NodeKind::RecordElementConstraint, |p| {
            p.identifier();
            p.element_constraint();
        });
    }

    pub(crate) fn opt_array_element_constraint(&mut self) {
        if self.next_is(LeftPar) {
            self.element_constraint();
        }
    }

    /// Distinguishes `rec(a(1 to 2), b(open))` from `arr(f(1) to 3)` and `arr(f(1), 0 to 3)`.
    ///
    /// `arr(f(1))` is ambiguous since VHDL-2019, where `f(1)` can be a range. It is parsed as a
    /// record constraint, unless an element constraint follows as in `arr(f(1))(7 downto 0)`.
    fn next_is_record_constraint_list(&mut self) -> bool {
        let mut offset = 0;
        loop {
            if !self.next_nth_is(Identifier, offset) || !self.next_nth_is(LeftPar, offset + 1) {
                return false;
            }
            offset += 1;
            while self.next_nth_is(LeftPar, offset) {
                let Ok((_, index)) = self.lookahead_skip_n(offset + 1, [RightPar]) else {
                    return false;
                };
                offset = index - self.token_index() + 1;
            }
            match self.peek_nth_token(offset) {
                Comma => offset += 1,
                RightPar => return !self.next_nth_is(LeftPar, offset + 1),
                _ => return false,
            }
        }
    }

    pub(crate) fn range_after_expression(&mut self, expr: impl Precede) {
        if self.next_is_one_of([Keyword(Kw::To), Keyword(Kw::Downto)]) {
            let simple_range = expr.precede(self, NodeKind::SimpleRange);
            self.skip(); // to | downto
            self.expression();
            simple_range.complete(self);
        }
    }

    pub(crate) fn range(&mut self) {
        let expr = self.expression();
        self.range_after_expression(expr);
    }

    pub(crate) fn element_constraint(&mut self) -> CompletedMarker {
        let unknown = self.start_unknown();
        self.expect_token(LeftPar);
        if self.next_is_record_constraint_list() {
            self.separated_list(
                NodeKind::RecordConstraintList,
                Parser::record_element_constraint,
                Comma,
            );
            let constraint = unknown.resolve(self, NodeKind::RecordConstraint);
            self.expect_token(RightPar);
            constraint.complete(self)
        } else if self.next_is(Keyword(Kw::Open)) {
            self.skip(); // 'open'
            self.expect_token(RightPar);
            self.opt_array_element_constraint();
            unknown.complete(self, OpenArrayConstraint)
        } else {
            self.separated_list(NodeKind::DiscreteRangeList, Parser::discrete_range, Comma);
            self.expect_token(RightPar);
            let constraint = unknown.complete(self, NodeKind::IndexConstraint);
            self.opt_array_element_constraint();
            constraint
                .precede(self, NodeKind::RegularArrayConstraint)
                .complete(self)
        }
    }

    pub(crate) fn subtype_indication(&mut self) {
        self.node(SubtypeIndication, |p| {
            if p.next_is(LeftPar) {
                p.resolution_indication();
                p.type_mark();
            } else {
                // Bare-name `resolution_indication` is only detectable when a
                // second name follows. Parse the first name,
                // and if another name follows wrap the first retroactively as a
                // `NameResolutionIndication`.
                let name = p.type_mark();
                if is_start_of_name(p) {
                    name.precede(p, NameResolutionIndication).complete(p);
                    p.type_mark();
                }
            }
            p.opt_constraint();
        });
    }

    pub(crate) fn range_constraint(&mut self) {
        self.node(RangeConstraint, |p| {
            p.expect_kw(Kw::Range);
            p.range();
        });
    }
}

#[cfg(test)]
mod tests {
    use crate::parser::{
        test_utils::{to_test_text, to_test_text_2019},
        Parser,
    };

    #[test]
    fn parse_subtype_indication_without_constraint() {
        insta::assert_snapshot!(to_test_text(Parser::subtype_indication, "std_logic"));
    }

    #[test]
    fn parse_subtype_indication_with_resolution_function() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "resolve std_logic"
        ));
    }

    #[test]
    fn parse_subtype_indication_with_array_element_resolution_function() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "(resolve) integer_vector"
        ));
    }

    #[test]
    fn parse_subtype_indication_with_nested_array_element_resolution_function() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "((resolved)) unresolved_slv_array"
        ));
    }

    #[test]
    fn parse_subtype_indication_with_record_element_resolution_function() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "(elem resolve) rec_t"
        ));
    }

    #[test]
    fn parse_subtype_indication_with_record_element_resolution_function_many() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "(elem1 (resolve1), elem2 resolve2, elem3 (sub_elem sub_resolve)) rec_t"
        ));
    }

    #[test]
    fn parse_subtype_indication_with_resolution_function_selected_name() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "lib.foo.resolve std_logic"
        ));
    }

    #[test]
    fn parse_subtype_indication_without_selected_name() {
        insta::assert_snapshot!(to_test_text(Parser::subtype_indication, "lib.foo.bar"));
    }

    #[test]
    fn parse_subtype_indication_with_range() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "integer range 0 to 2-1"
        ));
    }

    #[test]
    fn parse_subtype_indication_with_range_attribute() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "integer range lib.foo.bar'range"
        ));
    }

    #[test]
    fn parse_subtype_indication_with_array_constraint_range() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "integer_vector(2-1 downto 0)"
        ));
    }

    #[test]
    fn parse_subtype_indication_with_array_constraint_discrete() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "integer_vector(lib.foo.bar)"
        ));
    }

    #[test]
    fn parse_subtype_indication_with_array_constraint_attribute() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "integer_vector(lib.pkg.bar'range)"
        ));
    }

    #[test]
    fn parse_subtype_indication_with_array_constraint_open() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "integer_vector(open)"
        ));
    }

    #[test]
    fn parse_subtype_indication_with_multi_dim_array_constraints() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "integer_vector(2-1 downto 0, 11 to 14)"
        ));
    }

    #[test]
    fn parse_subtype_indication_with_array_element_constraint() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "integer_vector(2-1 downto 0, 11 to 14)(foo to bar)"
        ));
    }

    #[test]
    fn parse_subtype_indication_with_record_constraint() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "axi_m2s_t(tdata(2-1 downto 0), tuser(3 to 5))"
        ));
    }

    #[test]
    fn test_subtype_indication_with_subtype_attribute() {
        insta::assert_snapshot!(to_test_text(Parser::subtype_indication, "obj'subtype"));
    }

    #[test]
    fn resolved_subtype_indication_with_array_constraint() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "resolved slv(7 downto 0)"
        ));
    }

    #[test]
    fn element_resolved_subtype_indication_with_array_constraint() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "(resolved) slv(7 downto 0)"
        ));
    }

    #[test]
    fn resolved_subtype_indication_with_array_element_constraint() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "resolved arr(0 to 1)(3 downto 0)"
        ));
    }

    #[test]
    fn resolved_subtype_indication_with_open_array_constraint() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "resolved arr(open)(3 downto 0)"
        ));
    }

    #[test]
    fn resolved_subtype_indication_with_record_constraint() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "resolved rec(a(1 to 2), b(3 downto 0))"
        ));
    }

    #[test]
    fn resolved_subtype_indication_with_call_in_array_constraint() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "resolved arr(f(1) to 3)"
        ));
    }

    #[test]
    fn subtype_indication_with_call_as_range_and_element_constraint() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::subtype_indication,
            "arr(f(1))(7 downto 0)"
        ));
    }

    #[test]
    fn record_constraint_with_call_as_range_and_element_constraint() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::subtype_indication,
            "rec(a(f(1))(7 downto 0), b(1 to 2))"
        ));
    }

    #[test]
    fn resolved_subtype_indication_with_constrained_subtype_attribute() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_indication,
            "resolved a'subtype(1 to 3)"
        ));
    }

    #[test]
    fn resolved_subtype_indication_with_index_attribute() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::subtype_indication,
            "resolved a'index(1)"
        ));
    }

    #[test]
    fn resolved_subtype_indication_with_constrained_subtype_attribute_2019() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::subtype_indication,
            "resolved a'subtype(1 to 3)"
        ));
    }

    // Only `'index` takes a parameter in a type mark. After any other attribute, including
    // unknown ones, parentheses are a constraint.
    #[test]
    fn resolved_subtype_indication_with_misspelled_index_attribute() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::subtype_indication,
            "resolved a'idnex(1)"
        ));
    }
}
