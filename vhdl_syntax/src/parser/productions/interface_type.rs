// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this file,
// You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c)  2026, Lukas Scheller lukasscheller@icloud.com

/// Parsing of interface types and (VHDL-2019) unspecified types (LRM §6.5.2, §6.5.3)
use crate::parser::marker::Precede;
use crate::parser::Parser;
use crate::standard::VHDLStandard::VHDL2019;
use crate::syntax::node_kind::NodeKind::*;
use crate::tokens::Keyword as Kw;
use crate::tokens::TokenKind::*;

impl Parser {
    pub(crate) fn interface_type_declaration(&mut self) {
        self.node(InterfaceTypeDeclaration, |p| {
            p.expect_kw(Kw::Type);
            p.identifier();
            p.opt_interface_type_definition();
        });
    }

    fn opt_interface_type_definition(&mut self) {
        if self.standard() >= VHDL2019 && self.next_is(Keyword(Kw::Is)) {
            self.node(InterfaceTypeDefinition, |p| {
                p.skip(); // Kw::Is
                p.incomplete_type_definition();
            });
        }
    }

    /// `InterfaceTypeIndication`, and the structurally identical `IncompleteSubtypeIndication`
    pub(crate) fn interface_type_indication(&mut self) {
        if self.standard() >= VHDL2019 && self.next_is(Keyword(Kw::Type)) {
            self.unspecified_type_indication();
        } else {
            self.subtype_indication();
        }
    }

    fn unspecified_type_indication(&mut self) {
        self.node(UnspecifiedTypeIndication, |p| {
            p.expect_tokens([Keyword(Kw::Type), Keyword(Kw::Is)]);
            p.incomplete_type_definition();
        });
    }

    fn incomplete_type_definition(&mut self) {
        match_next_token!(self,
            Keyword(Kw::Private) => {
                self.skip_into_node(PrivateIncompleteTypeDefinition);
            },
            BOX => {
                self.skip_into_node(ScalarIncompleteTypeDefinition);
            },
            LeftPar => {
                self.node(DiscreteIncompleteTypeDefinition, |p| {
                    p.expect_tokens([LeftPar, BOX, RightPar]);
                });
            },
            Keyword(Kw::Range) => self.integer_or_floating_incomplete_type_definition(),
            Keyword(Kw::Units) => {
                self.node(PhysicalIncompleteTypeDefinition, |p| {
                    p.expect_tokens([Keyword(Kw::Units), BOX]);
                });
            },
            Keyword(Kw::Array) => self.array_incomplete_type_definition(),
            Keyword(Kw::Access) => {
                self.node(AccessIncompleteTypeDefinition, |p| {
                    p.expect_kw(Kw::Access);
                    p.interface_type_indication();
                });
            },
            Keyword(Kw::File) => self.file_incomplete_type_definition(),
        );
    }

    fn integer_or_floating_incomplete_type_definition(&mut self) {
        if self.next_nth_is(Dot, 2) {
            self.node(FloatingIncompleteTypeDefinition, |p| {
                p.expect_kw(Kw::Range);
                p.node(LhsBox, |p| p.expect_token(BOX));
                p.expect_token(Dot);
                p.node(RhsBox, |p| p.expect_token(BOX));
            });
        } else {
            self.node(IntegerIncompleteTypeDefinition, |p| {
                p.expect_tokens([Keyword(Kw::Range), BOX]);
            });
        }
    }

    fn array_incomplete_type_definition(&mut self) {
        self.node(ArrayIncompleteTypeDefinition, |p| {
            p.expect_tokens([Keyword(Kw::Array), LeftPar]);
            p.separated_list(
                ArrayIndexIncompleteTypeList,
                Parser::array_index_incomplete_type,
                Comma,
            );
            p.expect_tokens([RightPar, Keyword(Kw::Of)]);
            p.interface_type_indication();
        });
    }

    fn array_index_incomplete_type(&mut self) {
        match self.peek_token() {
            Keyword(Kw::Type) => self.unspecified_type_indication(),
            Identifier | StringLiteral | CharacterLiteral | LtLt => {
                // Only `range <>` after the name distinguishes an index subtype definition
                // from a discrete range.
                let name = self.callable_name();
                if self.next_is(Keyword(Kw::Range)) && self.next_nth_is(BOX, 1) {
                    let subtype = name.precede(self, IndexSubtypeDefinition);
                    self.skip_n(2);
                    subtype.complete(self);
                } else {
                    self.continue_discrete_range_after_name(name);
                }
            }
            _ => self.discrete_range(),
        }
    }

    fn file_incomplete_type_definition(&mut self) {
        self.node(FileIncompleteTypeDefinition, |p| {
            p.expect_tokens([Keyword(Kw::File), Keyword(Kw::Of)]);
            if p.next_is(Keyword(Kw::Type)) {
                p.unspecified_type_indication();
            } else {
                p.type_mark();
            }
        });
    }
}

#[cfg(test)]
mod tests {
    use crate::parser::test_utils::to_test_text_2019;
    use crate::parser::Parser;
    use crate::standard::VHDLStandard::{VHDL2008, VHDL2019};

    #[test]
    fn simple_incomplete_type_definitions() {
        for (name, input) in [
            ("private", "private"),
            ("scalar", "<>"),
            ("discrete", "(<>)"),
            ("integer", "range <>"),
            ("physical", "units <>"),
            ("floating", "range <>.<>"),
        ] {
            insta::assert_snapshot!(
                format!("incomplete_type_definition_{name}"),
                to_test_text_2019(Parser::incomplete_type_definition, input)
            );
        }
    }

    #[test]
    fn access_incomplete_type_definition() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::incomplete_type_definition,
            "access integer"
        ));
        insta::assert_snapshot!(to_test_text_2019(
            Parser::incomplete_type_definition,
            "access type is private"
        ));
    }

    #[test]
    fn file_incomplete_type_definition() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::incomplete_type_definition,
            "file of string"
        ));
        insta::assert_snapshot!(to_test_text_2019(
            Parser::incomplete_type_definition,
            "file of type is private"
        ));
    }

    #[test]
    fn array_incomplete_type_definition() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::incomplete_type_definition,
            "array (natural range <>, type is (<>)) of type is private"
        ));
        insta::assert_snapshot!(to_test_text_2019(
            Parser::incomplete_type_definition,
            "array (index_type) of element_type"
        ));
        insta::assert_snapshot!(to_test_text_2019(
            Parser::incomplete_type_definition,
            "array (0 to 7, a'low to b + 1, natural range 0 to 3) of bit"
        ));
    }

    #[test]
    fn array_incomplete_type_definition_with_lrm_index_constraint() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::incomplete_type_definition,
            "array ((0 to 7, 0 to 3)) of bit"
        ));
    }

    #[test]
    fn interface_type_declaration_with_definition() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::generic_clause,
            "\
generic (
    type plain_type;
    type element_type is private;
    type array_type is array (type is (<>)) of element_type
);"
        ));
    }

    #[test]
    fn interface_object_with_unspecified_type() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::interface_declaration,
            "signal a, b : in type is <> := 0"
        ));
    }

    #[test]
    fn external_name_with_unspecified_type() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::external_name,
            "<< signal dut.foo : type is private >>"
        ));
    }

    // MARK: Error recovery

    #[test]
    fn unspecified_type_requires_vhdl_2019() {
        assert_recovery_snapshot!(
            VHDL2008,
            "port (a : type is <>; b : bit);",
            Parser::port_clause
        );
    }

    #[test]
    fn interface_type_definition_requires_vhdl_2019() {
        assert_recovery_snapshot!(
            VHDL2008,
            "generic (type t is <>; b : bit);",
            Parser::generic_clause
        );
    }

    #[test]
    fn missing_incomplete_type_definition() {
        assert_recovery_snapshot!(
            VHDL2019,
            "generic (type t is; a : type is);",
            Parser::generic_clause
        );
    }

    #[test]
    fn missing_incomplete_type_definition_in_array_index() {
        assert_recovery_snapshot!(
            VHDL2019,
            "port (a : type is array (type is, type is <>) of bit; b : bit);",
            Parser::port_clause
        );
    }

    #[test]
    fn floating_incomplete_type_definition_missing_second_box() {
        assert_recovery_snapshot!(
            VHDL2019,
            "port (a : type is range <>.; b : bit);",
            Parser::port_clause
        );
    }

    #[test]
    fn array_incomplete_type_definition_with_call_as_index() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::incomplete_type_definition,
            "array (f(1)) of bit"
        ));
    }

    #[test]
    fn array_incomplete_type_definition_with_call_in_range() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::incomplete_type_definition,
            "array (f(1) to 3) of bit"
        ));
    }

    #[test]
    fn array_incomplete_type_definition_with_selected_call_in_range() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::incomplete_type_definition,
            "array (f(1).b to 3) of bit"
        ));
    }

    #[test]
    fn array_incomplete_type_definition_with_attribute_parameter_in_range() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::incomplete_type_definition,
            "array (a'length(1) to 3) of bit"
        ));
    }
}
