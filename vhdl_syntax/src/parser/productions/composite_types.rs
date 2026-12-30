// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this file,
// You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c)  2025, Lukas Scheller lukasscheller@icloud.com
/// Parsing of composite types (LRM §5.3)
use crate::parser::Parser;
use crate::standard::VHDLStandard::VHDL2019;
use crate::syntax::node_kind::NodeKind::*;
use crate::tokens::token_kind::Keyword as Kw;
use crate::tokens::TokenKind::*;

impl Parser {
    pub(crate) fn array_type_definition(&mut self) {
        let unknown = self.start_unknown();
        self.expect_kw(Kw::Array);
        let box_found = self.lookahead_skip_n(1, [BOX]).is_ok();
        let array_definition = if box_found {
            unknown.resolve(self, UnboundedArrayDefinition)
        } else {
            unknown.resolve(self, ConstrainedArrayDefinition)
        };

        if box_found {
            self.expect_token(LeftPar);
            self.separated_list(
                IndexSubtypeDefinitionList,
                Parser::index_subtype_definition,
                Comma,
            );
            self.expect_token(RightPar);
        } else {
            self.index_constraint();
        }
        self.expect_kw(Kw::Of);
        self.subtype_indication();
        array_definition.complete(self);
    }

    pub(crate) fn record_type_definition(&mut self) {
        self.node(RecordTypeDefinition, |p| {
            p.node(RecordTypeDefinitionPreamble, |p| {
                p.expect_kw(Kw::Record);
            });

            if p.standard() < VHDL2019 {
                p.element_declaration();
            }
            while p.next_is(Identifier) {
                p.element_declaration();
            }

            p.node(RecordTypeDefinitionEpilogue, |p| {
                p.expect_tokens([Keyword(Kw::End), Keyword(Kw::Record)]);
                p.opt_identifier();
            });
        });
    }

    pub(crate) fn element_declaration(&mut self) {
        self.node(ElementDeclaration, |p| {
            p.identifier_list();
            p.expect_token(Colon);
            p.subtype_indication();
            p.expect_token(SemiColon);
        });
    }

    pub(crate) fn index_subtype_definition(&mut self) {
        self.node(IndexSubtypeDefinition, |p| {
            p.type_mark();
            p.expect_tokens([Keyword(Kw::Range), BOX]);
        });
    }

    pub(crate) fn index_constraint(&mut self) {
        self.node(IndexConstraint, |p| {
            p.expect_token(LeftPar);
            p.separated_list(DiscreteRangeList, Parser::discrete_range, Comma);
            p.expect_token(RightPar);
        });
    }
}

#[cfg(test)]
mod tests {
    use crate::parser::test_utils::{to_test_text, to_test_text_2019};
    use crate::parser::Parser;
    use crate::standard::VHDLStandard::VHDL2008;

    #[test]
    fn array_type_declaration() {
        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "type int_arr_t is array (natural range <>) of integer;",
        ));

        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "type int_arr_2d_t is array (natural range <>, integer range <>) of positive;",
        ));
    }

    #[test]
    fn array_type_declaration_with_discrete_range() {
        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "type constrained_int_arr is array (0 to 1) of positive;",
        ));

        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "type constrained_int_arr_2d is array (10 downto 5, 'A' to 'B', enum_t'range) of bit;"
        ));
    }

    #[test]
    fn record_type_declaration() {
        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "type rec_t is record state: enum_t; end record;",
        ));

        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "type rec_t is record s1: bit; s2, s3: std_ulogic; end record;",
        ));
    }

    #[test]
    fn parse_array_type_definition_with_discrete_subtype_definition() {
        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "type foo is array (natural) of boolean;"
        ));
    }

    #[test]
    fn parse_array_type_definition_with_selected_name() {
        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "type foo is array (lib.pkg.foo) of boolean;"
        ));
    }

    #[test]
    fn parse_array_type_definition_with_range_attribute_name() {
        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "type foo is array (arr_t'range) of boolean;"
        ));
    }

    // MARK: Error recovery

    #[test]
    fn record_missing_end_record() {
        assert_recovery_snapshot!(
            "\
type pixel_t is record
  r : integer;
  g : integer;
  b : integer;",
            Parser::type_declaration
        );
    }

    #[test]
    #[ignore = "currently produces many spurious errors, likely due to name after `integer` parsing as subtype_indication."]
    fn record_element_missing_semicolon() {
        assert_recovery_snapshot!(
            "\
type pixel_t is record
  r : integer
  g : integer;
  b : integer;
end record;",
            Parser::type_declaration
        );
    }

    #[test]
    fn array_missing_of() {
        assert_recovery_snapshot!(
            "type mem_t is array (0 to 255) integer;",
            Parser::type_declaration
        );
    }

    #[test]
    fn empty_record() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::type_declaration,
            "type r is record end record;"
        ));
        assert_recovery_snapshot!(
            VHDL2008,
            "type r is record end record;",
            Parser::type_declaration
        );
    }

    #[test]
    fn array_type_declaration_with_constrained_index() {
        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "type t is array (natural range 0 to 3) of bit;"
        ));
    }
}
