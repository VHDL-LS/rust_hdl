// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this file,
// You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c)  2025, Lukas Scheller lukasscheller@icloud.com

use crate::parser::marker::{CompletedMarker, Precede};
use crate::parser::Parser;
use crate::standard::VHDLStandard::VHDL2019;
use crate::syntax::node_kind::NodeKind::*;
use crate::syntax::{
    AstNode, ProtectedTypeBodyDeclarativeItemSyntax, ProtectedTypeDeclarativeItemSyntax,
};
use crate::tokens::Keyword as Kw;
use crate::tokens::TokenKind::*;

impl Parser {
    pub(crate) fn type_declaration(&mut self) -> CompletedMarker {
        let unknown = self.start_unknown();
        self.expect_kw(Kw::Type);
        self.identifier();
        if self.opt_token(SemiColon) {
            return unknown.complete(self, IncompleteTypeDeclaration);
        }
        let marker = unknown.resolve(self, FullTypeDeclaration);
        self.expect_kw(Kw::Is);
        self.type_definition();
        self.expect_token(SemiColon);
        marker.complete(self)
    }

    pub(crate) fn type_definition(&mut self) {
        if self.standard() >= VHDL2019 && self.next_is(Keyword(Kw::New)) {
            self.protected_type_instantiation_definition();
            return;
        }
        match_next_token!(self,
            Keyword(Kw::Range) => self.numeric_type_definition(),
            Keyword(Kw::Access) => {
                self.node(AccessTypeDefinition, |p| {
                    p.skip();
                    p.subtype_indication();
                    if p.standard >= VHDL2019 {
                        p.opt_generic_map_aspect();
                    }
                });
            },
            Keyword(Kw::Protected) => self.protected_type_definition(),
            Keyword(Kw::File) => self.file_type_definition(),
            Keyword(Kw::Array) => self.array_type_definition(),
            Keyword(Kw::Record) => self.record_type_definition(),
            LeftPar => self.enumeration_type_definition()
        )
    }

    pub(crate) fn protected_type_definition(&mut self) {
        let is_body =
            self.next_is(Keyword(Kw::Protected)) && self.next_nth_is(Keyword(Kw::Body), 1);
        let (definition, preamble, epilogue) = if is_body {
            (
                ProtectedTypeBody,
                ProtectedTypeBodyPreamble,
                ProtectedTypeBodyEpilogue,
            )
        } else {
            (
                ProtectedTypeDeclaration,
                ProtectedPreamble,
                ProtectedTypeDeclarationEpilogue,
            )
        };
        self.node(definition, |p| {
            p.node(preamble, |p| {
                if is_body {
                    p.expect_tokens([Keyword(Kw::Protected), Keyword(Kw::Body)]);
                } else {
                    p.expect_kw(Kw::Protected);
                }
            });
            if is_body {
                p.protected_type_body_declarative_part();
            } else {
                p.protected_type_header();
                p.protected_type_declarative_part();
            }
            p.node(epilogue, |p| {
                p.expect_tokens([Keyword(Kw::End), Keyword(Kw::Protected)]);
                if is_body {
                    p.expect_token(Keyword(Kw::Body));
                }
                p.opt_identifier();
            });
        });
    }

    pub(crate) fn protected_type_instantiation_definition(&mut self) {
        self.node(ProtectedTypeInstantiationDefinition, |p| {
            p.expect_kw(Kw::New);
            p.subtype_indication();
            p.opt_generic_map_aspect();
        });
    }

    pub(crate) fn protected_type_header(&mut self) {
        if self.standard < VHDL2019 {
            return;
        }
        self.node(ProtectedTypeHeader, |p| {
            if p.next_is(Keyword(Kw::Generic)) {
                p.generic_clause();
                if p.next_is(Keyword(Kw::Generic)) {
                    p.node(GenericMap, |p| {
                        p.opt_generic_map_aspect();
                        p.expect_token(SemiColon);
                    });
                }
            }
        });
    }

    pub(crate) fn protected_type_declarative_part(&mut self) {
        self.declarations(
            ProtectedTypeDeclarativePart,
            ProtectedTypeDeclarativeItemSyntax::META,
        );
    }

    pub(crate) fn protected_type_body_declarative_part(&mut self) {
        self.declarations(
            ProtectedTypeBodyDeclarativePart,
            ProtectedTypeBodyDeclarativeItemSyntax::META,
        );
    }

    pub(crate) fn file_type_definition(&mut self) {
        self.node(FileTypeDefinition, |p| {
            p.expect_tokens([Keyword(Kw::File), Keyword(Kw::Of)]);
            p.type_mark();
        });
    }

    pub(crate) fn subtype_declaration(&mut self) -> CompletedMarker {
        self.node(SubtypeDeclaration, |p| {
            p.expect_kw(Kw::Subtype);
            p.identifier();
            p.expect_kw(Kw::Is);
            p.subtype_indication();
            p.expect_token(SemiColon);
        })
    }

    pub(crate) fn discrete_range(&mut self) {
        // LRM 5.3.2.1: a subtype indication used as a discrete range
        // shall not contain a resolution indication.
        if !self.next_is_one_of([Identifier, StringLiteral, CharacterLiteral, LtLt]) {
            let expr = self.expression();
            self.range_after_expression(expr);
            return;
        }
        let name = self.callable_name();
        self.continue_discrete_range_after_name(name);
    }

    /// Finish a discrete range whose leading name has already been parsed.
    pub(crate) fn continue_discrete_range_after_name(&mut self, name: CompletedMarker) {
        if self.next_is(Keyword(Kw::Range)) {
            let subtype = name.precede(self, SubtypeIndication);
            self.range_constraint();
            subtype.complete(self);
        } else {
            let primary = self.continue_primary_after_name(name);
            let expr = self.expression_from_primary(primary);
            self.range_after_expression(expr);
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::parser::test_utils::{to_test_text, to_test_text_2019};
    use crate::parser::Parser;
    use crate::standard::VHDLStandard::VHDL2008;

    #[test]
    fn incomplete_type_declaration() {
        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "type incomplete_type;"
        ));
    }

    #[test]
    fn file_type_declaration() {
        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "type IntegerFile is file of integer;"
        ));

        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "type sl_file is file of ieee.std_logic_1164.std_ulogic;"
        ));
    }

    #[test]
    fn access_type_definition() {
        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "type str_ptr_t is access string;"
        ));
    }

    #[test]
    fn protected_type_declaration() {
        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "type p_t is protected end protected;",
        ));

        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "type p_t is protected end protected p_t;"
        ));
        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "\
type foo is protected
  procedure proc;
  function fun return ret;
end protected;"
        ));
    }

    #[test]
    fn protected_type_body() {
        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "type p_t is protected body end protected body;"
        ));
        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "type p_t is protected body end protected body p_t;"
        ));
        insta::assert_snapshot!(to_test_text(
            Parser::type_declaration,
            "\
type foo is protected body
  variable foo : natural;
  procedure proc is
  begin
  end;
end protected body;"
        ));
    }

    #[test]
    fn test_parse_subtype_declaration() {
        insta::assert_snapshot!(to_test_text(
            Parser::subtype_declaration,
            "subtype vec_t is integer_vector(2-1 downto 0);"
        ));
    }

    // MARK: Error recovery

    #[test]
    fn type_missing_is() {
        assert_recovery_snapshot!(
            "type state_t (idle, running, done);",
            Parser::type_declaration
        );
    }

    #[test]
    fn type_missing_definition() {
        assert_recovery_snapshot!("type state_t is ;", Parser::type_declaration);
    }

    #[test]
    fn subtype_missing_indication() {
        assert_recovery_snapshot!("subtype small_int is ;", Parser::subtype_declaration);
    }

    #[test]
    fn alias_in_protected_type_requires_vhdl_2019() {
        let code = "type t is protected alias a is b; end protected;";
        insta::assert_snapshot!(to_test_text_2019(Parser::type_declaration, code));
        assert_recovery_snapshot!(VHDL2008, code, Parser::type_declaration);
    }

    #[test]
    fn protected_type_with_generic_header() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::type_declaration,
            "type t is protected generic (a : natural); end protected;"
        ));
        insta::assert_snapshot!(to_test_text_2019(
            Parser::type_declaration,
            "type t is protected generic (a : natural); generic map (a => 1); procedure p; end protected;"
        ));
    }

    #[test]
    fn protected_type_instantiation() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::type_declaration,
            "type t is new u;"
        ));
        insta::assert_snapshot!(to_test_text_2019(
            Parser::type_declaration,
            "type t is new lib.pkg.u generic map (a => 1);"
        ));
    }

    #[test]
    fn private_variable_in_protected_type() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::type_declaration,
            "type t is protected private variable a, b : natural := 0; end protected;"
        ));
    }

    #[test]
    fn access_type_with_generic_map() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::type_declaration,
            "type t is access u generic map (a => 1);"
        ));
    }
}
