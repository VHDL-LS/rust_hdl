// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this file,
// You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c)  2026, Lukas Scheller lukasscheller@icloud.com

/// Parsing of VHDL-2019 mode views (LRM §6.5.2)
use crate::parser::marker::CompletedMarker;
use crate::parser::Parser;
use crate::syntax::NodeKind::*;
use crate::tokens::Keyword as Kw;
use crate::tokens::TokenKind::*;

impl Parser {
    pub(crate) fn mode_view_indication(&mut self) {
        let kind = if self.next_nth_is(LeftPar, 1) {
            ArrayModeViewIndication
        } else {
            RecordModeViewIndication
        };
        self.node(kind, |p| {
            p.view_name();
            p.opt_mode_view_subtype();
        });
    }

    fn opt_mode_view_subtype(&mut self) {
        if self.next_is(Keyword(Kw::Of)) {
            self.node(ModeViewSubtype, |p| {
                p.skip(); // Kw::Of
                p.subtype_indication();
            });
        }
    }

    /// `view name` or `view ( name )`
    fn view_name(&mut self) {
        self.expect_kw(Kw::View);
        if self.opt_token(LeftPar) {
            self.name();
            self.expect_token(RightPar);
        } else {
            self.name();
        }
    }

    pub(crate) fn mode_view_declaration(&mut self) -> CompletedMarker {
        self.node(ModeViewDeclaration, |p| {
            p.node(ModeViewDeclarationPreamble, |p| {
                p.expect_kw(Kw::View);
                p.identifier();
                p.expect_kw(Kw::Of);
                p.subtype_indication();
                p.expect_kw(Kw::Is);
            });
            while p.next_is(Identifier) {
                p.mode_view_element_definition();
            }
            p.node(ModeViewDeclarationEpilogue, |p| {
                p.expect_tokens([Keyword(Kw::End), Keyword(Kw::View)]);
                p.opt_identifier();
                p.expect_token(SemiColon);
            });
        })
    }

    fn mode_view_element_definition(&mut self) {
        self.node(ModeViewElementDefinition, |p| {
            p.separated_list(RecordElementList, Parser::identifier, Comma);
            p.expect_token(Colon);
            p.element_mode_indication();
            p.expect_token(SemiColon);
        });
    }

    fn element_mode_indication(&mut self) {
        match_next_token!(self,
            Keyword(Kw::In),
            Keyword(Kw::Out),
            Keyword(Kw::Inout),
            Keyword(Kw::Buffer),
            Keyword(Kw::Linkage) => {
                self.skip_into_node(ElementMode);
            },
            Keyword(Kw::View) => self.element_mode_view_indication(),
        );
    }

    fn element_mode_view_indication(&mut self) {
        let kind = if self.next_nth_is(LeftPar, 1) {
            ElementArrayModeViewIndication
        } else {
            ElementRecordModeViewIndication
        };
        self.node(kind, Parser::view_name);
    }
}

#[cfg(test)]
mod tests {
    use crate::parser::test_utils::{to_test_text, to_test_text_2019};
    use crate::parser::Parser;
    use crate::standard::VHDLStandard::VHDL2019;

    #[test]
    fn element_mode_indication() {
        for mode in ["in", "out", "inout", "buffer", "linkage"] {
            insta::assert_snapshot!(
                format!("element_mode_indication_{mode}"),
                to_test_text_2019(Parser::element_mode_indication, mode)
            );
        }
    }

    #[test]
    fn element_record_mode_view_indication() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::element_mode_indication,
            "view foo.bar"
        ));
    }

    #[test]
    fn element_array_mode_view_indication() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::element_mode_indication,
            "view (foo.bar)"
        ));
    }

    #[test]
    fn mode_view_element_definition() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::mode_view_element_definition,
            "foo: in ;"
        ));
        insta::assert_snapshot!(to_test_text_2019(
            Parser::mode_view_element_definition,
            "foo, bar, baz: linkage;"
        ));
        insta::assert_snapshot!(to_test_text_2019(
            Parser::mode_view_element_definition,
            "foo: view bar;"
        ));
        insta::assert_snapshot!(to_test_text_2019(
            Parser::mode_view_element_definition,
            "foo: view (bar_array);"
        ));
    }

    #[test]
    fn empty_view() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::mode_view_declaration,
            "\
view foo of bar is
end view;"
        ));
        insta::assert_snapshot!(to_test_text_2019(
            Parser::mode_view_declaration,
            "\
view foo of bar is
end view foo;"
        ));
    }

    #[test]
    fn view_with_elements() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::mode_view_declaration,
            "\
view foo of bar is
    baz: in;
    foo: view some_view;
end view;"
        ));
    }

    #[test]
    fn view_of_constrained_subtype() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::mode_view_declaration,
            "\
view foo of lib.pkg.bar(data(7 downto 0)) is
    data: out;
end view foo;"
        ));
    }

    #[test]
    fn view_in_package_declaration() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::package,
            "\
package pkg is
    view foo of bar is
        baz: in;
    end view;
    constant a : natural;
end package;"
        ));
    }

    #[test]
    fn interface_record_mode_view_indication() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::interface_declaration,
            "signal foo : view bar"
        ));
        insta::assert_snapshot!(to_test_text_2019(
            Parser::interface_declaration,
            "signal foo : view bar of baz"
        ));
    }

    #[test]
    fn interface_array_mode_view_indication() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::interface_declaration,
            "signal foo : view (bar)"
        ));
        insta::assert_snapshot!(to_test_text_2019(
            Parser::interface_declaration,
            "signal foo : view (bar) of baz(0 to 3)"
        ));
    }

    #[test]
    fn port_clause_with_views() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::port_clause,
            "\
port (
    clk : in bit;
    a, b : view lib.pkg.foo;
    c : view (foo) of bar
);"
        ));
    }

    #[test]
    fn view_is_an_identifier_before_vhdl_2019() {
        insta::assert_snapshot!(to_test_text(
            Parser::interface_declaration,
            "signal view : view"
        ));
    }

    // MARK: Error recovery

    #[test]
    fn view_missing_closing_parenthesis() {
        assert_recovery_snapshot!(VHDL2019, "view (foo.bar", Parser::element_mode_indication);
    }

    #[test]
    fn view_element_missing_mode() {
        assert_recovery_snapshot!(
            VHDL2019,
            "\
view foo of bar is
    a: ;
    b: out;
end view;",
            Parser::mode_view_declaration
        );
    }

    #[test]
    fn view_element_missing_semicolon() {
        assert_recovery_snapshot!(
            VHDL2019,
            "\
view foo of bar is
    a: in
    b: out;
end view;",
            Parser::mode_view_declaration
        );
    }

    #[test]
    fn view_missing_end_view_keyword() {
        assert_recovery_snapshot!(
            VHDL2019,
            "\
view foo of bar is
    a: in;
end foo;",
            Parser::mode_view_declaration
        );
    }

    #[test]
    fn port_view_missing_closing_parenthesis() {
        assert_recovery_snapshot!(
            VHDL2019,
            "port (a : view (foo; b : in bit);",
            Parser::port_clause
        );
    }

    #[test]
    fn view_after_package_missing_is() {
        assert_recovery_snapshot!(
            VHDL2019,
            "\
package pkg
    view foo of bar is
    end view;
end package;",
            Parser::package
        );
    }

    #[test]
    fn view_is_not_allowed_in_a_package_body() {
        assert_recovery_snapshot!(
            VHDL2019,
            "\
package body pkg is
    view foo of bar is
    end view;
end package body;",
            Parser::package_body
        );
    }

    #[test]
    fn view_requires_vhdl_2019() {
        insta::assert_snapshot!(to_test_text_2019(
            Parser::package,
            "package pkg is view foo of bar is a : in; end view; end package;"
        ));
    }
}
