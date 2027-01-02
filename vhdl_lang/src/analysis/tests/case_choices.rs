// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this file,
// You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2027, Olof Kraigher olof.kraigher@gmail.com

use super::*;
use crate::data::ErrorCode;

/// Analyzes `case sel is <alternatives> end case;` in a process that sees `declarations`
fn analyze_case(declarations: &str, alternatives: &str) -> (Code, Vec<Diagnostic>) {
    let mut builder = LibraryBuilder::new();
    let code = builder.code(
        "libname",
        &format!(
            "
entity ent is
  generic (width : natural := 4);
end entity;

architecture a of ent is
  type state_t is (idle, run, finish);
  {declarations}
begin
  process
  begin
    case sel is
      {alternatives}
    end case;
    wait;
  end process;
end architecture;
"
        ),
    );
    (code, builder.analyze())
}

fn check_missing_choices(declarations: &str, alternatives: &str, missing: &str) {
    let (code, diagnostics) = analyze_case(declarations, alternatives);
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("case sel is").s1("sel"),
            format!("Missing choices: {missing}"),
            ErrorCode::MissingChoices,
        )],
    );
}

fn check_accepted(declarations: &str, alternatives: &str) {
    let (_, diagnostics) = analyze_case(declarations, alternatives);
    check_no_diagnostics(&diagnostics);
}

#[test]
fn missing_enumeration_literal() {
    check_missing_choices(
        "signal sel : state_t;",
        "when idle => null; when run => null;",
        "finish",
    );
    check_missing_choices("signal sel : state_t;", "when run => null;", "idle, finish");
    check_missing_choices(
        "signal sel : state_t;",
        "when run to finish => null;",
        "idle",
    );
}

#[test]
fn all_enumeration_literals() {
    let sel = "signal sel : state_t;";
    check_accepted(sel, "when idle | run => null; when finish => null;");
    check_accepted(sel, "when idle => null; when finish downto run => null;");
    check_accepted(sel, "when idle => null; when others => null;");
}

#[test]
fn constrained_enumeration() {
    let declarations = "
subtype active_t is state_t range run to finish;
signal sel : active_t;";
    check_missing_choices(declarations, "when run => null;", "finish");
    check_accepted(declarations, "when run => null; when finish => null;");
}

#[test]
fn character_literals() {
    check_missing_choices("signal sel : bit;", "when '0' => null;", "'1'");
    check_accepted("signal sel : bit;", "when '0' => null; when '1' => null;");
}

#[test]
fn long_list_of_missing_literals_is_shortened() {
    check_missing_choices(
        "type many_t is (a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10);
signal sel : many_t;",
        "when a0 => null;",
        "a1, a2, a3, a4, a5, a6, a7, a8 and 2 more",
    );
}

#[test]
fn enumeration_from_package_instance() {
    let mut builder = LibraryBuilder::new();
    let code = builder.code(
        "libname",
        "
package gen_pkg is
  generic (type t);
  type mode_t is (off, slow, fast);
  signal mode : mode_t;
end package;

package inst is new work.gen_pkg generic map (t => integer);

use work.inst.all;

entity ent is
end entity;

architecture a of ent is
begin
  process
  begin
    case mode is
      when off | slow => null;
    end case;
    case mode is
      when off to fast => null;
    end case;
    wait;
  end process;
end architecture;
",
    );
    check_diagnostics(
        builder.analyze(),
        vec![Diagnostic::new(
            code.s1("case mode").s1("mode"),
            "Missing choices: fast",
            ErrorCode::MissingChoices,
        )],
    );
}

#[test]
fn missing_integer_values() {
    let sel = "signal sel : integer range 0 to 7;";
    check_missing_choices(sel, "when 0 to 6 => null;", "7");
    check_missing_choices(sel, "when 5 | 0 => null; when 1 => null;", "2 to 4");
    check_missing_choices(
        "type small_t is range 7 downto -8; signal sel : small_t;",
        "when -4 to 7 => null;",
        "-8 to -5",
    );
    check_missing_choices(
        "signal sel : integer;",
        "when 0 to 1 => null;",
        "-2147483647 to -1",
    );
}

#[test]
fn all_integer_values() {
    let sel = "signal sel : integer range 0 to 7;";
    check_accepted(sel, "when 7 downto 4 => null; when 0 to 3 => null;");
}

#[test]
fn record_element() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type state_t is (idle, run);
type rec_t is record
  state : state_t;
  count : natural range 0 to 1;
end record;

procedure proc(rec : rec_t) is
begin
  case rec.state is
    when idle => null;
  end case;
  case rec.count is
    when 0 | 1 => null;
  end case;
end procedure;",
    );
    check_diagnostics(
        builder.analyze(),
        vec![Diagnostic::new(
            code.s1("case rec.state").s1("rec.state"),
            "Missing choices: run",
            ErrorCode::MissingChoices,
        )],
    );
}

/// The choices are legal, or at least not known to be wrong by only looking at literals
#[test]
fn silent_when_not_only_literals() {
    // Subtype
    check_accepted("signal sel : integer range 0 to width;", "when 0 => null;");
    check_accepted("signal sel : natural;", "when 0 => null;");
    check_accepted(
        "signal other : integer range 0 to 1; signal sel : other'subtype;",
        "when 0 to 1 => null;",
    );

    // Choices
    check_accepted(
        "constant c : state_t := finish; signal sel : state_t;",
        "when idle | run => null; when c => null;",
    );
    check_accepted("signal sel : state_t;", "when state_t => null;");
    check_accepted("signal sel : state_t;", "when state_t'range => null;");
    check_accepted(
        "signal sel : integer range 0 to 2;",
        "when 0 => null; when 0 + 1 to 2 => null;",
    );
}

#[test]
fn silent_when_expression_is_not_an_object() {
    check_accepted(
        "function sel return state_t is begin return idle; end function;",
        "when idle => null;",
    );

    let mut builder = LibraryBuilder::new();
    builder.in_declarative_region(
        "
type arr_t is array (0 to 1) of integer range 0 to 1;

procedure proc(arr : arr_t) is
begin
  for i in 0 to 1 loop
    case i is
      when 0 to 1 => null;
    end case;
    case arr(i) is
      when 0 to 1 => null;
    end case;
  end loop;
end procedure;",
    );
    check_no_diagnostics(&builder.analyze());
}

#[test]
fn silent_for_matching_case() {
    let mut builder = LibraryBuilder::new();
    builder.in_declarative_region(
        "
procedure proc(sel : bit) is
begin
  case? sel is
    when '0' => null;
  end case?;
end procedure;",
    );
    check_no_diagnostics(&builder.analyze());
}
