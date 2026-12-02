// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this file,
// You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2019, Olof Kraigher olof.kraigher@gmail.com

use super::*;
use std::vec;
use vhdl_lang::data::error_codes::ErrorCode;
use vhdl_lang::VHDLStandard::VHDL2019;

#[test]
fn test_integer_literal_expression_typecheck() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
constant good_a : integer := 1;
constant good_b : natural := 2;

constant bad_a : boolean := 3;

subtype my_bool is boolean;
constant bad_b : my_bool := 4;

        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("3"),
                "integer literal does not match type 'BOOLEAN'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("4"),
                "integer literal does not match subtype 'my_bool'",
                ErrorCode::TypeMismatch,
            ),
        ],
    );
}

#[test]
fn test_integer_literal_with_alias() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
alias alias_t is integer;
constant good : alias_t := 1;
constant bad : alias_t := false;
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("false"),
            "'false' does not match alias 'alias_t'",
            ErrorCode::TypeMismatch,
        )],
    );
}

#[test]
fn test_character_literal_expression() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
constant good : character := 'a';
constant bad : natural := 'b';
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("'b'"),
            "character literal does not match subtype 'NATURAL'",
            ErrorCode::TypeMismatch,
        )],
    );
}

#[test]
fn test_character_literal_expression_not_part_of_enum() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type enum_t is ('a', 'b');
constant good : enum_t := 'a';
constant bad : enum_t := 'c';
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("'c'"),
            "character literal does not match type 'enum_t'",
            ErrorCode::TypeMismatch,
        )],
    );
}

#[test]
fn test_physical_literal_expression_typecheck() {
    let mut builder = LibraryBuilder::new();
    builder.in_declarative_region(
        "
constant good_a : time := ns;
constant good_b : time := 2 ps;
        ",
    );

    let diagnostics = builder.analyze();
    check_no_diagnostics(&diagnostics);
}

#[test]
fn test_string_literal_expression() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
signal good : string(1 to 3) := \"101\";
signal bad : natural := \"110\";
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("\"110\""),
            "string literal does not match subtype 'NATURAL'",
            ErrorCode::TypeMismatch,
        )],
    )
}

#[test]
fn test_string_literals_allowed_characters_for_array() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type enum_t is ('a', foo);
type enum_vec_t is array (natural range <>) of enum_t;

signal good1 : bit_vector(1 to 1) := \"1\";
signal good2 : enum_vec_t(1 to 1) := \"a\";

signal bad2 : bit_vector(1 to 1) := \"2\";
signal bad3 : enum_vec_t(1 to 1) := \"b\";

type enum_vec2_t is array (natural range <>, natural range <>) of enum_t;
type enum_vec3_t is array (natural range <>) of enum_vec_t(1 to 1);
signal bad4 : enum_vec2_t(1 to 1, 1 to 1) := \"a\";
signal bad5 : enum_vec3_t(1 to 1) := \"a\";
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("\"2\""),
                "type 'BIT' does not define character '2'",
                ErrorCode::InvalidLiteral,
            ),
            Diagnostic::new(
                code.s1("\"b\""),
                "type 'enum_t' does not define character 'b'",
                ErrorCode::InvalidLiteral,
            ),
            Diagnostic::new(
                code.s("\"a\"", 2),
                "string literal does not match array type 'enum_vec2_t'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s("\"a\"", 3),
                "string literal does not match array type 'enum_vec3_t'",
                ErrorCode::TypeMismatch,
            ),
        ],
    )
}

#[test]
fn test_illegal_bit_strings() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
constant a: bit_vector := D\"1AFFE\";
constant c: bit_vector := 8SX\"0FF\";
constant d: bit_vector := X\"G\";
constant e: bit_vector := X\"F\"; -- this is Ok
constant f: bit_vector := 2SX\"\";
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("D\"1AFFE\""),
                "Illegal digit 'A' for base 10",
                ErrorCode::InvalidLiteral,
            ),
            Diagnostic::new(
                code.s1("8SX\"0FF\""),
                "Truncating vector to length 8 would lose information",
                ErrorCode::InvalidLiteral,
            ),
            Diagnostic::new(
                code.s1("X\"G\""),
                "type 'BIT' does not define character 'G'",
                ErrorCode::InvalidLiteral,
            ),
            Diagnostic::new(
                code.s1("2SX\"\""),
                "Cannot expand an empty signed bit string",
                ErrorCode::InvalidLiteral,
            ),
        ],
    )
}

#[test]
fn test_integer_selected_name_expression_typecheck() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
constant ival : integer := 999;

type rec_t is record
  elem : natural;
end record;

constant rval : rec_t := (elem => 0);

constant good_a : integer := ival;
constant good_b : natural := rval.elem;

constant bad_a : boolean := ival;

subtype my_bool is boolean;
constant bad_b : my_bool := rval.elem;

        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s("ival", 3),
                "constant 'ival' of integer type 'INTEGER' does not match type 'BOOLEAN'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s("rval.elem", 2),
                "subtype 'NATURAL' does not match subtype 'my_bool'",
                ErrorCode::TypeMismatch,
            ),
        ],
    );
}

#[test]
fn test_enum_literal_expression_typecheck() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
subtype my_bool is boolean;
constant good_a : boolean := true;
constant good_b : my_bool := false;

constant bad_a : integer := true;
constant bad_b : character := false;

        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s("true", 2),
                "'true' does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s("false", 2),
                "'false' does not match type 'CHARACTER'",
                ErrorCode::TypeMismatch,
            ),
        ],
    );
}

#[test]
fn test_unique_function_typecheck() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
function fun1 return natural is
begin
    return 0;
end function;

function fun1 return boolean is
begin
    return false;
end function;

constant good : integer := fun1;
constant bad : character := fun1;
        ",
    );

    let (root, diagnostics) = builder.get_analyzed_root();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s("fun1", 4),
            "Could not resolve 'fun1'",
            ErrorCode::Unresolved,
        )
        .related(
            code.s("fun1", 1),
            "Does not match return type of function fun1[return NATURAL]",
        )
        .related(
            code.s("fun1", 2),
            "Does not match return type of function fun1[return BOOLEAN]",
        )],
    );

    assert_eq!(
        root.search_reference_pos(code.source(), code.s1(":= fun1").end()),
        Some(code.s1("fun1").pos())
    );
}

#[test]
fn test_unique_function_default_arg_typecheck() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
function fun1(arg : natural := 0) return natural is
begin
    return 0;
end function;

function fun1 return boolean is
begin
    return false;
end function;

constant good : integer := fun1;
constant bad : character := fun1;
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s("fun1", 4),
            "Could not resolve 'fun1'",
            ErrorCode::Unresolved,
        )
        .related(
            code.s("fun1", 1),
            "Does not match return type of function fun1[NATURAL return NATURAL]",
        )
        .related(
            code.s("fun1", 2),
            "Does not match return type of function fun1[return BOOLEAN]",
        )],
    );
}

#[test]
fn test_ambiguous_function_default_arg_typecheck() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
function fun1(arg : natural := 0) return natural is
begin
    return 0;
end function;

function fun1(arg : boolean := false) return natural is
begin
    return 0;
end function;

-- Do not consider this as ambiguous
function fun1(arg : character) return natural is
begin
    return 0;
end function;

constant bad: integer := fun1;
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1(":= fun1").s1("fun1"),
            "Ambiguous call to 'fun1'",
            ErrorCode::AmbiguousCall,
        )
        .related(
            code.s("fun1", 1),
            "Might be function fun1[NATURAL return NATURAL]",
        )
        .related(
            code.s("fun1", 2),
            "Might be function fun1[BOOLEAN return NATURAL]",
        )],
    );
}

#[test]
fn test_name_can_be_indexed() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
constant foo : natural := 0;
constant bar : natural := foo(0);
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::mismatched_kinds(
            code.s("foo", 2),
            "constant 'foo' of subtype 'NATURAL' cannot be indexed",
        )],
    );
}

#[test]
fn test_name_can_be_sliced() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
constant foo : natural := 0;
constant bar : natural := foo(0 to 0);
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::mismatched_kinds(
            code.s("foo", 2),
            "constant 'foo' of subtype 'NATURAL' cannot be sliced",
        )],
    );
}

#[test]
fn test_access_type_can_be_indexed() {
    let mut builder = LibraryBuilder::new();
    builder.in_declarative_region(
        "
type arr_t is array (0 to 1) of natural;
type access_t is access arr_t;

procedure proc is
   variable myvar : access_t;
   variable foo : natural;
begin
    foo := myvar(0);
end procedure;
        ",
    );

    let diagnostics = builder.analyze();
    check_no_diagnostics(&diagnostics);
}

#[test]
fn function_result_can_be_indexed() {
    let mut builder = LibraryBuilder::new();
    builder.in_declarative_region(
        "
function thefun(arg : natural) return integer_vector is
begin
   return (0, 1);
end;

constant good : natural := thefun(0)(0);
        ",
    );

    let diagnostics = builder.analyze();
    check_no_diagnostics(&diagnostics);
}

#[test]
fn function_result_can_be_indexed_no_arg() {
    let mut builder = LibraryBuilder::new();
    builder.in_declarative_region(
        "
function thefun return integer_vector is
begin
   return (0, 1);
end;

function bits return bit_vector is
begin
    return \"10\";
end;

function defaulted(arg : natural := 0) return bit_vector is
begin
    return \"10\";
end;

function overloaded return bit_vector;
function overloaded(arg : natural) return integer_vector;
function element_arg(arg : bit := '0') return bit_vector;

constant good : natural := thefun(0);
constant first_bit : bit := bits(0);
constant default_bit : bit := defaulted(0);
constant called_vector : bit_vector := defaulted(0);
constant overloaded_bit : bit := overloaded(0);
constant overloaded_vector : integer_vector := overloaded(0);
constant chained_bit : bit := element_arg('0')(0);
constant chained_default : bit := defaulted(0)(0);
constant compared : boolean := bits(0) = '1';
constant compared_default : boolean := defaulted(0) = '1';
        ",
    );

    let diagnostics = builder.analyze();
    check_no_diagnostics(&diagnostics);
}

#[test]
fn function_result_index_or_call_reports_type_mismatch() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
function defaulted(arg : natural := 0) return bit_vector;

constant c0 : integer := defaulted(0);
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("defaulted(0)"),
            "Expression of array type 'BIT_VECTOR' does not match integer type 'INTEGER'",
            ErrorCode::TypeMismatch,
        )],
    );
}

#[test]
fn function_result_index_or_call_sets_references() {
    let mut builder = LibraryBuilder::new();
    let code = builder.code(
        "libname",
        "
entity ent is
end entity;

architecture a of ent is
    function defaulted(arg : natural := 0) return bit_vector is
    begin
        return \"10\";
    end function;
begin
    process
        variable k : natural := 0;
    begin
        case defaulted(k) is
            when others => null;
        end case;
        wait;
    end process;
end architecture;
        ",
    );

    let (root, diagnostics) = builder.get_analyzed_root();
    // Both the call and the indexed result are discrete or character arrays
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("defaulted(k)"),
            "Ambiguous expression. You can use a qualified expression type'(expr) to disambiguate.",
            ErrorCode::AmbiguousExpression,
        )],
    );

    assert_eq!(
        root.search_reference_pos(code.source(), code.s("defaulted", 2).start()),
        Some(code.s1("defaulted").pos())
    );
    assert_eq!(
        root.search_reference_pos(code.source(), code.s1("(k)").s1("k").start()),
        Some(code.s1("k").pos())
    );
    assert_eq!(
        root.find_all_references_pos(&code.s1("defaulted").pos()),
        vec![code.s("defaulted", 1).pos(), code.s("defaulted", 2).pos()]
    );
    assert_eq!(
        root.find_all_references_pos(&code.s1("k").pos()),
        vec![code.s("k", 1).pos(), code.s("k", 2).pos()]
    );
}

#[test]
fn test_type_conversion() {
    let mut builder = LibraryBuilder::new();
    builder.in_declarative_region(
        "
  constant foo : natural := natural(0);
        ",
    );

    let diagnostics = builder.analyze();
    check_no_diagnostics(&diagnostics);
}

#[test]
fn test_indexed_array_dimension_check() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type arr1_t is array (0 to 1) of natural;
type arr2_t is array (0 to 1, 0 to 1) of natural;
constant foo1 : arr1_t := (0, 1);
constant foo2 : arr2_t := ((0, 1), (2, 3));

constant bar1 : natural := foo1(0);
constant bar2 : natural := foo1(0, 1);
constant bar3 : natural := foo2(0);
constant bar4 : natural := foo2(0, 1);
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s("foo1(0, 1)", 1),
                "Number of indexes does not match array dimension",
                ErrorCode::DimensionMismatch,
            )
            .related(
                code.s("arr1_t", 1),
                "Array type 'arr1_t' has 1 dimension, got 2 indexes",
            ),
            Diagnostic::new(
                code.s("foo2(0)", 1),
                "Number of indexes does not match array dimension",
                ErrorCode::DimensionMismatch,
            )
            .related(
                code.s("arr2_t", 1),
                "Array type 'arr2_t' has 2 dimensions, got 1 index",
            ),
        ],
    );
}

#[test]
fn test_disambiguates_indexed_name_and_function_call() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
constant foo : natural := 0;
constant bar : natural := foo(arg => 0);
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s("foo", 2),
            "constant 'foo' cannot be called as a function",
            ErrorCode::InvalidCall,
        )],
    );
}

#[test]
fn test_typechecks_expression_for_type_mark_with_subtype_attribute() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
signal sig0 : integer_vector(0 to 7);
signal sig1 : sig0'subtype := false;
signal sig2 : sig0'subtype := (others => 0); -- ok
",
    );
    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("false"),
            "'false' does not match array type 'INTEGER_VECTOR'",
            ErrorCode::TypeMismatch,
        )],
    );
}

#[test]
fn test_typechecks_expression_for_type_mark_with_element_attribute() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
subtype ivec_subtype_t is integer_vector(0 to 7);
signal sig : integer_vector(0 to 7);

signal bad1 : sig'element := (0, 0);
signal bad2 : sig'element := 'a';

signal good1 : sig'element := 0; -- ok

subtype sub_from_object_t is sig'element;
signal good2 : sub_from_object_t := 0; -- ok

subtype sub_from_type_t is ivec_subtype_t'element;
signal good3 : sub_from_type_t := 0; -- ok

subtype bad1_t is good2'element;
subtype bad2_t is integer'element;
",
    );
    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("(0, 0)"),
                "composite does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("'a'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::illegal_attribute(
                code.s1("good2'element").s1("good2"),
                "array type expected for 'element attribute",
            ),
            Diagnostic::illegal_attribute(
                code.s1("integer'element").s1("integer"),
                "array type expected for 'element attribute",
            ),
        ],
    );
}

// Regression test for issue #254
#[test]
fn test_typechecks_indexed_and_sliced_type_attributes() {
    let mut builder = LibraryBuilder::new();
    builder.add_std_logic_1164();
    let code = builder.code(
        "libname",
        "
library ieee;
use ieee.std_logic_1164.all;

entity ent is
end entity;

architecture rtl of ent is
    type slv_arr_t is array (natural range <>) of std_logic_vector(3 downto 0);
    type slv_mat_t is array (natural range <>, natural range <>) of std_logic_vector(3 downto 0);
    type rec_t is record
        arr : slv_arr_t(3 downto 0);
    end record;
    type rec_arr_t is array (natural range <>) of rec_t;

    signal arr_sig : slv_arr_t(3 downto 0);
    signal mat_sig : slv_mat_t(1 downto 0, 2 downto 0);
    signal rec_sig : rec_t;
    signal rec_arr_sig : rec_arr_t(1 downto 0);

    -- Valid declarations and initializers
    signal good_indexed_sub : arr_sig(0)'subtype := (others => '0');
    signal good_indexed_elem : arr_sig(0)'element := '1';
    signal good_sliced_sub : arr_sig(1 downto 0)'subtype := (others => (others => '0'));
    signal good_sliced_elem : arr_sig(1 downto 0)'element := (others => '0');
    signal good_2d_sub : mat_sig(0, 1)'subtype := (others => '0');
    signal good_2d_elem : mat_sig(0, 1)'element := '0';
    signal good_rec_arr_sub : rec_sig.arr(0)'subtype := (others => '0');
    signal good_nested_rec_sub : rec_arr_sig(0).arr(1)'subtype := (others => '0');
    signal good_sulv_conv : arr_sig(0)'subtype := arr_sig(0)'subtype(std_ulogic_vector'(\"0101\"));

    -- Invalid initializers, conversions, and index errors must be caught
    signal bad_conv : arr_sig(0)'subtype := arr_sig(0)'subtype(bit_vector'(\"0101\"));
    signal bad_scalar_for_vec : arr_sig(0)'subtype := '0';
    signal bad_elem_type : arr_sig(0)'subtype := (others => 123);
    signal bad_vec_for_elem : arr_sig(0)'element := (others => '0');
    signal bad_slice_depth : arr_sig(1 downto 0)'subtype := (others => '0');
    signal bad_2d_dim : mat_sig(0)'subtype := (others => '0');
    signal bad_idx_type : arr_sig('a')'subtype := (others => '0');
begin
end architecture;
",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("bit_vector'(\"0101\")"),
                "array type 'BIT_VECTOR' cannot be converted to subtype 'STD_LOGIC_VECTOR'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("bad_scalar_for_vec : arr_sig(0)'subtype := '0'")
                    .s1("'0'"),
                "character literal does not match subtype 'STD_LOGIC_VECTOR'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("123"),
                "integer literal does not match type 'STD_ULOGIC'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("bad_vec_for_elem : arr_sig(0)'element := (others => '0')")
                    .s1("(others => '0')"),
                "composite does not match type 'STD_ULOGIC'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("bad_slice_depth : arr_sig(1 downto 0)'subtype := (others => '0')")
                    .s1("'0'"),
                "character literal does not match subtype 'STD_LOGIC_VECTOR'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("mat_sig(0)"),
                "Number of indexes does not match array dimension",
                ErrorCode::DimensionMismatch,
            )
            .related(
                code.s1("slv_mat_t"),
                "Array type 'slv_mat_t' has 2 dimensions, got 1 index",
            ),
            Diagnostic::new(
                code.s1("'a'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
        ],
    );
}

#[test]
fn string_literal_as_sub_aggregate_of_multi_dimensional_array() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type bit2_t is array (0 to 1, 0 to 1) of bit;
type bit3_t is array (0 to 1, 0 to 1, 0 to 1) of bit;
constant good1 : bit2_t := (\"01\", \"10\"); -- ok
constant good2 : bit2_t := (others => b\"01\"); -- ok
constant good3 : bit3_t := ((\"01\", \"10\"), (\"01\", \"10\")); -- ok

constant bad1 : bit2_t := (\"0x\", \"10\");
constant bad2 : bit2_t := \"0110\";
constant bad3 : bit3_t := (\"01\", \"10\");
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("\"0x\""),
                "type 'BIT' does not define character 'x'",
                ErrorCode::InvalidLiteral,
            ),
            Diagnostic::new(
                code.s1("\"0110\""),
                "string literal does not match array type 'bit2_t'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("bad3 : bit3_t := (\"01\", \"10\")").s1("\"01\""),
                "Expected sub-aggregate for target array type 'bit3_t'",
                ErrorCode::ExpectedSubAggregate,
            ),
            Diagnostic::new(
                code.s1("bad3 : bit3_t := (\"01\", \"10\")").s1("\"10\""),
                "Expected sub-aggregate for target array type 'bit3_t'",
                ErrorCode::ExpectedSubAggregate,
            ),
        ],
    );
}

#[test]
fn qualified_expression_type_mark() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
signal good : natural := integer'(0);
signal bad1 : natural := integer'(\"hello\");
signal bad2 : natural := string'(\"hello\");
",
    );
    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("\"hello\""),
                "string literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("string'(\"hello\")"),
                "array type 'STRING' does not match subtype 'NATURAL'",
                ErrorCode::TypeMismatch,
            ),
        ],
    );
}

#[test]
fn subprogram_positional_argument() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
procedure theproc(arg: character) is
begin
end procedure;

function thefun(arg: integer) return natural is
begin
    theproc(arg);
    return 0;
end function;

constant const : natural := thefun('c');
",
    );
    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("theproc(arg)").s1("arg"),
                "constant 'arg' of integer type 'INTEGER' does not match type 'CHARACTER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("thefun('c')").s1("'c'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
        ],
    );
}

#[test]
fn check_real_vs_integer() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
constant rgood : real := 1.2;
constant rbad : real := 3;

constant igood : integer := 4;
constant ibad : integer := 5.6;

",
    );
    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("3"),
                "integer literal does not match real type 'REAL'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("5.6"),
                "real literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
        ],
    );
}

#[test]
fn check_bitstring_literal() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
constant good1 : bit_vector := x\"1\";
constant bad1 : integer := x\"2\";
constant bad2 : integer_vector := x\"3\";

type enum_t is (alpha, beta);
type arr_t is array (natural range <>) of enum_t;
constant bad3 : arr_t := x\"4\";
constant bad4 : arr_t := x\"D\";

type enum0_t is ('0', alpha);
type arr0_t is array (natural range <>) of enum0_t;
constant good3 : arr0_t := x\"00\";
constant bad5 : arr0_t := x\"6\";

",
    );
    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("x\"2\""),
                "string literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("x\"3\""),
                "string literal does not match array type 'INTEGER_VECTOR'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("x\"4\""),
                "type 'enum_t' does not define character '0'",
                ErrorCode::InvalidLiteral,
            ),
            Diagnostic::new(
                code.s1("x\"D\""),
                "type 'enum_t' does not define character '1'",
                ErrorCode::InvalidLiteral,
            ),
            Diagnostic::new(
                code.s1("x\"6\""),
                "type 'enum0_t' does not define character '1'",
                ErrorCode::InvalidLiteral,
            ),
        ],
    );
}

#[test]
fn check_null_literal() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type ptr_t is access integer_vector;

procedure proc is
    variable good : ptr_t := null;
    variable bad : integer := null;
begin
end procedure;

",
    );
    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s("null", 2),
            "null literal does not match integer type 'INTEGER'",
            ErrorCode::TypeMismatch,
        )],
    );
}

#[test]
fn typecheck_aggregate() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type rec_t is record
    field : natural;
end record;

constant good1 : integer_vector := (0, 1, 2);
constant good2 : rec_t := (others => 0);
constant bad1 : integer := (3, 4, 5);
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("(3, 4, 5)"),
            "composite does not match integer type 'INTEGER'",
            ErrorCode::TypeMismatch,
        )],
    );
}

#[test]
fn typecheck_multi_dimensional_array_aggregate() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type arr2_t is array (0 to 1, 2 to 3) of integer;
type arr1_t is array (0 to 1) of integer;
constant good1 : arr2_t := (others => (0, 1));
constant good2 : arr2_t := (others => (others => 0));
constant good3 : arr2_t := ((others => 0), (others => 0));

constant a1 : arr1_t := (0, 1);
constant bad1 : arr2_t := (others => 1 & 1);
constant bad2 : arr2_t := (others => a1);
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("1 & 1"),
                "Expected sub-aggregate for target array type 'arr2_t'",
                ErrorCode::ExpectedSubAggregate,
            ),
            Diagnostic::new(
                code.s1("=> a1").s1("a1"),
                "Expected sub-aggregate for target array type 'arr2_t'",
                ErrorCode::ExpectedSubAggregate,
            ),
        ],
    );
}

#[test]
fn record_aggregate_must_be_simple_name() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type rec_t is record
    field : natural;
end record;

constant bad1 : rec_t := (field(0) => 0);
constant bad2 : rec_t := (0 to 1 => 0);
constant bad3 : rec_t := (field | 0 => 0);

        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::mismatched_kinds(
                code.s1("field(0)"),
                "Record aggregate choice must be a simple name",
            ),
            Diagnostic::mismatched_kinds(
                code.s1("0 to 1"),
                "Record aggregate choice cannot be a range",
            ),
            Diagnostic::mismatched_kinds(
                code.s1("field | 0").s1("0"),
                "Record aggregate choice must be a simple name",
            ),
        ],
    );
}

#[test]
fn record_aggregate_multiple_associations() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type rec_t is record
    field : natural;
end record;

constant bad1 : rec_t := (0, field => 0);
constant bad2 : rec_t := (0, 33);
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("field => 0").s1("field"),
                "Record element 'field' has already been associated",
                ErrorCode::AlreadyAssociated,
            )
            .related(code.s1("(0, ").s1("0"), "Previously associated here"),
            Diagnostic::new(
                code.s1("33"),
                "Unexpected positional association for record 'rec_t'",
                ErrorCode::TooManyArguments,
            )
            .related(code.s1("rec_t"), "Record 'rec_t' defined here"),
        ],
    );
}

#[test]
fn record_aggregate_missing_associations() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type rec_t is record
    field : natural;
    missing: natural;
end record;

constant bad : rec_t := (field => 0);
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("(field => 0)"),
            "Missing association of record element 'missing'",
            ErrorCode::Unassociated,
        )
        .related(code.s1("missing"), "Record element 'missing' defined here")],
    );
}

#[test]
fn record_others() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type rec_t is record
    f1 : character;
    f2 : integer;
    f3 : integer;
end record;

constant good : rec_t := (f1 => 'a', others => 0);
constant bad1 : rec_t := (f1 => 'a', others => 'c');
constant bad2 : rec_t := (others => 0);
constant bad3 : rec_t := ('a', 0, 0, others => 3);

        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("others => 'c'").s1("'c'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("(others => 0)").s1("others"),
                "Other elements of record 'rec_t' are not of the same type",
                ErrorCode::TypeMismatch,
            )
            .related(code.s1("f1"), "Element 'f1' has type 'CHARACTER'")
            .related(code.s1("f2"), "Element 'f2' has integer type 'INTEGER'")
            .related(code.s1("f3"), "Element 'f3' has integer type 'INTEGER'"),
            Diagnostic::new(
                code.s1("others => 3)").s1("others"),
                "All elements of record 'rec_t' are already associated",
                ErrorCode::AlreadyAssociated,
            )
            .related(code.s1("rec_t"), "Record 'rec_t' defined here"),
        ],
    );
}

#[test]
fn record_aggregate_multiple_choices_of_same_type() {
    let mut builder = LibraryBuilder::new();
    builder.in_declarative_region(
        "
type rec_t is record
    f1 : character;
    f2 : integer;
    f3 : integer;
end record;

constant good1 : rec_t := (f1 => 'a', f2 | f3 => 0);
constant good2 : rec_t := (f2 | f3 => 0, f1 => 'a');
constant good3 : rec_t := (f3 | f2 => 0, others => 'a');
        ",
    );

    let diagnostics = builder.analyze();
    check_no_diagnostics(&diagnostics);
}

#[test]
fn record_aggregate_multiple_choices_of_different_type() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type rec_t is record
    f1 : character;
    f2 : integer;
    f3 : integer;
end record;

constant bad1 : rec_t := (f2 | f1 => 0, f3 => 0);
constant bad2 : rec_t := (f1 => 'a', f2 | f3 => 'b');
constant bad3 : rec_t := (f1 => 'a', f2 | missing => 0, f3 => 0);
constant bad4 : rec_t := (f1 => 'a', f2 | others => 0);
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("f2 | f1").s1("f1"),
                "The type of all aggregate elements does not match",
                ErrorCode::TypeMismatch,
            )
            .related(
                code.s1("f2 | f1").s1("f1"),
                "This element has type 'CHARACTER'",
            )
            .related(
                code.s1("f2 | f1").s1("f2"),
                "Previous element has integer type 'INTEGER'",
            ),
            Diagnostic::new(
                code.s1("'b'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("missing"),
                "No declaration of 'missing' within record type 'rec_t'",
                ErrorCode::Unresolved,
            ),
            Diagnostic::mismatched_kinds(
                code.s1("f2 | others").s1("others"),
                "'others' choice can only appear as single item",
            ),
        ],
    );
}

#[test]
fn typecheck_aggregate_element_association_expr() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type rec_t is record
    field : integer;
end record;

type arr2_t is array (0 to 1, 0 to 1) of natural;

constant good1 : integer_vector := (0, 1, 2);
constant good2 : arr2_t := ((0, 1), (2, 3));
constant good3 : rec_t := (field => 0);
constant bad1 : integer_vector := (3, 4, 'c');
constant bad2 : integer_vector := (others => 'd');
constant bad3 : integer_vector := (1 to 3 => 'e');
constant bad4 : rec_t := (field => 'f');

        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("'c'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("'d'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("'e'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("'f'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
        ],
    );
}

#[test]
fn typecheck_array_association_index() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
constant good : integer_vector := (0 | 1 => 11, 2 => 22);
constant bad1 : integer_vector := ('c' => 0);
constant bad2 : integer_vector := ('a' to 'z' => 0);
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("'c'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("'a'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("'z'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
        ],
    );
}

/// LRM 9.3.3.3 Array aggregates
#[test]
fn array_element_association_may_be_array_of_element_type() {
    let mut builder = LibraryBuilder::new();
    builder.in_declarative_region(
        "
constant good1 : integer_vector := (0 to 2 => (0, 1, 2));
constant good2 : string(1 to 6) := (\"text\", others => ' ');

        ",
    );

    let diagnostics = builder.analyze();
    check_no_diagnostics(&diagnostics);
}

#[test]
fn array_element_association_may_be_type_denoting_discrete_range() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
subtype sub_t is natural range 1 to 3;
constant good : integer_vector := (sub_t => 0);

subtype csub_t is character range 'a' to 'b';
constant bad : integer_vector := (csub_t => 0);

        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("csub_t =>").s1("csub_t"),
            "subtype 'csub_t' does not match integer type 'INTEGER'",
            ErrorCode::TypeMismatch,
        )],
    );
}

#[test]
fn array_element_association_may_be_range() {
    let mut builder = LibraryBuilder::new();
    builder.in_declarative_region(
        "
constant rconst : integer_vector(0 to 3) := (others => 0);
constant good1 : integer_vector := (rconst'range => 0);
        ",
    );

    let diagnostics = builder.analyze();
    check_no_diagnostics(&diagnostics);
}

#[test]
fn evaluates_unary_expressions() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
constant i0 : integer := 0;
constant r0 : real := 0.0;
constant t0 : time := 0 ns;
constant good1 : integer := - 1;
constant good2 : real := - 1.0;
constant good3 : time := - 1 ns;
constant good4 : integer := - i0;
constant good5 : real := - r0;
constant good6 : time := - t0;

constant bad1 : character := - i0;
constant bad2 : character := - 'a';
        ",
    );

    let (_, diagnostics) = builder.get_analyzed_root();

    check_diagnostics(
        diagnostics,
        vec![
            // Prefer to complain on return type when operator arguments are unambiguous
            Diagnostic::new(
                code.s1("character := - i0").s1("- i0"),
                "integer type 'INTEGER' does not match type 'CHARACTER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("character := - 'a'").s1("-"),
                "Found no match for operator \"-\"",
                ErrorCode::Unresolved,
            ),
        ],
    );
}

#[test]
fn evaluates_binary_expressions() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
constant i0 : integer := 0;
constant r0 : real := 0.0;
constant t0 : time := 0 ns;
constant good1 : integer := 1 + 1;
constant good2 : real := 1.0 + 1.0;
constant good3 : time := 1 ns + 1 ns;
constant good4 : integer := i0 + i0;
constant good5 : real := r0 + r0;
constant good6 : time := t0 + t0;

constant bad1 : character := i0 + i0;
constant bad2 : character := 'a' + 'b';
        ",
    );

    let (_, diagnostics) = builder.get_analyzed_root();

    check_diagnostics(
        diagnostics,
        vec![
            // Prefer to complain on return type when operator arguments are unambiguous
            Diagnostic::new(
                code.s1("character := i0 + i0").s1("i0 + i0"),
                "integer type 'INTEGER' does not match type 'CHARACTER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("character := 'a' + 'b'").s1("+"),
                "Found no match for operator \"+\"",
                ErrorCode::Unresolved,
            ),
        ],
    );
}

#[test]
fn overloading_nested_ambiguous_op_has_acceptable_performance() {
    let mut builder = LibraryBuilder::new();
    builder.in_declarative_region(
        "
    constant const : integer_vector :=
      (0, 0) & 0 &
      (0, 0) & 0 &
      (0, 0) & 0 &
      (0, 0) & 0 &
      (0, 0) & 0 &
      (0, 0) & 0 &
      (0, 0) & 0 &
      (0, 0) & 0 &
      (0, 0) & 0 &
      (0, 0) & 0;",
    );
    let diagnostics = builder.analyze();
    check_no_diagnostics(&diagnostics);
}

#[test]
fn overloading_nested_ambiguous_func_has_acceptable_performance() {
    let mut builder = LibraryBuilder::new();
    builder.code(
        "lib",
        "
entity ent is
end entity;

architecture a of ent is
    function func(arg : integer_vector; arg2 : integer) return integer_vector is
    begin
      return (0, 1);
    end;

    function func(arg : integer; arg2 : integer_vector) return integer_vector is
    begin
      return (0, 1);
    end;

    function func(arg : integer_vector; arg2 : integer_vector) return integer_vector is
    begin
      return (0, 1);
    end;

    function func(arg : integer; arg2 : integer) return integer_vector is
    begin
      return (0, 1);
    end;

    constant const : integer_vector :=
      func(func(
      func(func(
      func(func(
      func(func(
      func(func(
      func(func(
      func(func(
      func(func(
      func(func(
      func(func(
      func((3, 3), 0),
      (0, 0)), 0),
      (0, 0)), 0),
      (0, 0)), 0),
      (0, 0)), 0),
      (0, 0)), 0),
      (0, 0)), 0),
      (0, 0)), 0),
      (0, 0)), 0),
      (0, 0)), 0),
      (0, 0)), 0);
begin
end architecture;",
    );
    let diagnostics = builder.analyze();
    check_no_diagnostics(&diagnostics);
}

#[test]
fn attribute_spec_typecheck() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
attribute ram_style : integer;
signal good, bad : integer_vector(0 to 15);
attribute ram_style of good : signal is 0;
attribute ram_style of bad : signal is 'c';
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("'c'"),
            "character literal does not match integer type 'INTEGER'",
            ErrorCode::TypeMismatch,
        )],
    );
}

#[test]
fn attribute_spec_signature() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
attribute ram_style : integer;

signal good_sig : integer_vector(0 to 15);
signal bad_sig : integer_vector(0 to 15);
attribute ram_style of good_sig : signal is 0;
attribute ram_style of bad_sig[return integer] : signal is 0;

function good_fun1 return natural;
function good_fun2 return natural;
function bad_fun1 return natural;
function bad_fun1 return character;
function bad_fun2 return natural;

attribute ram_style of good_fun1 : function is 0;
attribute ram_style of good_fun2[return natural] : function is 0;
attribute ram_style of bad_fun1 : function is 0;
attribute ram_style of bad_fun2[return boolean] : function is 0;

",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("[return integer]"),
            "Attribute specification should only have a signature for subprograms and enum literals",
            ErrorCode::IllegalSignature
        ),
        Diagnostic::new(
            code.s1("bad_fun1 : function").s1("bad_fun1"),
            "Signature required for alias of subprogram and enum literals",
            ErrorCode::SignatureRequired
        ),
        Diagnostic::new(
            code.s1("bad_fun2[return boolean]").s1("bad_fun2"),
            "Could not find declaration of 'bad_fun2' with given signature",
            ErrorCode::NoOverloadedWithSignature
        ).related(code.s1("bad_fun2"), "Found function bad_fun2[return NATURAL]")],
    );
}

#[test]
fn typecheck_function_return_statement() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
function good return integer is
begin
  return 0;
end;

function bad1 return integer is
begin
  return 'c';
end;


function bad2 return integer is
begin
  return;
end;

procedure bad3 is
begin
  return 1;
end;

",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("'c'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("return;"),
                "Functions cannot return without a value",
                ErrorCode::VoidReturn,
            ),
            Diagnostic::new(
                code.s1("return 1;"),
                "Procedures cannot return a value",
                ErrorCode::NonVoidReturn,
            ),
        ],
    );
}

#[test]
fn typecheck_report_statement() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
procedure wrapper is
begin
   report \"good\";
   report 16#bad#;
   report \"good\" severity error;
   report \"good\" severity \"bad\";
end;



",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("16#bad#"),
                "integer literal does not match array type 'STRING'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("\"bad\""),
                "string literal does not match type 'SEVERITY_LEVEL'",
                ErrorCode::TypeMismatch,
            ),
        ],
    );
}

#[test]
fn typecheck_assert_statement() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
procedure wrapper is
begin
   assert true report \"good\";
   assert true report 16#bad#;
   assert true report \"good\" severity error;
   assert true report \"good\" severity \"bad\";
   assert 123;
   assert bit'('0');
end;
",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("16#bad#"),
                "integer literal does not match array type 'STRING'",
                ErrorCode::TypeMismatch
            ),
            Diagnostic::new(
                code.s1("\"bad\""),
                "string literal does not match type 'SEVERITY_LEVEL'",
                ErrorCode::TypeMismatch
            ),
            Diagnostic::new(
                code.s1("123"),
                "type universal_integer cannot be implicitly converted to type 'BOOLEAN'. Operator ?? is not defined for this type.",
                ErrorCode::NoImplicitConversion
            ),
        ],
    );
}

#[test]
fn resolves_unambiguous_boolean_reference() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
procedure wrapper is
begin
   assert true;
end;
",
    );

    let (root, diagnostics) = builder.get_analyzed_root();
    check_no_diagnostics(&diagnostics);

    assert!(root
        .search_reference(code.source(), code.s1("assert true;").s1("true").start())
        .is_some());
}

#[test]
fn ambiguous_boolean_conversion_favors_boolean() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
function myfun return boolean is
begin
  return true;
end function;

function myfun return bit is
begin
  return '0';
end function;

procedure wrapper is
begin
   assert myfun;
end;
",
    );

    let (root, diagnostics) = builder.get_analyzed_root();
    check_no_diagnostics(&diagnostics);

    let decl = root
        .search_reference(code.source(), code.s1("assert myfun;").s1("myfun").start())
        .unwrap();

    // Favors boolean
    assert_eq!(
        decl.decl_pos().unwrap(),
        &code
            .s1("function myfun return boolean is")
            .s1("myfun")
            .pos(),
    );
}

#[test]
fn ambiguous_qq_conversion() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type typ1_t is (alpha, beta);
type typ2_t is (alpha, beta);
type typ3_t is (alpha, beta);

function \"??\"(val : typ1_t) return boolean is
begin
  return true;
end function;

function \"??\"(val : typ2_t) return boolean is
begin
  return true;
end function;

procedure wrapper is
begin
   assert alpha;
end;
",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("assert alpha").s1("alpha"),
            "Ambiguous use of implicit boolean conversion ??",
            ErrorCode::AmbiguousCall,
        )
        .related(code.s1("typ1_t"), "Could be type 'typ1_t'")
        .related(code.s1("typ2_t"), "Could be type 'typ2_t'")],
    );
}

#[test]
fn ambiguous_qq_conversion_no_candidates() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type typ1_t is (alpha, beta);
type typ2_t is (alpha, beta);

procedure wrapper is
begin
   assert alpha;
end;
",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("assert alpha").s1("alpha"),
            "Cannot disambiguate expression to type 'BOOLEAN'",
            ErrorCode::AmbiguousExpression,
        )
        .related(
            code.s1("typ1_t"),
            "Implicit boolean conversion operator ?? is not defined for type 'typ1_t'",
        )
        .related(
            code.s1("typ2_t"),
            "Implicit boolean conversion operator ?? is not defined for type 'typ2_t'",
        )],
    );
}

#[test]
fn typecheck_scalar_constraint() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
subtype good_t is natural range 0 to 1;
subtype bad_t is character range 2 to 3;
subtype bad2_t is string range 2 to 3;
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("2"),
                "integer literal does not match type 'CHARACTER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("3"),
                "integer literal does not match type 'CHARACTER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("string"),
                "Scalar constraint cannot be used for array type 'STRING'",
                ErrorCode::IllegalConstraint,
            ),
        ],
    );
}

#[test]
fn typecheck_array_index_constraint() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
subtype good_t is integer_vector(0 to 1);
subtype bad_t is integer_vector('a' to 'b');
subtype bad2_t is integer(2 to 3);
subtype bad3_t is integer_vector(4 to 5, 6 to 7);

type arr2d_t is array (natural range <>, natural range <>) of character;
subtype bad4_t is arr2d_t(4 to 5);
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("'a'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("'b'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("integer(").s1("integer"),
                "Array constraint cannot be used for integer type 'INTEGER'",
                ErrorCode::IllegalConstraint,
            ),
            Diagnostic::new(
                code.s1("6 to 7"),
                "Got extra index constraint for array type 'INTEGER_VECTOR'",
                ErrorCode::TooManyConstraints,
            ),
            Diagnostic::new(
                code.s1("arr2d_t(").s1("arr2d_t"),
                "Too few index constraints for array type 'arr2d_t'. Got 1 but expected 2",
                ErrorCode::TooFewConstraints,
            ),
        ],
    );
}

#[test]
fn typecheck_array_element_constraint() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type arr_t is array (character range <>) of integer_vector;
subtype good_t is arr_t('a' to 'b')(2 to 3);
subtype good2_t is arr_t(open)(2 to 3);
subtype bad_t is arr_t('c' to 'd')('e' to 'f');

type sarr_t is array (character range <>) of integer;
subtype bad2_t is sarr_t('g' to 'h')('i' to 'j');

        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("'e'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("'f'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("('i' to 'j')"),
                "Array constraint cannot be used for integer type 'INTEGER'",
                ErrorCode::IllegalConstraint,
            ),
        ],
    );
}

#[test]
fn typecheck_record_element_constraint() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type rec_t is record
    field : integer_vector;
end record;

subtype good_t is rec_t(field(0 to 1));
subtype bad_t is rec_t(field('a' to 'b'));
subtype bad2_t is rec_t(missing('a' to 'b'));
subtype bad3_t is integer(bad('a' to 'b'));

        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("'a'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("'b'"),
                "character literal does not match integer type 'INTEGER'",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("missing"),
                "No declaration of 'missing' within record type 'rec_t'",
                ErrorCode::Unresolved,
            ),
            Diagnostic::new(
                code.s1("integer(").s1("integer"),
                "Record constraint cannot be used for integer type 'INTEGER'",
                ErrorCode::IllegalConstraint,
            ),
        ],
    );
}

#[test]
fn integer_can_be_used_as_universal_integer() {
    let mut builder = LibraryBuilder::new();
    builder.in_declarative_region(
        "
type arr_t is array (0 to 1) of integer;
constant c0 : arr_t := (others => 0);
constant c1 : integer := c0(integer'(0));
        ",
    );

    let diagnostics = builder.analyze();
    check_no_diagnostics(&diagnostics);
}

#[test]
fn physical_type_range() {
    let mut builder = LibraryBuilder::new();
    let code = builder.in_declarative_region(
        "
type phys_t is range 'a' to 'b'
    units
    phys_unit;
end units;

type phys2_t is range integer'(0) to integer'(0)
    units
    phys_unit2;
end units;

      ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("'a'"),
                "character literal does not match type universal_integer",
                ErrorCode::TypeMismatch,
            ),
            Diagnostic::new(
                code.s1("'b'"),
                "character literal does not match type universal_integer",
                ErrorCode::TypeMismatch,
            ),
        ],
    );
}

#[test]
fn scalar_bit_matching_operators() {
    let mut builder = LibraryBuilder::new();
    builder.in_declarative_region(
        "
constant good1 : bit := '0' ?= '1';
constant good2 : bit := '0' ?/= '1';
constant good3 : bit := '0' ?< '1';
constant good4 : bit := '0' ?<= '1';
constant good5 : bit := '0' ?> '1';
constant good6 : bit := '0' ?>= '1';
        ",
    );

    let diagnostics = builder.analyze();
    check_no_diagnostics(&diagnostics);
}

#[test]
fn bit_vector_matching_operators() {
    let mut builder = LibraryBuilder::new();
    builder.in_declarative_region(
        "
constant good1 : bit := \"01\" ?= \"10\";
constant good2 : bit := \"01\" ?/= \"10\";
constant good3 : bit := \"01\" ?< \"10\";
constant good4 : bit := \"01\" ?<= \"10\";
constant good5 : bit := \"01\" ?> \"10\";
constant good6 : bit := \"01\" ?>= \"10\";
        ",
    );

    let diagnostics = builder.analyze();
    check_no_diagnostics(&diagnostics);
}

#[test]
fn std_ulogic_matching_operators() {
    let mut builder = LibraryBuilder::new();
    builder.add_std_logic_1164();
    builder.code(
        "libname",
        "
library ieee;
use ieee.std_logic_1164.all;

package pkg is
    constant good1s : std_ulogic := '0' ?= '1';
    constant good2s : std_ulogic := '0' ?/= '1';
    constant good3s : std_ulogic := '0' ?< '1';
    constant good4s : std_ulogic := '0' ?<= '1';
    constant good5s : std_ulogic := '0' ?> '1';
    constant good6s : std_ulogic := '0' ?>= '1';

    constant good1v : std_ulogic := \"10\" ?= \"10\";
    constant good2v : std_ulogic := \"10\" ?/= \"10\";
    constant good3v : std_ulogic := \"10\" ?< \"10\";
    constant good4v : std_ulogic := \"10\" ?<= \"10\";
    constant good5v : std_ulogic := \"10\" ?> \"10\";
    constant good6v : std_ulogic := \"10\" ?>= \"10\";
end package;        
",
    );

    let diagnostics = builder.analyze();
    check_no_diagnostics(&diagnostics);
}

// Issue #317
#[test]
fn type_mismatch_in_binary_expression() {
    let mut builder = LibraryBuilder::new();
    let code = builder.code(
        "libname",
        "\
package foo is
    function takes_slv(din : bit_vector) return boolean;
    constant bar : boolean := takes_slv(true) and true;
end package;",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("true"),
            "'true' does not match array type 'BIT_VECTOR'",
            ErrorCode::TypeMismatch,
        )],
    );
}

#[test]
fn conditional_expression_is_typechecked() {
    let mut builder = LibraryBuilder::with_standard(VHDL2019);
    builder.in_declarative_region(
        "
constant cond : boolean := true;
constant good : integer := 1 when cond else 2;
        ",
    );

    let diagnostics = builder.analyze();
    check_no_diagnostics(&diagnostics);
}

#[test]
fn conditional_expression_candidates_must_match_target_type() {
    let mut builder = LibraryBuilder::with_standard(VHDL2019);
    let code = builder.in_declarative_region(
        "
constant cond : boolean := true;
constant bad : integer := 1 when cond else true;
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("else true").s1("true"),
            "'true' does not match integer type 'INTEGER'",
            ErrorCode::TypeMismatch,
        )],
    );
}

#[test]
fn conditional_expression_cannot_be_used_as_index() {
    let mut builder = LibraryBuilder::with_standard(VHDL2019);
    let code = builder.in_declarative_region(
        "
constant cond : boolean := true;
constant arr : integer_vector(0 to 3) := (others => 0);
constant bad : integer := arr(0 when cond else 1);
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("0 when cond else 1"),
            "Conditional expression cannot be used as an index",
            ErrorCode::SyntaxError,
        )],
    );
}

#[test]
fn conditional_expression_index_contents_are_analyzed() {
    let mut builder = LibraryBuilder::with_standard(VHDL2019);
    let code = builder.in_declarative_region(
        "
constant cond : boolean := true;
constant arr : integer_vector(0 to 3) := (others => 0);
constant bad : integer := arr(missing when cond else 1);
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![
            Diagnostic::new(
                code.s1("missing when cond else 1"),
                "Conditional expression cannot be used as an index",
                ErrorCode::SyntaxError,
            ),
            Diagnostic::new(
                code.s1("missing"),
                "No declaration of 'missing'",
                ErrorCode::Unresolved,
            ),
        ],
    );
}

#[test]
fn conditional_expression_cannot_be_type_conversion_argument() {
    let mut builder = LibraryBuilder::with_standard(VHDL2019);
    let code = builder.in_declarative_region(
        "
constant cond : boolean := true;
constant bad : integer := integer(1.0 when cond else 2.0);
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1("1.0 when cond else 2.0"),
            "Conditional expression cannot be the argument of type conversion",
            ErrorCode::SyntaxError,
        )],
    );
}

#[test]
fn conditional_expression_all_branches_disambiguate_overloaded_calls() {
    let mut builder = LibraryBuilder::with_standard(VHDL2019);
    let code = builder.in_declarative_region(
        "
function fun1(arg : integer) return natural is
begin
    return 0;
end function;

function fun1(arg : real) return natural is
begin
    return 0;
end function;

constant cond : boolean := true;
constant bad : natural := fun1(1 when cond else 1.0);
        ",
    );

    let diagnostics = builder.analyze();
    check_diagnostics(
        diagnostics,
        vec![Diagnostic::new(
            code.s1(":= fun1").s1("fun1"),
            "Ambiguous call to 'fun1'",
            ErrorCode::AmbiguousCall,
        )
        .related(
            code.s("fun1", 1),
            "Might be function fun1[INTEGER return NATURAL]",
        )
        .related(
            code.s("fun1", 2),
            "Might be function fun1[REAL return NATURAL]",
        )],
    );
}
