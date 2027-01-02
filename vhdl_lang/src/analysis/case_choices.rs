// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this file,
// You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c) 2027, Olof Kraigher olof.kraigher@gmail.com

use super::analyze::*;
use crate::ast::token_range::WithTokenSpan;
use crate::ast::*;
use crate::data::error_codes::ErrorCode;
use crate::data::DiagnosticHandler;
use crate::named_entity::*;
use itertools::Itertools;

/// The number of missing enumeration literals that are listed by name
const MAX_LISTED_LITERALS: usize = 8;

impl<'a> AnalyzeContext<'a, '_> {
    /// LRM 10.9: The choices of a case statement must cover all values of the
    /// expression's subtype.
    ///
    /// Only literals are evaluated. Nothing is reported when the subtype or any of the
    /// choices depends on something else.
    pub fn check_missing_choices<T>(
        &self,
        expression: &WithTokenSpan<Expression>,
        alternatives: &[Alternative<T>],
        diagnostics: &mut dyn DiagnosticHandler,
    ) {
        if let Some(missing) = self.missing_choices(&expression.item, alternatives) {
            diagnostics.add(
                expression.pos(self.ctx),
                format!("Missing choices: {missing}"),
                ErrorCode::MissingChoices,
            );
        }
    }

    fn missing_choices<T>(
        &self,
        expression: &Expression,
        alternatives: &[Alternative<T>],
    ) -> Option<String> {
        let subtype = self.subtype_of_object(expression)?;
        let base = subtype.base();

        let covered = alternatives
            .iter()
            .flat_map(|alternative| &alternative.choices)
            .map(|choice| match &choice.item {
                Choice::Expression(expr) => {
                    let value = self.literal_value(base, expr)?;
                    Some(ValueRange::new(value, value))
                }
                Choice::DiscreteRange(DiscreteRange::Range(range)) => {
                    self.literal_range(base, range)
                }
                Choice::DiscreteRange(DiscreteRange::Discrete(..)) | Choice::Others => None,
            })
            .collect::<Option<Vec<_>>>()?;

        let gaps = subtype.value_range()?.subtract(covered);
        let first = gaps.first()?;

        if matches!(base.kind(), Type::Enum(_)) {
            let missing = enum_literals(base)
                .zip(0..)
                .filter(|(_, pos)| gaps.iter().any(|gap| gap.contains(*pos)))
                .map(|(literal, _)| literal.designator())
                .collect_vec();
            let listed = missing.iter().take(MAX_LISTED_LITERALS).join(", ");
            Some(match missing.len().saturating_sub(MAX_LISTED_LITERALS) {
                0 => listed,
                more => format!("{listed} and {more} more"),
            })
        } else if first.low == first.high {
            Some(first.low.to_string())
        } else {
            Some(format!("{} to {}", first.low, first.high))
        }
    }

    /// The subtype of an expression that is the name of an object or of a record element
    fn subtype_of_object(&self, expression: &Expression) -> Option<Subtype<'a>> {
        let Expression::Name(name) = expression else {
            return None;
        };
        match self.arena.get(name.get_suffix_reference()?).kind() {
            AnyEntKind::Object(object) => Some(object.subtype),
            AnyEntKind::ElementDeclaration(subtype) => Some(*subtype),
            _ => None,
        }
    }

    /// The values of a range, if both bounds are literals
    pub(super) fn literal_range(&self, base: BaseType<'a>, range: &Range) -> Option<ValueRange> {
        value_range(range, |expr| self.literal_value(base, expr))
    }

    /// The value of an integer literal, or the position of an enumeration literal
    fn literal_value(&self, base: BaseType<'a>, expr: &Expression) -> Option<i128> {
        match base.kind() {
            Type::Integer(_) => integer_literal_value(expr),
            Type::Enum(_) => {
                let designator = match expr {
                    Expression::Name(name) => {
                        let ent = self.arena.get(name.get_suffix_reference()?);
                        is_enum_literal(ent).then(|| ent.designator().clone())?
                    }
                    Expression::Literal(Literal::Character(chr)) => Designator::Character(*chr),
                    _ => return None,
                };
                enum_literals(base)
                    .zip(0..)
                    .find(|(literal, _)| literal.designator() == &designator)
                    .map(|(_, pos)| pos)
            }
            _ => None,
        }
    }
}

/// The values of an integer range, if both bounds are literals
pub(super) fn integer_literal_range(range: &Range) -> Option<ValueRange> {
    value_range(range, integer_literal_value)
}

fn value_range(range: &Range, value: impl Fn(&Expression) -> Option<i128>) -> Option<ValueRange> {
    let Range::Range(range) = range else {
        return None;
    };
    let left = value(&range.left_expr.item)?;
    let right = value(&range.right_expr.item)?;
    Some(match range.direction {
        Direction::Ascending => ValueRange::new(left, right),
        Direction::Descending => ValueRange::new(right, left),
    })
}

/// The value of an integer literal with an optional sign
fn integer_literal_value(expr: &Expression) -> Option<i128> {
    match expr {
        Expression::Literal(Literal::AbstractLiteral(AbstractLiteral::Integer(value))) => {
            Some((*value).into())
        }
        Expression::Unary(op, operand) => {
            let Expression::Literal(_) = operand.item else {
                return None;
            };
            let value = integer_literal_value(&operand.item)?;
            match op.item.item {
                Operator::Minus => Some(-value),
                Operator::Plus => Some(value),
                _ => None,
            }
        }
        _ => None,
    }
}

fn is_enum_literal(ent: EntRef<'_>) -> bool {
    matches!(
        ent.kind(),
        AnyEntKind::Overloaded(Overloaded::EnumLiteral(_))
    )
}

/// The literals of an enumeration type in the order of their position
fn enum_literals<'a>(base: BaseType<'a>) -> impl Iterator<Item = EntRef<'a>> {
    TypeEnt::from(base)
        .inner()
        .implicits
        .iter()
        .copied()
        .filter(|ent| is_enum_literal(ent))
}
