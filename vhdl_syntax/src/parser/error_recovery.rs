// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this file,
// You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c)  2024, Lukas Scheller lukasscheller@icloud.com

use crate::parser::error::SyntaxErrKind;
use crate::parser::Parser;
use crate::syntax::child::{Child, ChildKind};
use crate::syntax::layout_of;
use crate::syntax::meta::{Layout, LayoutItem, LayoutItemKind};
use crate::syntax::NodeKind;
use crate::tokens::{Keyword as Kw, TokenKind};

#[derive(Default)]
pub(crate) struct RecoveryState {
    sync_stack: Vec<NodeKind>,
}

impl RecoveryState {
    pub(crate) fn new() -> RecoveryState {
        RecoveryState {
            sync_stack: Vec::new(),
        }
    }

    /// Does `tok` follow any of the continuations of `tokens`?
    pub(crate) fn is_in_continuation_set(&self, tokens: &[TokenKind], tok: TokenKind) -> bool {
        self.current_node()
            .map(|node| continuation_first(node, tokens))
            .is_some_and(|continuations| continuations.contains(&tok))
    }

    /// Is `tok` somewhere in the follow set of any currently-open node?
    pub(crate) fn is_in_follow_set(&self, tok: TokenKind) -> bool {
        self.sync_stack
            .iter()
            .any(|kind| sync_tokens_for_node_kind(*kind).contains(&tok))
    }

    /// The innermost currently-open node, i.e. the production being parsed.
    pub(crate) fn current_node(&self) -> Option<NodeKind> {
        self.sync_stack.last().copied()
    }

    pub(crate) fn push(&mut self, node: NodeKind) {
        self.sync_stack.push(node);
    }

    pub(crate) fn pop(&mut self) {
        self.sync_stack.pop();
    }
}

impl Parser {
    /// Publish diagnostics and recover when expecting one of several tokens.
    pub(crate) fn expect_tokens_recover(&mut self, expected: impl AsRef<[TokenKind]>) {
        let expected = expected.as_ref();
        debug_assert!(
            !expected.contains(&self.peek_token()),
            "should only be called on an error path ({:?} contains {:?})",
            expected,
            self.peek_token()
        );

        // We're at EoF -> emit an EoF diagnostic
        if self.peek_token().is_eof() {
            self.push_err(SyntaxErrKind::Expected(Child::Token(expected.into())));
            return;
        }

        let mut skipped_any = false;
        loop {
            let tok = self.peek_token();
            // Expected contains the token before we hit recovery or EoF -> Assume garbage input.
            // Each skipped token has already reported itself.
            if expected.contains(&tok) {
                return;
            }

            // We have hit a recovery or EoF token. This means that it was likely only this token that's erroneous
            //
            // recovery should in theory always include EoF; this is simply a cheap safeguard
            // to avoid infinte looping.
            if tok.is_eof()
                || self.recovery.is_in_follow_set(tok)
                || self.recovery.is_in_continuation_set(expected, tok)
            {
                // We found a recovery token at the next position.
                // This means the token is simply missing. If tokens were
                // skipped they have already reported themselves as garbage.
                if !skipped_any {
                    self.push_err(SyntaxErrKind::Expected(Child::Token(expected.into())));
                }
                return;
            }

            // inconclusive. Skip and look at the next token.
            self.skip();
            // Don't push double diagnostics on an unknown token
            if tok != TokenKind::Unknown {
                self.push_err(SyntaxErrKind::Unexpected(ChildKind::Token(tok)));
            }
            skipped_any = true;
        }
    }
}

/// Whether `item` is the slot that `expected` is being parsed into
fn item_is_expected(item: &LayoutItem, expected: &[TokenKind]) -> bool {
    match item.kind {
        LayoutItemKind::Token(k) => expected.contains(&k),
        LayoutItemKind::TokenChoice(ks) => ks.iter().any(|k| expected.contains(k)),
        LayoutItemKind::Node(_) | LayoutItemKind::NodeChoice(_) => {
            let mut first = Vec::new();
            let mut visited = Vec::new();
            first_of_item(item, &mut first, &mut visited);
            !expected.is_empty() && expected.iter().all(|k| first.contains(k))
        }
    }
}

/// set of whatever follows the `expected` slot inside `node`'s layout
fn continuation_first(node: NodeKind, expected: &[TokenKind]) -> Vec<TokenKind> {
    match layout_of(node) {
        Layout::Sequence(seq) => {
            let Some(pos) = seq
                .items
                .iter()
                .position(|item| item_is_expected(item, expected))
            else {
                return Vec::new();
            };

            let mut acc = Vec::new();
            let mut visited = Vec::new();
            for item in &seq.items[pos + 1..] {
                first_of_item(item, &mut acc, &mut visited);
                if !item.optional {
                    break;
                }
            }
            acc
        }
        // In `element (separator element)*` the two slots continue each other: an element is
        // followed by a separator and a separator by the next element
        Layout::List(list) => {
            let mut acc = Vec::new();
            let mut visited = Vec::new();
            if item_is_expected(list.element, expected) {
                first_of_item(list.separator, &mut acc, &mut visited);
            } else if item_is_expected(list.separator, expected) {
                first_of_item(list.element, &mut acc, &mut visited);
            }
            acc
        }
        Layout::Choice(_) => Vec::new(),
    }
}

/// Accumulate the FIRST tokens of a single layout item into `acc`.
fn first_of_item(item: &LayoutItem, acc: &mut Vec<TokenKind>, visited: &mut Vec<NodeKind>) {
    match item.kind {
        LayoutItemKind::Token(k) => acc.push(k),
        LayoutItemKind::TokenChoice(ks) => acc.extend_from_slice(ks),
        LayoutItemKind::Node(n) => first_of_node(n, acc, visited),
        LayoutItemKind::NodeChoice(ns) => {
            for &n in ns {
                first_of_node(n, acc, visited);
            }
        }
    }
}

/// Accumulate the first tokens of `node` into `acc`.
fn first_of_node(node: NodeKind, acc: &mut Vec<TokenKind>, visited: &mut Vec<NodeKind>) {
    if visited.contains(&node) {
        return;
    }
    visited.push(node);
    match layout_of(node) {
        Layout::Choice(choice) => {
            for &option in choice.options {
                first_of_node(option, acc, visited);
            }
        }
        Layout::Sequence(seq) => {
            for item in seq.items {
                first_of_item(item, acc, visited);
                // FIRST stops at the first item that must be present.
                if !item.optional {
                    break;
                }
            }
        }
        Layout::List(list) => {
            first_of_item(list.element, acc, visited);
        }
    }
}

pub(crate) fn sync_tokens_for_node_kind(nk: NodeKind) -> &'static [TokenKind] {
    use TokenKind::*;
    match nk {
        NodeKind::AbsolutePathname
        | NodeKind::EntityDesignatorList
        | NodeKind::EntityNameListAll
        | NodeKind::EntityNameListOthers
        | NodeKind::InstantiationListAll
        | NodeKind::InstantiationListList
        | NodeKind::InstantiationListOthers
        | NodeKind::PackagePathname
        | NodeKind::PackagePath
        | NodeKind::PartialPathname
        | NodeKind::RecordElementList
        | NodeKind::RelativePathname
        | NodeKind::SignalListAll
        | NodeKind::SignalListList
        | NodeKind::SignalListOthers => &[Colon],
        NodeKind::AccessTypeDefinition
        | NodeKind::Assertion
        | NodeKind::BindingIndication
        | NodeKind::ElementArrayModeViewIndication
        | NodeKind::ElementMode
        | NodeKind::ElementRecordModeViewIndication
        | NodeKind::ElseExpression
        | NodeKind::ElseExpressionOrUnaffected
        | NodeKind::WhenElseOrUnaffectedExpression
        | NodeKind::ElseWaveform
        | NodeKind::ConditionalWaveforms
        | NodeKind::ConstrainedArrayDefinition
        | NodeKind::EnumerationTypeDefinition
        | NodeKind::FileOpenInformation
        | NodeKind::FileTypeDefinition
        | NodeKind::NumericTypeDefinition
        | NodeKind::PhysicalTypeDefinition
        | NodeKind::PhysicalTypeDefinitionEpilogue
        | NodeKind::PortMapAspect
        | NodeKind::ProtectedTypeBody
        | NodeKind::ProtectedTypeBodyEpilogue
        | NodeKind::ProtectedTypeDeclaration
        | NodeKind::ProtectedTypeDeclarationEpilogue
        | NodeKind::RecordTypeDefinition
        | NodeKind::RecordTypeDefinitionEpilogue
        | NodeKind::SelectedExpressions
        | NodeKind::SelectedWaveforms
        | NodeKind::TimeoutClause
        | NodeKind::UnboundedArrayDefinition
        | NodeKind::InitialValue => &[SemiColon],
        NodeKind::AllSensitivityList
        | NodeKind::AssociationList
        | NodeKind::ElementResolutionResolutionIndication
        | NodeKind::EntityClassEntryList
        | NodeKind::IndexSubtypeDefinitionList
        | NodeKind::InterfaceList
        | NodeKind::InterfaceElementList
        | NodeKind::InterfacePackageGenericMapAspectAssociations
        | NodeKind::InterfacePackageGenericMapAspectBox
        | NodeKind::InterfacePackageGenericMapAspectDefault
        | NodeKind::RecordResolution
        | NodeKind::RecordResolutionElementResolution
        | NodeKind::SensitivityList
        | NodeKind::DiscreteRangeList
        | NodeKind::EnumerationList
        | NodeKind::ElementAssociationList => &[RightPar],
        NodeKind::ArchitectureBody
        | NodeKind::ArchitectureEpilogue
        | NodeKind::ConfigurationDeclaration
        | NodeKind::ConfigurationDeclarationEpilogue
        | NodeKind::ContextDeclaration
        | NodeKind::ContextDeclarationEpilogue
        | NodeKind::DesignUnit
        | NodeKind::EntityDeclaration
        | NodeKind::EntityDeclarationEpilogue
        | NodeKind::PackageInstantiationDeclarationPrimaryUnit
        | NodeKind::PrimaryUnitPackageDeclaration
        | NodeKind::SecondaryUnitPackageBody => &[
            Eof,
            Keyword(Kw::Library),
            Keyword(Kw::Context),
            Keyword(Kw::Use),
            Keyword(Kw::Entity),
            Keyword(Kw::Configuration),
            Keyword(Kw::Package),
            Keyword(Kw::Architecture),
        ],
        NodeKind::BlockConfiguration
        | NodeKind::BlockConfigurationEpilogue
        | NodeKind::BlockConfigurationItem
        | NodeKind::CaseGenerateAlternative
        | NodeKind::CaseStatementAlternative
        | NodeKind::ComponentConfiguration
        | NodeKind::ElementDeclaration
        | NodeKind::IfGenerateElse
        | NodeKind::IfStatementElse
        | NodeKind::ModeViewElementDefinition
        | NodeKind::SecondaryUnitDeclaration
        | NodeKind::UnitDeclarations => &[Keyword(Kw::End)],
        NodeKind::EntitySpecification => &[Keyword(Kw::Is)],
        NodeKind::ForScheme | NodeKind::WhileScheme => &[Keyword(Kw::Loop)],
        NodeKind::GuardedSignalSpecification => &[Keyword(Kw::After)],
        NodeKind::IndexConstraint => &[Keyword(Kw::Of)],
        NodeKind::InterfacePackageDeclarationPreamble => &[Keyword(Kw::New)],
        NodeKind::ActualPart
        | NodeKind::ActualPartExpression
        | NodeKind::ActualPartOpen
        | NodeKind::ActualPartSubtypeIndication
        | NodeKind::ArrayIndexIncompleteTypeList
        | NodeKind::AssociationElement
        | NodeKind::ElementAssociation
        | NodeKind::EntityClassEntry
        | NodeKind::IndexSubtypeDefinition
        | NodeKind::RecordElementResolution => &[Comma, RightPar],
        NodeKind::Aggregate
        | NodeKind::AggregateTarget
        | NodeKind::NameTarget
        | NodeKind::CaseStatementPreamble => &[Keyword(Kw::End), Keyword(Kw::When)],
        NodeKind::ConditionClause => &[Keyword(Kw::For), SemiColon],
        NodeKind::ElseWhenExpression
        | NodeKind::ElseWhenExpressionOrUnaffected
        | NodeKind::WhenExpression
        | NodeKind::WhenExpressionOrUnaffected
        | NodeKind::WhenWaveform
        | NodeKind::ElseWhenWaveform => &[Keyword(Kw::Else), SemiColon],
        NodeKind::EntityDesignator => &[Colon, Comma],
        NodeKind::FunctionSpecification | NodeKind::ProcedureSpecification => {
            &[Keyword(Kw::Is), SemiColon]
        }
        NodeKind::IdentifierList | NodeKind::LogicalNameList => &[Colon, SemiColon],
        NodeKind::IfGenerateElsif | NodeKind::IfStatementElsif => {
            &[Keyword(Kw::Else), Keyword(Kw::End)]
        }
        NodeKind::InterfaceObjectDeclaration
        | NodeKind::SimpleModeIndication
        | NodeKind::RecordModeViewIndication
        | NodeKind::ArrayModeViewIndication
        | NodeKind::ModeViewSubtype
        | NodeKind::InterfaceTypeDeclaration
        | NodeKind::InterfaceTypeDefinition
        | NodeKind::InterfaceFileDeclaration
        | NodeKind::InterfacePackageDeclaration
        | NodeKind::InterfacePackageGenericMapAspect
        | NodeKind::InterfaceSubprogramDeclaration
        | NodeKind::InterfaceSubprogramDefaultBox
        | NodeKind::InterfaceSubprogramDefaultName => &[RightPar, SemiColon],
        NodeKind::PackageInstantiationPreamble
        | NodeKind::SubprogramInstantiationDeclarationPreamble => {
            &[Keyword(Kw::Generic), SemiColon]
        }
        NodeKind::ParameterSpecification => &[Keyword(Kw::Generate), Keyword(Kw::Loop)],
        NodeKind::ModeViewDeclarationPreamble | NodeKind::PrimaryUnitDeclaration => {
            &[Identifier, Keyword(Kw::End)]
        }
        NodeKind::SelectedExpressionItem | NodeKind::SelectedWaveformItem => &[Comma, SemiColon],
        NodeKind::UnaffectedWaveform | NodeKind::WaveformElements => {
            &[Keyword(Kw::When), SemiColon]
        }
        NodeKind::VerificationUnitBinding
        | NodeKind::VerificationUnitBindingIndication
        | NodeKind::VerificationUnitList => &[Keyword(Kw::End), SemiColon],
        NodeKind::ArchitectureStatementPart
        | NodeKind::AssertionStatement
        | NodeKind::BlockEpilogue
        | NodeKind::BlockStatement
        | NodeKind::BlockStatementPart
        | NodeKind::CaseGenerateStatement
        | NodeKind::CaseStatement
        | NodeKind::CaseStatementEpilogue
        | NodeKind::ComponentInstantiationStatement
        | NodeKind::ConcurrentAssertionStatement
        | NodeKind::ConcurrentConditionalSignalAssignment
        | NodeKind::ConcurrentProcedureCallOrComponentInstantiationStatement
        | NodeKind::ConcurrentProcedureCallStatement
        | NodeKind::ConcurrentSelectedSignalAssignment
        | NodeKind::ConcurrentSimpleSignalAssignment
        | NodeKind::ExitStatement
        | NodeKind::ForGenerateStatement
        | NodeKind::GenerateEpilogue
        | NodeKind::GenerateStatementBody
        | NodeKind::GenerateBodyEpilogue
        | NodeKind::IfGenerateStatement
        | NodeKind::IfStatement
        | NodeKind::IfStatementEpilogue
        | NodeKind::LoopStatement
        | NodeKind::LoopStatementEpilogue
        | NodeKind::NextStatement
        | NodeKind::NullStatement
        | NodeKind::ProcedureCallStatement
        | NodeKind::EntityStatementPart
        | NodeKind::EntityStatements
        | NodeKind::ProcessStatement
        | NodeKind::ProcessEpilogue
        | NodeKind::ProcessStatementPart
        | NodeKind::ReportStatement
        | NodeKind::PlainReturnStatement
        | NodeKind::ValueReturnStatement
        | NodeKind::ConditionalSignalAssignment
        | NodeKind::SelectedForceAssignment
        | NodeKind::SelectedVariableAssignment
        | NodeKind::SelectedWaveformAssignment
        | NodeKind::SequenceOfStatements
        | NodeKind::SequentialBlockEpilogue
        | NodeKind::SequentialBlockStatement
        | NodeKind::SequentialBlockStatementPart
        | NodeKind::SimpleForceAssignment
        | NodeKind::SimpleReleaseAssignment
        | NodeKind::SimpleVariableAssignment
        | NodeKind::SimpleWaveformAssignment
        | NodeKind::SubprogramStatementPart
        | NodeKind::WaitStatement => &[Keyword(Kw::Else), Keyword(Kw::Elsif), Keyword(Kw::End)],
        NodeKind::BlockConfigurationPreamble => {
            &[Keyword(Kw::End), Keyword(Kw::For), Keyword(Kw::Use)]
        }
        NodeKind::ComponentDeclarationPreamble => {
            &[Keyword(Kw::End), Keyword(Kw::Generic), Keyword(Kw::Port)]
        }
        NodeKind::InstantiatedComponent
        | NodeKind::InstantiatedConfiguration
        | NodeKind::EntityConfigurationAspect
        | NodeKind::EntityEntityAspect
        | NodeKind::InstantiatedEntity
        | NodeKind::EntityOpenAspect => &[Keyword(Kw::Generic), Keyword(Kw::Port), SemiColon],
        NodeKind::NameList | NodeKind::SensitivityClause => {
            &[Keyword(Kw::For), Keyword(Kw::Until), SemiColon]
        }
        NodeKind::TypeMarkList => &[Keyword(Kw::Return), RightSquare],
        // `end package body` with the `body` missing must not swallow the simple name or the
        // semicolon that follow the pair.
        NodeKind::EndPackageBody => &[Identifier, SemiColon],
        NodeKind::RecordTypeDefinitionPreamble => &[Comma, Identifier, Keyword(Kw::End)],
        NodeKind::WaveformElement => &[Comma, Keyword(Kw::When), SemiColon],
        NodeKind::ContextDeclarationPreamble => &[
            Keyword(Kw::Context),
            Keyword(Kw::End),
            Keyword(Kw::Library),
            Keyword(Kw::Use),
        ],
        NodeKind::SelectedAssignmentPreamble => {
            &[CharacterLiteral, Identifier, LeftPar, LtLt, StringLiteral]
        }
        NodeKind::Signature => &[Colon, Comma, Keyword(Kw::Generic), SemiColon, Tick],
        NodeKind::SubprogramHeader => &[
            Keyword(Kw::Is),
            Keyword(Kw::Parameter),
            Keyword(Kw::Return),
            LeftPar,
            SemiColon,
        ],
        NodeKind::NameResolutionIndication => &[
            CharacterLiteral,
            Comma,
            Identifier,
            LtLt,
            RightPar,
            StringLiteral,
        ],
        NodeKind::SubprogramHeaderGenericClause => &[
            Keyword(Kw::Generic),
            Keyword(Kw::Is),
            Keyword(Kw::Parameter),
            Keyword(Kw::Return),
            LeftPar,
            SemiColon,
        ],
        NodeKind::ContextClause
        | NodeKind::ContextReference
        | NodeKind::LibraryClause
        | NodeKind::UseClauseContextItem => &[
            Keyword(Kw::Architecture),
            Keyword(Kw::Configuration),
            Keyword(Kw::Context),
            Keyword(Kw::End),
            Keyword(Kw::Entity),
            Keyword(Kw::Package),
        ],
        NodeKind::ComponentConfigurationPreamble | NodeKind::ComponentSpecification => &[
            Keyword(Kw::Configuration),
            Keyword(Kw::End),
            Keyword(Kw::Entity),
            Keyword(Kw::For),
            Keyword(Kw::Generic),
            Keyword(Kw::Open),
            Keyword(Kw::Port),
            Keyword(Kw::Use),
        ],
        NodeKind::InterfaceFunctionSpecification | NodeKind::InterfaceProcedureSpecification => &[
            BOX,
            CharacterLiteral,
            Identifier,
            Keyword(Kw::Is),
            LtLt,
            RightPar,
            SemiColon,
            StringLiteral,
        ],
        NodeKind::ParameterList => &[
            BOX,
            CharacterLiteral,
            Identifier,
            Keyword(Kw::Is),
            Keyword(Kw::Return),
            LtLt,
            RightPar,
            SemiColon,
            StringLiteral,
        ],
        NodeKind::CaseStatementAlternativePreamble | NodeKind::LoopStatementPreamble => &[
            CharacterLiteral,
            Identifier,
            Keyword(Kw::Assert),
            Keyword(Kw::Case),
            Keyword(Kw::End),
            Keyword(Kw::Exit),
            Keyword(Kw::If),
            Keyword(Kw::With),
            LeftPar,
            LtLt,
            StringLiteral,
        ],
        NodeKind::IfStatementPreamble => &[
            CharacterLiteral,
            Identifier,
            Keyword(Kw::Assert),
            Keyword(Kw::Case),
            Keyword(Kw::Else),
            Keyword(Kw::Elsif),
            Keyword(Kw::End),
            Keyword(Kw::Exit),
            Keyword(Kw::If),
            Keyword(Kw::With),
            LeftPar,
            LtLt,
            StringLiteral,
        ],
        NodeKind::AliasDeclaration
        | NodeKind::AttributeDeclaration
        | NodeKind::AttributeSpecification
        | NodeKind::ComponentConfigurationEpilogue
        | NodeKind::ComponentDeclaration
        | NodeKind::ComponentDeclarationEpilogue
        | NodeKind::CompoundConfigurationSpecification
        | NodeKind::ConstantDeclaration
        | NodeKind::ArchitectureDeclarativePart
        | NodeKind::BlockDeclarativePart
        | NodeKind::ConfigurationDeclarativePart
        | NodeKind::EntityDeclarativePart
        | NodeKind::PackageBodyDeclarativePart
        | NodeKind::PackageDeclarativePart
        | NodeKind::ProcessDeclarativePart
        | NodeKind::ProtectedTypeBodyDeclarativePart
        | NodeKind::ProtectedTypeDeclarativePart
        | NodeKind::SequentialBlockDeclarativePart
        | NodeKind::SubprogramDeclarativePart
        | NodeKind::DisconnectionSpecification
        | NodeKind::FileDeclaration
        | NodeKind::FullTypeDeclaration
        | NodeKind::GroupDeclaration
        | NodeKind::GroupTemplateDeclaration
        | NodeKind::IncompleteTypeDeclaration
        | NodeKind::ModeViewDeclaration
        | NodeKind::ModeViewDeclarationEpilogue
        | NodeKind::PackageBodyDeclaration
        | NodeKind::PackageDeclarationItem
        | NodeKind::PackageInstantiationDeclarationItem
        | NodeKind::SignalDeclaration
        | NodeKind::SimpleConfigurationSpecification
        | NodeKind::SubprogramBody
        | NodeKind::SubprogramBodyEpilogue
        | NodeKind::SubprogramDeclaration
        | NodeKind::SubprogramInstantiationDeclaration
        | NodeKind::SubtypeDeclaration
        | NodeKind::UseClauseDeclaration
        | NodeKind::VariableDeclaration => &[
            CharacterLiteral,
            Identifier,
            Keyword(Kw::Assert),
            Keyword(Kw::Begin),
            Keyword(Kw::Else),
            Keyword(Kw::Elsif),
            Keyword(Kw::End),
            Keyword(Kw::For),
            Keyword(Kw::If),
            Keyword(Kw::Postponed),
            Keyword(Kw::Use),
            Keyword(Kw::With),
            LeftPar,
            LtLt,
            StringLiteral,
        ],
        NodeKind::DeclarationStatementSeparator => &[
            CharacterLiteral,
            Identifier,
            Keyword(Kw::Assert),
            Keyword(Kw::Case),
            Keyword(Kw::Else),
            Keyword(Kw::Elsif),
            Keyword(Kw::End),
            Keyword(Kw::Exit),
            Keyword(Kw::For),
            Keyword(Kw::If),
            Keyword(Kw::Postponed),
            Keyword(Kw::With),
            LeftPar,
            LtLt,
            StringLiteral,
        ],
        NodeKind::PackageDeclaration
        | NodeKind::PackageBody
        | NodeKind::PackageBodyEpilogue
        | NodeKind::PackageEpilogue
        | NodeKind::PackageInstantiationDeclaration => &[
            CharacterLiteral,
            Eof,
            Identifier,
            Keyword(Kw::Assert),
            Keyword(Kw::Begin),
            Keyword(Kw::Else),
            Keyword(Kw::Elsif),
            Keyword(Kw::End),
            Keyword(Kw::For),
            Keyword(Kw::If),
            Keyword(Kw::Postponed),
            Keyword(Kw::Use),
            Keyword(Kw::With),
            LeftPar,
            LtLt,
            StringLiteral,
        ],
        NodeKind::ConfigurationDeclarationPreamble => &[
            Keyword(Kw::Alias),
            Keyword(Kw::Attribute),
            Keyword(Kw::Component),
            Keyword(Kw::Constant),
            Keyword(Kw::Disconnect),
            Keyword(Kw::File),
            Keyword(Kw::For),
            Keyword(Kw::Function),
            Keyword(Kw::Group),
            Keyword(Kw::Impure),
            Keyword(Kw::Package),
            Keyword(Kw::Procedure),
            Keyword(Kw::Pure),
            Keyword(Kw::Shared),
            Keyword(Kw::Signal),
            Keyword(Kw::Subtype),
            Keyword(Kw::Type),
            Keyword(Kw::Use),
            Keyword(Kw::Variable),
        ],
        NodeKind::ArchitecturePreamble
        | NodeKind::BlockHeader
        | NodeKind::ProcessPreamble
        | NodeKind::SequentialBlockPreamble
        | NodeKind::SubprogramBodyPreamble => &[
            Keyword(Kw::Alias),
            Keyword(Kw::Attribute),
            Keyword(Kw::Begin),
            Keyword(Kw::Component),
            Keyword(Kw::Constant),
            Keyword(Kw::Disconnect),
            Keyword(Kw::File),
            Keyword(Kw::For),
            Keyword(Kw::Function),
            Keyword(Kw::Group),
            Keyword(Kw::Impure),
            Keyword(Kw::Package),
            Keyword(Kw::Procedure),
            Keyword(Kw::Pure),
            Keyword(Kw::Shared),
            Keyword(Kw::Signal),
            Keyword(Kw::Subtype),
            Keyword(Kw::Type),
            Keyword(Kw::Use),
            Keyword(Kw::Variable),
            Keyword(Kw::View),
        ],
        NodeKind::PackageBodyPreamble
        | NodeKind::PackageHeader
        | NodeKind::ProtectedTypeBodyPreamble
        | NodeKind::ProtectedPreamble => &[
            Keyword(Kw::Alias),
            Keyword(Kw::Attribute),
            Keyword(Kw::Component),
            Keyword(Kw::Constant),
            Keyword(Kw::Disconnect),
            Keyword(Kw::End),
            Keyword(Kw::File),
            Keyword(Kw::For),
            Keyword(Kw::Function),
            Keyword(Kw::Group),
            Keyword(Kw::Impure),
            Keyword(Kw::Package),
            Keyword(Kw::Procedure),
            Keyword(Kw::Pure),
            Keyword(Kw::Shared),
            Keyword(Kw::Signal),
            Keyword(Kw::Subtype),
            Keyword(Kw::Type),
            Keyword(Kw::Use),
            Keyword(Kw::Variable),
            Keyword(Kw::View),
        ],
        NodeKind::UseClause => &[
            CharacterLiteral,
            Identifier,
            Keyword(Kw::Architecture),
            Keyword(Kw::Assert),
            Keyword(Kw::Begin),
            Keyword(Kw::Configuration),
            Keyword(Kw::Context),
            Keyword(Kw::Else),
            Keyword(Kw::Elsif),
            Keyword(Kw::End),
            Keyword(Kw::Entity),
            Keyword(Kw::For),
            Keyword(Kw::If),
            Keyword(Kw::Package),
            Keyword(Kw::Postponed),
            Keyword(Kw::Use),
            Keyword(Kw::With),
            LeftPar,
            LtLt,
            StringLiteral,
        ],
        NodeKind::InertialDelayMechanism | NodeKind::TransportDelayMechanism => &[
            AbstractLiteral,
            BitStringLiteral,
            CharacterLiteral,
            Identifier,
            Keyword(Kw::Abs),
            Keyword(Kw::And),
            Keyword(Kw::Nand),
            Keyword(Kw::New),
            Keyword(Kw::Nor),
            Keyword(Kw::Not),
            Keyword(Kw::Null),
            Keyword(Kw::Or),
            Keyword(Kw::Unaffected),
            Keyword(Kw::Xnor),
            Keyword(Kw::Xor),
            LeftPar,
            LtLt,
            Minus,
            Plus,
            QueQue,
            SemiColon,
            StringLiteral,
        ],
        NodeKind::BlockPreamble => &[
            Keyword(Kw::Alias),
            Keyword(Kw::Attribute),
            Keyword(Kw::Begin),
            Keyword(Kw::Component),
            Keyword(Kw::Constant),
            Keyword(Kw::Disconnect),
            Keyword(Kw::File),
            Keyword(Kw::For),
            Keyword(Kw::Function),
            Keyword(Kw::Generic),
            Keyword(Kw::Group),
            Keyword(Kw::Impure),
            Keyword(Kw::Package),
            Keyword(Kw::Port),
            Keyword(Kw::Procedure),
            Keyword(Kw::Pure),
            Keyword(Kw::Shared),
            Keyword(Kw::Signal),
            Keyword(Kw::Subtype),
            Keyword(Kw::Type),
            Keyword(Kw::Use),
            Keyword(Kw::Variable),
            Keyword(Kw::View),
        ],
        NodeKind::Choices => &[
            AbstractLiteral,
            BitStringLiteral,
            CharacterLiteral,
            Comma,
            Identifier,
            Keyword(Kw::Abs),
            Keyword(Kw::And),
            Keyword(Kw::Nand),
            Keyword(Kw::New),
            Keyword(Kw::Nor),
            Keyword(Kw::Not),
            Keyword(Kw::Null),
            Keyword(Kw::Or),
            Keyword(Kw::Xnor),
            Keyword(Kw::Xor),
            LeftPar,
            LtLt,
            Minus,
            Plus,
            QueQue,
            RightArrow,
            SemiColon,
            StringLiteral,
        ],
        NodeKind::PackagePreamble => &[
            Keyword(Kw::Alias),
            Keyword(Kw::Attribute),
            Keyword(Kw::Component),
            Keyword(Kw::Constant),
            Keyword(Kw::Disconnect),
            Keyword(Kw::End),
            Keyword(Kw::File),
            Keyword(Kw::For),
            Keyword(Kw::Function),
            Keyword(Kw::Generic),
            Keyword(Kw::Group),
            Keyword(Kw::Impure),
            Keyword(Kw::Package),
            Keyword(Kw::Procedure),
            Keyword(Kw::Pure),
            Keyword(Kw::Shared),
            Keyword(Kw::Signal),
            Keyword(Kw::Subtype),
            Keyword(Kw::Type),
            Keyword(Kw::Use),
            Keyword(Kw::Variable),
            Keyword(Kw::View),
            SemiColon,
        ],
        NodeKind::DiscreteRangeChoice | NodeKind::OthersChoice => &[
            AbstractLiteral,
            Bar,
            BitStringLiteral,
            CharacterLiteral,
            Comma,
            Identifier,
            Keyword(Kw::Abs),
            Keyword(Kw::And),
            Keyword(Kw::Nand),
            Keyword(Kw::New),
            Keyword(Kw::Nor),
            Keyword(Kw::Not),
            Keyword(Kw::Null),
            Keyword(Kw::Or),
            Keyword(Kw::Xnor),
            Keyword(Kw::Xor),
            LeftPar,
            LtLt,
            Minus,
            Plus,
            QueQue,
            RightArrow,
            SemiColon,
            StringLiteral,
        ],
        NodeKind::GenericMapAspect => &[
            Keyword(Kw::Alias),
            Keyword(Kw::Attribute),
            Keyword(Kw::Component),
            Keyword(Kw::Constant),
            Keyword(Kw::Disconnect),
            Keyword(Kw::End),
            Keyword(Kw::File),
            Keyword(Kw::For),
            Keyword(Kw::Function),
            Keyword(Kw::Group),
            Keyword(Kw::Impure),
            Keyword(Kw::Is),
            Keyword(Kw::Package),
            Keyword(Kw::Parameter),
            Keyword(Kw::Port),
            Keyword(Kw::Procedure),
            Keyword(Kw::Pure),
            Keyword(Kw::Return),
            Keyword(Kw::Shared),
            Keyword(Kw::Signal),
            Keyword(Kw::Subtype),
            Keyword(Kw::Type),
            Keyword(Kw::Use),
            Keyword(Kw::Variable),
            LeftPar,
            SemiColon,
        ],
        NodeKind::SubtypeIndication => &[
            AbstractLiteral,
            BitStringLiteral,
            CharacterLiteral,
            ColonEq,
            Comma,
            GtGt,
            Identifier,
            Keyword(Kw::Abs),
            Keyword(Kw::And),
            Keyword(Kw::Bus),
            Keyword(Kw::Is),
            Keyword(Kw::Nand),
            Keyword(Kw::New),
            Keyword(Kw::Nor),
            Keyword(Kw::Not),
            Keyword(Kw::Null),
            Keyword(Kw::Open),
            Keyword(Kw::Or),
            Keyword(Kw::Register),
            Keyword(Kw::Xnor),
            Keyword(Kw::Xor),
            LeftPar,
            LtLt,
            Minus,
            Plus,
            QueQue,
            RightPar,
            SemiColon,
            StringLiteral,
        ],
        NodeKind::EntityHeader | NodeKind::ForGeneratePreamble => &[
            CharacterLiteral,
            Identifier,
            Keyword(Kw::Alias),
            Keyword(Kw::Assert),
            Keyword(Kw::Attribute),
            Keyword(Kw::Begin),
            Keyword(Kw::Component),
            Keyword(Kw::Constant),
            Keyword(Kw::Disconnect),
            Keyword(Kw::End),
            Keyword(Kw::File),
            Keyword(Kw::For),
            Keyword(Kw::Function),
            Keyword(Kw::Group),
            Keyword(Kw::If),
            Keyword(Kw::Impure),
            Keyword(Kw::Package),
            Keyword(Kw::Postponed),
            Keyword(Kw::Procedure),
            Keyword(Kw::Pure),
            Keyword(Kw::Shared),
            Keyword(Kw::Signal),
            Keyword(Kw::Subtype),
            Keyword(Kw::Type),
            Keyword(Kw::Use),
            Keyword(Kw::Variable),
            Keyword(Kw::With),
            LeftPar,
            LtLt,
            StringLiteral,
        ],
        NodeKind::PortClause => &[
            CharacterLiteral,
            Identifier,
            Keyword(Kw::Alias),
            Keyword(Kw::Assert),
            Keyword(Kw::Attribute),
            Keyword(Kw::Begin),
            Keyword(Kw::Component),
            Keyword(Kw::Constant),
            Keyword(Kw::Disconnect),
            Keyword(Kw::End),
            Keyword(Kw::File),
            Keyword(Kw::For),
            Keyword(Kw::Function),
            Keyword(Kw::Group),
            Keyword(Kw::If),
            Keyword(Kw::Impure),
            Keyword(Kw::Package),
            Keyword(Kw::Port),
            Keyword(Kw::Postponed),
            Keyword(Kw::Procedure),
            Keyword(Kw::Pure),
            Keyword(Kw::Shared),
            Keyword(Kw::Signal),
            Keyword(Kw::Subtype),
            Keyword(Kw::Type),
            Keyword(Kw::Use),
            Keyword(Kw::Variable),
            Keyword(Kw::With),
            LeftPar,
            LtLt,
            StringLiteral,
        ],
        NodeKind::EntityDeclarationPreamble => &[
            CharacterLiteral,
            Identifier,
            Keyword(Kw::Alias),
            Keyword(Kw::Assert),
            Keyword(Kw::Attribute),
            Keyword(Kw::Begin),
            Keyword(Kw::Component),
            Keyword(Kw::Constant),
            Keyword(Kw::Disconnect),
            Keyword(Kw::End),
            Keyword(Kw::File),
            Keyword(Kw::For),
            Keyword(Kw::Function),
            Keyword(Kw::Generic),
            Keyword(Kw::Group),
            Keyword(Kw::If),
            Keyword(Kw::Impure),
            Keyword(Kw::Package),
            Keyword(Kw::Port),
            Keyword(Kw::Postponed),
            Keyword(Kw::Procedure),
            Keyword(Kw::Pure),
            Keyword(Kw::Shared),
            Keyword(Kw::Signal),
            Keyword(Kw::Subtype),
            Keyword(Kw::Type),
            Keyword(Kw::Use),
            Keyword(Kw::Variable),
            Keyword(Kw::With),
            LeftPar,
            LtLt,
            StringLiteral,
        ],
        NodeKind::IfGenerateIf => &[
            CharacterLiteral,
            Identifier,
            Keyword(Kw::Alias),
            Keyword(Kw::Assert),
            Keyword(Kw::Attribute),
            Keyword(Kw::Begin),
            Keyword(Kw::Component),
            Keyword(Kw::Constant),
            Keyword(Kw::Disconnect),
            Keyword(Kw::Else),
            Keyword(Kw::Elsif),
            Keyword(Kw::End),
            Keyword(Kw::File),
            Keyword(Kw::For),
            Keyword(Kw::Function),
            Keyword(Kw::Group),
            Keyword(Kw::If),
            Keyword(Kw::Impure),
            Keyword(Kw::Package),
            Keyword(Kw::Postponed),
            Keyword(Kw::Procedure),
            Keyword(Kw::Pure),
            Keyword(Kw::Shared),
            Keyword(Kw::Signal),
            Keyword(Kw::Subtype),
            Keyword(Kw::Type),
            Keyword(Kw::Use),
            Keyword(Kw::Variable),
            Keyword(Kw::With),
            LeftPar,
            LtLt,
            StringLiteral,
        ],
        NodeKind::GenericClause => &[
            CharacterLiteral,
            Identifier,
            Keyword(Kw::Alias),
            Keyword(Kw::Assert),
            Keyword(Kw::Attribute),
            Keyword(Kw::Begin),
            Keyword(Kw::Component),
            Keyword(Kw::Constant),
            Keyword(Kw::Disconnect),
            Keyword(Kw::End),
            Keyword(Kw::File),
            Keyword(Kw::For),
            Keyword(Kw::Function),
            Keyword(Kw::Generic),
            Keyword(Kw::Group),
            Keyword(Kw::If),
            Keyword(Kw::Impure),
            Keyword(Kw::Package),
            Keyword(Kw::Port),
            Keyword(Kw::Postponed),
            Keyword(Kw::Procedure),
            Keyword(Kw::Pure),
            Keyword(Kw::Shared),
            Keyword(Kw::Signal),
            Keyword(Kw::Subtype),
            Keyword(Kw::Type),
            Keyword(Kw::Use),
            Keyword(Kw::Variable),
            Keyword(Kw::With),
            LeftPar,
            LtLt,
            SemiColon,
            StringLiteral,
        ],
        NodeKind::StmtLabel => &[
            AbstractLiteral,
            BitStringLiteral,
            CharacterLiteral,
            Identifier,
            Keyword(Kw::Abs),
            Keyword(Kw::And),
            Keyword(Kw::Assert),
            Keyword(Kw::Block),
            Keyword(Kw::Case),
            Keyword(Kw::Component),
            Keyword(Kw::Configuration),
            Keyword(Kw::Entity),
            Keyword(Kw::Exit),
            Keyword(Kw::For),
            Keyword(Kw::Generate),
            Keyword(Kw::If),
            Keyword(Kw::Loop),
            Keyword(Kw::Nand),
            Keyword(Kw::New),
            Keyword(Kw::Next),
            Keyword(Kw::Nor),
            Keyword(Kw::Not),
            Keyword(Kw::Null),
            Keyword(Kw::Or),
            Keyword(Kw::Others),
            Keyword(Kw::Postponed),
            Keyword(Kw::Process),
            Keyword(Kw::Report),
            Keyword(Kw::Return),
            Keyword(Kw::Wait),
            Keyword(Kw::While),
            Keyword(Kw::With),
            Keyword(Kw::Xnor),
            Keyword(Kw::Xor),
            LeftPar,
            LtLt,
            Minus,
            Plus,
            QueQue,
            RightArrow,
            StringLiteral,
        ],
        NodeKind::SubtypeIndicationAllocator
        | NodeKind::QualifiedExpressionAllocator
        | NodeKind::AttributeName
        | NodeKind::BinaryExpression
        | NodeKind::SimpleRange
        | NodeKind::LiteralExpression
        | NodeKind::Name
        | NodeKind::NameExpression
        | NodeKind::ParenthesizedExpressionOrAggregate
        | NodeKind::ParenthesizedExpressionList
        | NodeKind::ParenthesizedDiscreteRange
        | NodeKind::FunctionCall
        | NodeKind::PhysicalLiteral
        | NodeKind::PhysicalLiteralExpression
        | NodeKind::QualifiedExpression
        | NodeKind::RangeConstraint
        | NodeKind::SelectedName
        | NodeKind::UnaryExpression => &[
            AbstractLiteral,
            BOX,
            Bar,
            BitStringLiteral,
            CharacterLiteral,
            Colon,
            ColonEq,
            Comma,
            Concat,
            Div,
            EQ,
            GT,
            GTE,
            GtGt,
            Identifier,
            Keyword(Kw::Abs),
            Keyword(Kw::After),
            Keyword(Kw::And),
            Keyword(Kw::Bus),
            Keyword(Kw::Configuration),
            Keyword(Kw::Downto),
            Keyword(Kw::Else),
            Keyword(Kw::End),
            Keyword(Kw::Entity),
            Keyword(Kw::For),
            Keyword(Kw::Generate),
            Keyword(Kw::Generic),
            Keyword(Kw::Inertial),
            Keyword(Kw::Is),
            Keyword(Kw::Loop),
            Keyword(Kw::Mod),
            Keyword(Kw::Nand),
            Keyword(Kw::New),
            Keyword(Kw::Nor),
            Keyword(Kw::Not),
            Keyword(Kw::Null),
            Keyword(Kw::Open),
            Keyword(Kw::Or),
            Keyword(Kw::Port),
            Keyword(Kw::Range),
            Keyword(Kw::Register),
            Keyword(Kw::Rem),
            Keyword(Kw::Report),
            Keyword(Kw::Return),
            Keyword(Kw::Rol),
            Keyword(Kw::Ror),
            Keyword(Kw::Select),
            Keyword(Kw::Severity),
            Keyword(Kw::Sla),
            Keyword(Kw::Sll),
            Keyword(Kw::Sra),
            Keyword(Kw::Srl),
            Keyword(Kw::Then),
            Keyword(Kw::To),
            Keyword(Kw::Units),
            Keyword(Kw::Until),
            Keyword(Kw::Use),
            Keyword(Kw::When),
            Keyword(Kw::Xnor),
            Keyword(Kw::Xor),
            LT,
            LTE,
            LeftPar,
            LeftSquare,
            LtLt,
            Minus,
            NE,
            Plus,
            Pow,
            QueEQ,
            QueGT,
            QueGTE,
            QueLT,
            QueLTE,
            QueNE,
            QueQue,
            RightArrow,
            RightPar,
            RightSquare,
            SemiColon,
            StringLiteral,
            Tick,
            Times,
        ],
        NodeKind::ExternalConstantName
        | NodeKind::ExternalSignalName
        | NodeKind::ExternalVariableName
        | NodeKind::NameDesignatorPrefix => &[
            AbstractLiteral,
            BOX,
            Bar,
            BitStringLiteral,
            CharacterLiteral,
            Colon,
            ColonEq,
            Comma,
            Concat,
            Div,
            Dot,
            EQ,
            GT,
            GTE,
            GtGt,
            Identifier,
            Keyword(Kw::Abs),
            Keyword(Kw::After),
            Keyword(Kw::And),
            Keyword(Kw::Bus),
            Keyword(Kw::Configuration),
            Keyword(Kw::Downto),
            Keyword(Kw::Else),
            Keyword(Kw::End),
            Keyword(Kw::Entity),
            Keyword(Kw::For),
            Keyword(Kw::Generate),
            Keyword(Kw::Generic),
            Keyword(Kw::Inertial),
            Keyword(Kw::Is),
            Keyword(Kw::Loop),
            Keyword(Kw::Mod),
            Keyword(Kw::Nand),
            Keyword(Kw::New),
            Keyword(Kw::Nor),
            Keyword(Kw::Not),
            Keyword(Kw::Null),
            Keyword(Kw::Open),
            Keyword(Kw::Or),
            Keyword(Kw::Port),
            Keyword(Kw::Range),
            Keyword(Kw::Register),
            Keyword(Kw::Rem),
            Keyword(Kw::Report),
            Keyword(Kw::Return),
            Keyword(Kw::Rol),
            Keyword(Kw::Ror),
            Keyword(Kw::Select),
            Keyword(Kw::Severity),
            Keyword(Kw::Sla),
            Keyword(Kw::Sll),
            Keyword(Kw::Sra),
            Keyword(Kw::Srl),
            Keyword(Kw::Then),
            Keyword(Kw::To),
            Keyword(Kw::Units),
            Keyword(Kw::Until),
            Keyword(Kw::Use),
            Keyword(Kw::When),
            Keyword(Kw::Xnor),
            Keyword(Kw::Xor),
            LT,
            LTE,
            LeftPar,
            LeftSquare,
            LtLt,
            Minus,
            NE,
            Plus,
            Pow,
            QueEQ,
            QueGT,
            QueGTE,
            QueLT,
            QueLTE,
            QueNE,
            QueQue,
            RightArrow,
            RightPar,
            RightSquare,
            SemiColon,
            StringLiteral,
            Tick,
            Times,
        ],
        _ => &[],
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::error::{display_errors, SyntaxErr};
    use crate::parser::parse_syntax;
    use crate::parser::{parse, Parser};

    fn assert_expected_token(diag: &SyntaxErr, expected_kinds: &[TokenKind]) {
        match diag.err() {
            SyntaxErrKind::Expected(Child::Token(kinds)) => {
                assert_eq!(kinds.as_ref(), expected_kinds, "expected kinds mismatch");
            }
            other => panic!("expected ExpectedToken, got {other}"),
        }
    }

    #[test]
    fn is_recovery_point_walks_full_sync_stack() {
        let mut state = RecoveryState::new();
        state.push(NodeKind::PackageDeclaration);

        assert!(state.is_in_follow_set(TokenKind::Eof));
        state.push(NodeKind::AbsolutePathname);

        assert!(state.is_in_follow_set(TokenKind::Colon));
        // EoF should still be recovery point (from previous node)
        assert!(state.is_in_follow_set(TokenKind::Eof));

        state.pop();
        assert!(!state.is_in_follow_set(TokenKind::Colon));
        assert!(state.is_in_follow_set(TokenKind::Eof));

        state.pop();
        assert!(!state.is_in_follow_set(TokenKind::Colon));
        assert!(!state.is_in_follow_set(TokenKind::Eof));
    }

    /// Missing token: recovery token is sitting at the cursor, so nothing is
    /// skipped and a single ExpectedToken diagnostic is produced.
    #[test]
    fn expect_recover_emits_missing_token_when_recovery_point_is_next() {
        let (_, diags) = parse_syntax(";", |p: &mut Parser| {
            // Assertion's FOLLOW set is `[SemiColon]`, so `;` is a recovery point.
            p.node(NodeKind::Assertion, |p| {
                p.expect_tokens_recover([TokenKind::Keyword(Kw::Is)]);
                // The recovery token must NOT have been consumed.
                assert_eq!(p.peek_token(), TokenKind::SemiColon);
                p.skip(); // consume so the tree is non-empty
            });
        });
        assert_eq!(diags.len(), 1);
        assert_expected_token(&diags[0], &[TokenKind::Keyword(Kw::Is)]);
    }

    #[test]
    fn expect_recover_emits_unexpected_input_after_skipping() {
        let (root, diags) = parse_syntax("foo bar ;", |p: &mut Parser| {
            // Assertion's FOLLOW set is `[SemiColon]`, so `;` is a recovery point.
            p.node(NodeKind::Assertion, |p| {
                p.expect_tokens_recover([TokenKind::Keyword(Kw::Is)]);
                assert_eq!(
                    p.peek_token(),
                    TokenKind::SemiColon,
                    "recovery token must remain unconsumed"
                );
                p.skip();
            });
        });
        assert_eq!(diags.len(), 2, "got:\n{}", display_errors(&diags));
        match &diags[0].err() {
            SyntaxErrKind::Unexpected(_) => {
                assert!(!diags[0].span().is_empty());
            }
            other => panic!("expected UnexpectedInput, got {other}"),
        }
        // The skipped tokens must be attached to the green tree (not dropped).
        let mut buf = Vec::new();
        root.write_to(&mut buf).unwrap();
        let text = String::from_utf8(buf).unwrap();
        assert!(text.contains("foo"));
        assert!(text.contains("bar"));
    }

    #[test]
    fn expect_recover_leaves_illegal_input_to_the_tokenizer() {
        let (_, diags) = parse_syntax("foo $ bar ;", |p: &mut Parser| {
            // Assertion's FOLLOW set is `[SemiColon]`, so `;` is a recovery point.
            p.node(NodeKind::Assertion, |p| {
                p.expect_tokens_recover([TokenKind::Keyword(Kw::Is)]);
                p.skip();
            });
        });
        let unknown: Vec<_> = diags
            .iter()
            .filter(|diag| {
                matches!(
                    diag.err(),
                    SyntaxErrKind::Unexpected(ChildKind::Token(TokenKind::Unknown))
                )
            })
            .collect();
        assert_eq!(unknown.len(), 1, "got:\n{}", display_errors(&diags));
        assert_eq!(*unknown[0].span(), 4..5, "the `$` itself");
        // The other two identifiers still report themselves, one each.
        assert_eq!(diags.len(), 3, "got:\n{}", display_errors(&diags));
    }

    /// Expected token shows up after garbage (not a recovery token):
    /// skipping stops once the expected token is reached, an
    /// UnexpectedInput diagnostic is reported, and the expected token
    /// remains unconsumed for the caller.
    #[test]
    fn expect_recover_stops_when_expected_token_appears() {
        let (_, diags) = parse_syntax("garbage is", |p: &mut Parser| {
            p.node(NodeKind::Assertion, |p| {
                p.expect_tokens_recover([TokenKind::Keyword(Kw::Is)]);
                // expected token kept for the caller to consume.
                assert_eq!(p.peek_token(), TokenKind::Keyword(Kw::Is));
                p.skip();
            });
        });
        assert_eq!(diags.len(), 1);
        match diags[0].err() {
            SyntaxErrKind::Unexpected(_) => {
                // The diagnostic spans the skipped `garbage`, like the
                // garbage-before-recovery-token case above.
                assert!(!diags[0].span().is_empty());
            }
            other => panic!("expected UnexpectedInput, got {other}"),
        }
    }

    /// The `missing_token` diagnostic records the insertion locus (a zero-width
    /// span at the start of the next token's leading trivia) and the found token
    /// kind. The found token's own text span is no longer stored; it is derived
    /// from the syntax tree at render time via the locus.
    #[test]
    fn missing_token_records_locus_and_found_kind() {
        // Two newlines = two TriviaPiece entries, 2 bytes of trivia.
        let src = "\n\n;";
        let (_, diags) = parse_syntax(src, |p: &mut Parser| {
            // Assertion's FOLLOW set is `[SemiColon]`, so `;` is a recovery point.
            p.node(NodeKind::Assertion, |p| {
                p.expect_tokens_recover([TokenKind::Keyword(Kw::Is)]);
                p.skip();
            });
        });
        assert_eq!(diags.len(), 1);
        // The insertion locus sits before the leading trivia of `;`, i.e. at the
        // start of input here.
        assert!(diags[0].span().is_empty(), "locus must be zero-width");
    }

    // ---- End-to-end smoke tests via the public `parse` entrypoint ----

    /// Top-level garbage triggers `expect_tokens_recover` from `design_unit`;
    /// the DesignFile frame guarantees the parser terminates rather than
    /// looping on the bad input.
    #[test]
    fn parse_garbage_at_top_level_terminates_with_diagnostic() {
        let (_, diags) = parse("xyz");
        assert!(!diags.is_empty(), "expected at least one diagnostic");
    }

    /// Garbage between two design units must not consume the second unit's
    /// starter keyword — recovery should leave `entity` in place so the
    /// next iteration of `design_file` picks it up.
    #[test]
    fn parse_recovers_to_next_design_unit() {
        let src = "garbage entity foo is end entity foo;";
        let (file, diags) = parse(src);
        assert!(!diags.is_empty(), "expected diagnostics for garbage prefix");
        // The recovered tree must still contain the second unit's text.
        let mut buf = Vec::new();
        file.0.write_to(&mut buf).unwrap();
        let text = String::from_utf8(buf).unwrap();
        assert!(text.contains("entity"));
        assert!(text.contains("foo"));
    }

    #[test]
    fn label_without_statement() {
        assert_recovery_snapshot!(
            "\
architecture arch of ent is
begin
    p :
end arch;
",
            Parser::design_file
        );

        assert_recovery_snapshot!(
            "\
architecture arch of ent is
begin
    p : foo
end arch;
",
            Parser::design_file
        );

        assert_recovery_snapshot!(
            "\
architecture arch of ent is
begin
    p1 : process (all) is
    p1;

    p : postponed foo;
end arch;
",
            Parser::design_file
        );
    }
}
