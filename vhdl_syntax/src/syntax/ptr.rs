// This Source Code Form is subject to the terms of the Mozilla Public
// License, v. 2.0. If a copy of the MPL was not distributed with this file,
// You can obtain one at http://mozilla.org/MPL/2.0/.
//
// Copyright (c)  2026, Lukas Scheller lukasscheller@icloud.com

use crate::syntax::node_kind::NodeKind;
use crate::syntax::{AstNode, SyntaxNode};
use std::fmt::{self, Debug};
use std::hash::{Hash, Hasher};
use std::marker::PhantomData;
use std::ops::Range;

/// An untyped pointer to a [`SyntaxNode`], identified by its kind and range.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SyntaxNodePtr {
    kind: NodeKind,
    start: usize,
    end: usize,
}

impl SyntaxNodePtr {
    /// Creates a pointer to `node`.
    pub fn new(node: &SyntaxNode) -> SyntaxNodePtr {
        let range = node.range();
        SyntaxNodePtr {
            kind: node.kind(),
            start: range.start,
            end: range.end,
        }
    }

    /// The kind of the node this pointer points to.
    pub fn kind(&self) -> NodeKind {
        self.kind
    }

    /// The full byte range (including leading trivia) of the node this pointer points to.
    pub fn range(&self) -> Range<usize> {
        self.start..self.end
    }

    /// Resolves this pointer against `root`.
    ///
    /// # Panics
    ///
    /// Panics if `root` is not the root of a tree or if the node cannot be found.
    /// See [`try_to_node`](Self::try_to_node) for a non-panicking variant.
    pub fn to_node(&self, root: &SyntaxNode) -> SyntaxNode {
        self.try_to_node(root)
            .unwrap_or_else(|| panic!("can't resolve {self:?} with {root:?}"))
    }

    /// Resolves this pointer against `root`.
    ///
    /// Returns `None` if the tree does not contain a node with this kind and range.
    ///
    /// # Panics
    ///
    /// Panics if `root` is not the root of a tree.
    pub fn try_to_node(&self, root: &SyntaxNode) -> Option<SyntaxNode> {
        assert!(root.parent().is_none(), "can only resolve against a root");
        self.find_in(root)
    }

    fn find_in(&self, node: &SyntaxNode) -> Option<SyntaxNode> {
        let range = node.range();
        if range.start > self.start || self.end > range.end {
            return None;
        }
        if range == self.range() && node.kind() == self.kind {
            return Some(node.clone());
        }
        // Several children only contain the range if it is empty.
        node.children().find_map(|child| self.find_in(&child))
    }

    /// Converts this pointer into a typed pointer, if the kind matches `N`.
    pub fn cast<N: AstNode>(self) -> Option<AstPtr<N>> {
        if N::META.covers(self.kind) {
            Some(AstPtr {
                raw: self,
                _ty: PhantomData,
            })
        } else {
            None
        }
    }
}

impl From<&SyntaxNode> for SyntaxNodePtr {
    fn from(node: &SyntaxNode) -> Self {
        SyntaxNodePtr::new(node)
    }
}

/// A typed pointer to an [`AstNode`]. Like [`SyntaxNodePtr`], but resolves to `N`.
pub struct AstPtr<N: AstNode> {
    raw: SyntaxNodePtr,
    _ty: PhantomData<fn() -> N>,
}

impl<N: AstNode> AstPtr<N> {
    /// Creates a pointer to `node`.
    pub fn new(node: &N) -> AstPtr<N> {
        AstPtr {
            raw: SyntaxNodePtr::new(node),
            _ty: PhantomData,
        }
    }

    /// Resolves this pointer against `root`.
    ///
    /// # Panics
    ///
    /// Panics if `root` is not the root of a tree or if the node cannot be found.
    pub fn to_node(&self, root: &SyntaxNode) -> N {
        N::cast_unchecked(self.raw.to_node(root))
    }

    /// Resolves this pointer against `root`.
    ///
    /// Returns `None` if the tree does not contain the node.
    ///
    /// # Panics
    ///
    /// Panics if `root` is not the root of a tree.
    pub fn try_to_node(&self, root: &SyntaxNode) -> Option<N> {
        self.raw.try_to_node(root).map(N::cast_unchecked)
    }

    /// Returns the untyped pointer.
    pub fn syntax_node_ptr(&self) -> SyntaxNodePtr {
        self.raw
    }

    /// The kind of the node this pointer points to.
    pub fn kind(&self) -> NodeKind {
        self.raw.kind()
    }

    /// The full byte range (including leading trivia) of the node this pointer points to.
    pub fn range(&self) -> Range<usize> {
        self.raw.range()
    }

    /// Converts this pointer into a pointer of another type, if the kind matches `U`.
    pub fn cast<U: AstNode>(self) -> Option<AstPtr<U>> {
        self.raw.cast()
    }
}

// Manual impls to avoid requiring the respective traits on `N`.
impl<N: AstNode> Clone for AstPtr<N> {
    fn clone(&self) -> Self {
        *self
    }
}

impl<N: AstNode> Copy for AstPtr<N> {}

impl<N: AstNode> PartialEq for AstPtr<N> {
    fn eq(&self, other: &Self) -> bool {
        self.raw == other.raw
    }
}

impl<N: AstNode> Eq for AstPtr<N> {}

impl<N: AstNode> Hash for AstPtr<N> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.raw.hash(state)
    }
}

impl<N: AstNode> Debug for AstPtr<N> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_tuple("AstPtr").field(&self.raw).finish()
    }
}

impl<N: AstNode> From<AstPtr<N>> for SyntaxNodePtr {
    fn from(ptr: AstPtr<N>) -> Self {
        ptr.raw
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser;
    use crate::syntax::{ArchitectureBodySyntax, EntityDeclarationSyntax, NameSyntax};
    use std::collections::HashSet;

    const SRC: &str = "\
entity foo is
end foo;

architecture arch of foo is
begin
end arch;
";

    #[test]
    fn untyped_round_trip() {
        let (design, _) = parser::parse(SRC);
        let root = design.raw();
        for node in root.descendants() {
            let ptr = SyntaxNodePtr::new(&node);
            assert_eq!(ptr.to_node(&root), node);
        }
    }

    #[test]
    fn typed_round_trip() {
        let (design, _) = parser::parse(SRC);
        let arch = design
            .descendants()
            .find_map(ArchitectureBodySyntax::cast)
            .unwrap();
        let ptr = AstPtr::new(&arch);
        assert_eq!(ptr.kind(), NodeKind::ArchitectureBody);
        assert_eq!(ptr.to_node(&design).raw(), arch.raw());
    }

    #[test]
    fn resolves_against_equal_tree() {
        let (design, _) = parser::parse(SRC);
        let entity = design
            .descendants()
            .find_map(EntityDeclarationSyntax::cast)
            .unwrap();
        let ptr = AstPtr::new(&entity);

        let (reparsed, _) = parser::parse(SRC);
        let resolved = ptr.to_node(&reparsed);
        assert_eq!(resolved.range(), entity.range());
        assert_eq!(resolved.kind(), NodeKind::EntityDeclaration);
    }

    #[test]
    fn missing_node() {
        let (design, _) = parser::parse(SRC);
        let entity = design
            .descendants()
            .find_map(EntityDeclarationSyntax::cast)
            .unwrap();
        let ptr = AstPtr::new(&entity);

        let (other, _) = parser::parse("architecture arch of foo is begin end arch;");
        assert!(ptr.try_to_node(&other).is_none());
    }

    #[test]
    fn cast() {
        let (design, _) = parser::parse(SRC);
        let entity = design
            .descendants()
            .find_map(EntityDeclarationSyntax::cast)
            .unwrap();
        let ptr = SyntaxNodePtr::new(&entity);
        assert!(ptr.cast::<ArchitectureBodySyntax>().is_none());
        let typed = ptr.cast::<EntityDeclarationSyntax>().unwrap();
        assert_eq!(SyntaxNodePtr::from(typed), ptr);
    }

    #[test]
    fn cast_to_choice() {
        let (design, _) = parser::parse(SRC);
        let name = design.descendants().find_map(NameSyntax::cast).unwrap();
        let ptr = SyntaxNodePtr::new(&name).cast::<NameSyntax>().unwrap();
        assert_eq!(ptr.to_node(&design).raw(), name.raw());
    }

    #[test]
    fn hashable() {
        let (design, _) = parser::parse(SRC);
        let ptrs: HashSet<_> = design
            .descendants()
            .map(|n| SyntaxNodePtr::new(&n))
            .collect();
        assert_eq!(ptrs.len(), design.descendants().count());
    }
}
