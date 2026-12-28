# Type Definitions

In the LRM, `IntegerTypeDefinition` and `FloatingTypeDefinition` are both aliases for `RangeConstraint`.
Since the two aliases would clash if copied verbatim into the modified ungrammar, a single `RangeConstraint` alternative is used instead.

```diff
- FloatingTypeDefinition
- IntegerTypeDefinition
```

```diff
ScalarTypeDefinition =
   EnumerationTypeDefinition
-| IntegerTypeDefinition
-| FloatingTypeDefinition
+| RangeConstraint
 | PhysicalTypeDefinition
```

## Array Incomplete Type Definition

```diff
ArrayIndexIncompleteType =
   IndexSubtypeDefinition
-| IndexConstraint
+| Expression
 | UnspecifiedTypeIndication
```

An `IndexConstraint` includes its own parentheses, but the `ArrayIncompleteTypeDefinition` already parenthesizes the list of indexes.
Taken literally, the LRM would require `array ((index_type)) of element_type`, although its own examples write `array (index_type) of element_type`.
Using an `Expression` accepts both.
