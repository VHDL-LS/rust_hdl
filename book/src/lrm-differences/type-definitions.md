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

## Incomplete Type Definition

For internal reasons, the `PrivateIncompleteTypeDefinition` and `ScalarIncompleteTypeDefinition` are inlined.

```diff
- PrivateIncompleteTypeDefinition
- ScalarIncompleteTypeDefinition
```

```diff
IncompleteTypeDefinition =
-  PrivateIncompleteTypeDefinition
-| ScalarIncompleteTypeDefinition
+  'private'
+| '<>'
 | DiscreteIncompleteTypeDefinition
 | IntegerIncompleteTypeDefinition
 | PhysicalIncompleteTypeDefinition
 | FloatingIncompleteTypeDefinition
 | ArrayIncompleteTypeDefinition
 | AccessIncompleteTypeDefinition
 | FileIncompleteTypeDefinition
```

### Array Incomplete Type Definition

```diff
ArrayIndexIncompleteType =
   IndexSubtypeDefinition
-| IndexConstraint
+| DiscreteRange
 | UnspecifiedTypeIndication
```

The change is due to a likely mistake in the LRM (see the [discussion](https://gitlab.com/IEEE-P1076/VHDL-Issues/-/work_items/58)).
Taken literally, the LRM would require double parentheses around an `IndexConstraint`.
Using a `DiscreteRange` avoids having to write the double parentheses.
