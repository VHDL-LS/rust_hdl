# Subtype Indication

A `SubtypeIndication` is grammatically identical to the LRM.
However, certain constraints may be part of the previous `TypeMark` (which is an alias for a `Name`), rather than being part of the `Constraint`. These cases are left to analysis. Examples:
- In an association list, `foo(7 downto 0)` can be a subtype or a slice and is part of the name.
- In a discrete range, a simple name such as `integer` can be a type or an object, and is also part of the name.
- In `arr(foo(bar))`, `foo(bar)` can be a record element constraint, or a call that returns a range. It is parsed as record element constraint.
