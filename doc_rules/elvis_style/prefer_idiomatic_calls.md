# Prefer Idiomatic Calls ![](https://img.shields.io/badge/BEAM-yes-orange)

Prefer Erlang syntax for simple map, list, and string operations. This rule is opt-in.

Arguments must be variables or literal terms, except for the inline callback in `lists:map/2`.
Compound literals may contain other literals; nested variables, calls, and computed expressions
are excluded. Calls are checked throughout the syntax tree; dynamic calls and function references
are left unchanged.

| Call | Additional condition | Suggested alternative |
|------|----------------------|-----------------------|
| `maps:put/3` | None | `Map#{Key => Value}` |
| `maps:update/3` | None | `Map#{Key := Value}` |
| `maps:find/2` | Discarded `{ok, Value}` match in a clause body | `#{Key := Value} = Map` |
| `maps:merge/2` | Right argument is a non-empty literal map | `Map#{Key => Value}` |
| `string:concat/2`, `lists:append/2` | None | `Left ++ Right` |
| `lists:map/2` | Small inline callback (see below) | `[Expr \|\| X <- List]` |
| `string:equal/2` | Two flat list literals or two binary literals | `Left =:= Right` |
| `string:is_empty/1` | Flat list literal | `String =:= []` |
| `string:is_empty/1` | Binary literal | `String =:= <<>>` |

## Avoid

```erlang
maps:put(Key, Value, Map).
lists:map(fun(Item) -> {Item, pending} end, Items).
```

## Prefer

```erlang
Map#{Key => Value}.
[{Item, pending} || Item <- Items].
```

## Conditions

- `maps:update/3` uses `:=` to require an existing key. Merge replacements use the right map's
  fields with `=>` to preserve their precedence.
- For `maps:find/2`, replace the entire `{ok, Value} = maps:find(Key, Map)` statement. It must be
  followed by another expression in the same clause, since map matching returns the map instead
  of the lookup tuple. Missing keys still cause a match failure, but exception details differ.
- For `string:equal/2` and `string:is_empty/1`, unknown variables, nested character lists, and mixed
  representations are left alone. For example, `string:is_empty([[], <<>>])` is true even though
  its argument is neither `[]` nor `<<>>`. No types are inferred or assignments followed.

## Mapping callbacks

`lists:map/2` qualifies when its inline callback has one clause, one variable parameter, no guards,
and one body expression whose size is at most `max_map_body_size` (default: `5`).

Size counts each syntax node once, including variables, literals, operators, function names,
map fields, binary segment sizes, and their children. The callback wrapper and parameter
are excluded; formatting and comments do not count. For example, `X + 1` has size 3,
`{X, X + 1}` has size 5, and `integer_to_list(abs(X), 16)` has size 6.

Named functions, callback variables, and larger bodies remain allowed. Simple forwarding wrappers
such as `fun(X) -> abs(X) end` belong to
[Simplify Anonymous Functions](simplify_anonymous_functions.md).

## Options

- `max_map_body_size :: non_neg_integer()` — maximum `lists:map/2` callback body size
  (default: `5`); `0` disables mapping suggestions.
- `ignore` — modules or enclosing functions to exclude (default: `[]`).

Use [No Call](no_call.md) for custom function restrictions.

## Example configuration

```erlang
{elvis_style, prefer_idiomatic_calls, #{}}

% Allow slightly larger inline mapping callbacks
{elvis_style, prefer_idiomatic_calls, #{max_map_body_size => 7}}
```
