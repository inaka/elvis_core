# Prefer Idiomatic Calls ![](https://img.shields.io/badge/BEAM-yes-orange)

Prefer Erlang syntax for simple map, list, and string operations. This rule is opt-in.

Arguments must be variables or literal terms, except for the inline callback accepted by
`lists:map/2`. The following calls are supported:

| Call | Additional condition | Suggested alternative |
|------|----------------------|-----------------------|
| `maps:put/3` | None | `Map#{Key => Value}` |
| `maps:update/3` | None | `Map#{Key := Value}` |
| `maps:find/2` | Discarded `{ok, Value}` match in a clause body | `#{Key := Value} = Map` |
| `maps:merge/2` | Right argument is a non-empty literal map | `Map#{Key => Value}` |
| `string:concat/2` | None | `Left ++ Right` |
| `lists:append/2` | None | `Left ++ Right` |
| `lists:map/2` | Small inline callback (see below) | `[Expr \|\| X <- List]` |
| `string:equal/2` | Flat list literals or two binary literals | `Left =:= Right` |
| `string:is_empty/1` | Flat list literal | `String =:= []` |
| `string:is_empty/1` | Binary literal | `String =:= <<>>` |

## Avoid

```erlang
maps:put(Key, Value, Map).
maps:put(key, #{nested => [1, 2]}, Map).
maps:update(Key, Value, Map).
maps:merge(Map, #{key => value}).
string:concat(Left, Right).
lists:append(Left, Right).
lists:map(fun(Item) -> {Item, pending} end, Items).
string:equal("left", "right").
string:is_empty("text").
string:is_empty(<<"text">>).

% A lookup whose match result is discarded
{ok, Value} = maps:find(Key, Map),
use(Value).
```

## Prefer

```erlang
Map#{Key => Value}.
Map#{key => #{nested => [1, 2]}}.
Map#{Key := Value}.
Map#{key => value}.
Left ++ Right.
Left ++ Right.
[{Item, pending} || Item <- Items].
"left" =:= "right".
"text" =:= [].
<<"text">> =:= <<>>.

#{Key := Value} = Map,
use(Value).
```

## Arguments

A simple argument is a variable or a literal term. Literal terms can contain other literals,
including lists, tuples, maps, and binaries. Signed numeric literals are accepted.

The rule leaves computed arguments alone, including function calls, arithmetic expressions,
map updates, and compound terms containing variables or expressions:

```erlang
maps:put(key, calculate(), Map).
maps:put(key, Value, load_map()).
maps:put({tag, Key}, Value, Map).
maps:put(key, #{nested => calculate()}, Map).
```

Calls are inspected throughout the syntax tree, including binary segment values and sizes.
Function references and dynamic calls are left unchanged.

## Lookups and merges

For `maps:find/2`, replace the entire `{ok, Value} = maps:find(Key, Map)` statement with a map
pattern. The rule only reports this form when it is followed by another expression in the same
clause body. A match returns its right-hand value, so changing a returned or assigned lookup match
would change the result. Bare lookups and lookups with explicit `error` handling are left alone.
If the key is missing, both matches fail, but their exception details differ.

For `maps:update/3`, use `:=` to retain the requirement that the key already exists.
For `maps:merge/2`, use the right map's fields with `=>` to retain its precedence on duplicate keys.
Merges with a variable or an empty map on the right are left unchanged.

## String representations

`string:concat/2` concatenates lists, so simple arguments can use `++` directly.

`string:equal/2` also compares strings across list and binary representations. Strict equality
is only suggested for two flat list literals or two binary literals. A flat list contains
individual character values, such as `"text"` or `[$t, $e, $x, $t]`.

`string:is_empty/1` recognizes nested empty character data, such as `[[], <<>>]`.
The rule only suggests comparison with `[]` for flat list literals and `<<>>` for binary literals.

Variables, nested character lists, and mixed representations remain allowed for these two checks.
No types are inferred or assignments followed. For example, these calls are left unchanged:

```erlang
string:equal(Left, Right).
string:equal("text", <<"text">>).
string:is_empty(Data).
string:is_empty([[], <<>>]).
```

## Mapping callbacks

For `lists:map/2`, a comprehension is suggested when the callback is an inline anonymous function
with one clause, one variable parameter, no guards, and one body expression. The input list must
be a variable or a literal term.

The body must contain at most `max_map_body_size` syntax nodes (default: `5`). Each node counts
once, including variables, literals, operators, calls, and their children. Function names, map
fields, and binary segment sizes are included. The callback wrapper, parameter declaration,
comments, and whitespace are excluded.

| Callback body | Size | Warn with the default limit? |
|---------------|------|------------------------------|
| `X + 1` | 3 | Yes |
| `{X, pending}` | 3 | Yes |
| `tag(X, Tag)` | 4 | Yes |
| `{X, X + 1}` | 5 | Yes |
| `integer_to_list(abs(X), 16)` | 6 | No |
| `#{id => X, status => pending}` | 7 | No |

Named function references, callback variables, and larger bodies are left alone. Pattern
parameters, guards, multiple clauses, and multiple body expressions also remain allowed.
Simple forwarding wrappers such as `fun(X) -> abs(X) end` belong to
[Simplify Anonymous Functions](simplify_anonymous_functions.md).

The limit defines a style preference; it does not prove that a comprehension is more readable.
The rule does not suggest converting comprehensions back into `lists:map/2`.

## Options

- `max_map_body_size :: non_neg_integer()` limits the callback body size for `lists:map/2`
  (default: `5`). Setting it to `0` disables mapping suggestions.
- `ignore` excludes modules or enclosing functions (default: `[]`).

Use [No Call](no_call.md) for custom function restrictions.

## Example configuration

```erlang
% Enable the rule
{elvis_style, prefer_idiomatic_calls, #{}}

% Allow slightly larger inline mapping callbacks
{elvis_style, prefer_idiomatic_calls, #{max_map_body_size => 7}}

% Ignore an enclosing function
{elvis_style, prefer_idiomatic_calls, #{ignore => [{my_module, build_map, 2}]}}
```
