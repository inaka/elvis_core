# Rules

In this document, we present links to the rules supported by `elvis` and the available configuration
options for each one. At the end of this document, we share an
[example `elvis.config` file](#example-elvisconfig) you can copy-paste (in your project's root) and
then tweak to your liking.

Rules and other significant changes, like new options (starting from version `0.4.0`), are
identified with [![](https://img.shields.io/badge/since-x.y.z-blue)](https://github.com/inaka/elvis_core/releases/tag/x.y.z)
for convenience purposes.

## Avoid, prefer, quick fix

Most, if not all, of the rules will present (opinionated) documentation sections titled
"Avoid" and "Prefer". We aim to provide a "Rationale" with them and, in some cases,
"Exceptions" or "Quick fix", if applicable.

## Style rules

- [Always Shortcircuit](doc_rules/elvis_style/always_shortcircuit.md)
- [Atom Naming Convention](doc_rules/elvis_style/atom_naming_convention.md)
- [Behaviour Spelling](doc_rules/elvis_style/behaviour_spelling.md)
- [Consistent Ok/Error Spec](doc_rules/elvis_style/consistent_ok_error_spec.md)
- [Don't Repeat Yourself](doc_rules/elvis_style/dont_repeat_yourself.md)
- [Export Used Types](doc_rules/elvis_style/export_used_types.md)
- [Expression Can Be Simplified](doc_rules/elvis_style/expression_can_be_simplified.md)
- [Function Naming Convention](doc_rules/elvis_style/function_naming_convention.md)
- [Generic Type](doc_rules/elvis_style/generic_type.md)
- [Guard Operators](doc_rules/elvis_style/guard_operators.md)
- [Include `ms_transform` for `ets:fun2ms/1`](doc_rules/elvis_style/ms_transform_included.md)
- [Macro Module Names - *removed*](doc_rules/elvis_style/macro_module_names.md)
- [Macro Naming Convention](doc_rules/elvis_style/macro_naming_convention.md)
- [Max Anonymous Function Arity](doc_rules/elvis_style/max_anonymous_function_arity.md)
- [Max Anonymous Function Clause Length](doc_rules/elvis_style/max_anonymous_function_clause_length.md)
- [Max Anonymous Function Length](doc_rules/elvis_style/max_anonymous_function_length.md)
- [Max Function Arity](doc_rules/elvis_style/max_function_arity.md)
- [Max Function Clause Length](doc_rules/elvis_style/max_function_clause_length.md)
- [Max Function Length](doc_rules/elvis_style/max_function_length.md)
- [Max Line Length](doc_rules/elvis_text_style/max_line_length.md)
- [Max Module Length](doc_rules/elvis_style/max_module_length.md)
- [Max Native Record Fields](doc_rules/elvis_style/max_native_record_fields.md)
- [Max Record Fields](doc_rules/elvis_style/max_record_fields.md)
- [Max Map Type Keys](doc_rules/elvis_style/max_map_type_keys.md)
- [Module Naming Convention](doc_rules/elvis_style/module_naming_convention.md)
<!-- markdownlint-disable MD033 -->
- [No <code>$&nbsp;</code>](doc_rules/elvis_style/no_dollar_space.md)
<!-- markdownlint-enable MD033 -->
- [No Author](doc_rules/elvis_style/no_author.md)
- [No Behavior Info](doc_rules/elvis_style/no_behavior_info.md)
- [No Block Expressions](doc_rules/elvis_style/no_block_expressions.md)
- [No Boolean In Comparison](doc_rules/elvis_style/no_boolean_in_comparison.md)
- [No Call](doc_rules/elvis_style/no_call.md)
- [No Catch Expressions](doc_rules/elvis_style/no_catch_expressions.md)
- [No Common Caveats](doc_rules/elvis_style/no_common_caveats_call.md)
- [No Debug Call](doc_rules/elvis_style/no_debug_call.md)
- [No Deep Nesting](doc_rules/elvis_style/no_deep_nesting.md)
- [No God Modules](doc_rules/elvis_style/no_god_modules.md)
- [No If Expression](doc_rules/elvis_style/no_if_expression.md)
- [No Import](doc_rules/elvis_style/no_import.md)
- [No Invalid Dynamic Calls](doc_rules/elvis_style/no_invalid_dynamic_calls.md)
- [No Init Lists](doc_rules/elvis_style/no_init_lists.md)
- [No Macros](doc_rules/elvis_style/no_macros.md)
- [No Match In Condition](doc_rules/elvis_style/no_match_in_condition.md)
- [No Includes](doc_rules/elvis_style/no_includes.md)
- [No Nested `try...catch` Blocks](doc_rules/elvis_style/no_nested_try_catch.md)
- [No Operator With Same Values](doc_rules/elvis_style/no_operation_on_same_value.md)
- [No Redundant Blank Lines](doc_rules/elvis_text_style/no_redundant_blank_lines.md)
- [No `receive` Without Timeout](doc_rules/elvis_style/no_receive_without_timeout.md)
- [No Single-Clause Case Expressions](doc_rules/elvis_style/no_single_clause_case.md)
- [No Single-Match Maybe Blocks](doc_rules/elvis_style/no_single_match_maybe.md)
- [No Space After `#`](doc_rules/elvis_style/no_space_after_pound.md)
- [No Space](doc_rules/elvis_style/no_space.md)
- [No Spec With Records](doc_rules/elvis_style/no_spec_with_records.md)
- [No Specs](doc_rules/elvis_style/no_specs.md)
- [No Successive Maps - *removed*](doc_rules/elvis_style/no_successive_maps.md)
- [No Tabs](doc_rules/elvis_text_style/no_tabs.md)
- [No Throw](doc_rules/elvis_style/no_throw.md)
- [No Trailing Whitespace](doc_rules/elvis_text_style/no_trailing_whitespace.md)
- [No Types](doc_rules/elvis_style/no_types.md)
- [No Used Ignored Variables](doc_rules/elvis_style/no_used_ignored_variables.md)
- [Numeric Format](doc_rules/elvis_style/numeric_format.md)
- [Operator Spaces](doc_rules/elvis_style/operator_spaces.md)
- [Param Pattern-Matching](doc_rules/elvis_style/param_pattern_matching.md)
- [Prefer Include](doc_rules/elvis_style/prefer_include.md)
- [Prefer Robot Butt](doc_rules/elvis_style/prefer_robot_butt.md)
- [Prefer Sigils](doc_rules/elvis_style/prefer_sigils.md)
- [Prefer Strict Generators](doc_rules/elvis_style/prefer_strict_generators.md)
- [Prefer Unquoted Atoms](doc_rules/elvis_style/prefer_unquoted_atoms.md)
- [Private Data Types](doc_rules/elvis_style/private_data_types.md)
- [Simplify Anonymous Functions](doc_rules/elvis_style/simplify_anonymous_functions.md)
- [State Record And Type](doc_rules/elvis_style/state_record_and_type.md)
- [Strict Term Equivalence](doc_rules/elvis_style/strict_term_equivalence.md)
- [Consistent Variable Naming](doc_rules/elvis_style/consistent_variable_naming.md)
- [Variable Naming Convention](doc_rules/elvis_style/variable_naming_convention.md)
- [Parentheses in Macro Definitions](doc_rules/elvis_style/macro_definition_parentheses.md)

## `.gitignore` rules

- [`.gitignore` Forbidden Patterns](doc_rules/elvis_gitignore/forbidden_patterns.md)
- [`.gitignore` Required Patterns](doc_rules/elvis_gitignore/required_patterns.md)

## Project rules

- [No Deps `master` `erlang.mk` - *removed*](doc_rules/elvis_project/no_deps_master_erlang_mk.md)
- [No Deps `master` `rebar.config` - *removed*](doc_rules/elvis_project/no_deps_master_rebar.md)
- [No Deps With Branches](doc_rules/elvis_project/no_branch_deps.md)
- [Old Configuration Format - *removed*](doc_rules/elvis_project/old_configuration_format.md)
- [Protocol For Deps `erlang.mk` - *removed*](doc_rules/elvis_project/protocol_for_deps_erlang_mk.md)
- [Protocol For Deps `rebar.config` - *removed*](doc_rules/elvis_project/protocol_for_deps_rebar.md)
- [Protocol For Deps](doc_rules/elvis_project/protocol_for_deps.md)

## Rulesets

Rulesets in `elvis` are used to group individual rules together and can save a lot of duplication.
`elvis` currently has five pre-defined rulesets, but gives you the ability to specify custom
rulesets in the configuration file.

The six pre-defined rulesets are:

- `erl_files`, for Erlang source files (pre-defined ruleset).
- `erl_files_test`, for Erlang test files (pre-defined ruleset).
- `erl_files_strict`, for Erlang source files (all applicable rules).
- `gitignore`, for `.gitignore` files.
- `hrl_files`, for Erlang header files (pre-defined ruleset).
- `hrl_files_strict`, for Erlang header files (all applicable rules).
- `rebar_config`, for rebar configuration files.

Custom rulesets are defined in a `{RuleNamespace, #{}}` tuple in `elvis`' configuration. Each key in
the map represents the ruleset name and is mapped to a list of rules as otherwise defined in a
standard ruleset.

Example configuration with a custom ruleset (named `my_ruleset`):

```erlang
[
    {rulesets, #{
        my_ruleset => [
            {elvis_style, max_module_length, #{}},
            {elvis_style, no_common_caveats_call, #{}}
        ]
    }},
    {config, [
        #{
            dirs => ["src/**", "test/**"],
            filter => "*.erl",
            ruleset => my_ruleset
        }
    ]}
].
```

## User-defined rules

You can define your own rules by implementing a module that follows the interface below.

### Module requirements

- Your module must implement the `elvis_rule` behaviour, which requires a `default/1` function. It
  is called during config validation (see `elvis_config.erl`): when a rule is configured with
  options, only keys returned by `default/1` (plus `ignore`) are accepted.
- `default(RuleName)` must return a map of option names to default values for that rule. Use
  `elvis_rule:defmap(#{option => default_value})` for each rule, and `elvis_rule:defmap(#{})` as a
  catch-all for unknown rule names.

### Rule function signature

Each rule is implemented by a function of the following signature:

```erlang
-spec FunctionName(elvis_rule:t(), elvis_config:t()) -> [elvis_result:item()].
```

- **Argument 1:** `Rule :: elvis_rule:t()` — the opaque rule term (use `elvis_rule` and `elvis_file`
  APIs to inspect it and the current file).
- **Argument 2:** `ElvisConfig :: elvis_config:t()` — the config map for the current "file group"
  (one element of the `config` list in the [configuration](README.md#configuration)).
- **Return value:** a list of `elvis_result:item()` — use `elvis_result:new_item/3` for each
violation. Return `[]` when the file passes the rule.

### Configuration

Add your rule to the `rules` list in a config section (or in a custom ruleset referenced by
`ruleset`):

- `{MyModule, my_rule}` — rule with default options
- `{MyModule, my_rule, #{opt => val}}` — rule with overridden options

### Complete example: `no_todo_comments`

A minimal rule that reports any line containing `TODO` (or `FIXME`) in a comment or string:

```erlang
-module(my_rules).
-behaviour(elvis_rule).
-export([default/1, no_todo_comments/2]).

default(no_todo_comments) ->
    elvis_rule:defmap(#{ignore => []});
default(_) ->
    elvis_rule:defmap(#{}).

no_todo_comments(Rule, ElvisConfig) ->
    Ignore = elvis_rule:option(ignore, Rule),
    File = elvis_rule:file(Rule),
    Path = elvis_file:path(File),
    {Src, _} = elvis_file:src(File),
    case lists:member(filename:basename(Path, ".erl"), [atom_to_list(M) || M <- Ignore]) of
        true -> [];
        false ->
            Lines = binary:split(Src, <<"\n">>, [global]),
            Items = lists:flatmap(
                fun({LineNum, Line}) ->
                    case binary:match(Line, <<"TODO">>) =/= nomatch
                         orelse binary:match(Line, <<"FIXME">>) =/= nomatch of
                        true ->
                            [
                                elvis_result:new_item(
                                    "TODO/FIXME found at line ~p",
                                    [LineNum],
                                    #{line => LineNum}
                                )
                            ];
                        false -> []
                    end
                end,
                lists:zip(lists:seq(1, length(Lines)), Lines)
            ),
            Items
    end.
```

And in `elvis.config`:

```erlang
[
    {config, [
        #{
            dirs => ["src"],
            filter => "*.erl",
            ruleset => erl_files,
            rules => [
                {elvis_style, no_debug_call, #{ignore => [my_mod]}},
                {my_rules, no_todo_comments, #{ignore => [my_rules]}}
            ]
        }
    ]}
].
```

## The `-elvis` attribute

Per-module rules can also be configured using attribute `-elvis(_).`, with the same content as is
expected in `elvis.config`'s `rules` option, e.g.:

```erlang
-elvis([{elvis_style, no_behavior_info, #{}}]).
-elvis([{elvis_style, no_nested_try_catch}]).
```

**Note**: a single attribute with a list of rules is *the same* as multiple attributes with a list
of rules each - the rules are "merged" - as in:

```erlang
-elvis([{elvis_style, no_behavior_info, #{}}, {elvis_style, no_nested_try_catch}]).
```

In this case, the `ignore` attribute has limited value since it'll be ignored for "other" modules.
You can always play with the following, but results may not be surprising.

```erlang
-module(mymodule).
-elvis([{elvis_style, no_deep_nesting, #{ level => 4, ignore => [mymodule] }}]).
...
```

## Disabling rules

Rules (as used by you, in `elvis.config`) come in 3-element tuples (if you use options) or 2-element
tuples (if you don't). To disable a rule, you need to use the 3-element form, and the reserved word
`disable`: let's consider you want to disable rule `elvis_text_style:no_tabs`; you do
`{elvis_text_style, no_tabs, disable}`, and you're done!

### The `ignore` option

Module-level rules implement a generic ignore mechanism that allows skipping analysis in elements of
your choice.
It suffices to add the `ignore` list to your rules, as per the example below.

```erlang
-elvis([{elvis_style, no_invalid_dynamic_calls, #{ ignore => [elvis_core]}}]).
-elvis([{elvis_style, no_debug_call, #{ ignore => [elvis_result, elvis_utils]}}]).
```

You can add the exceptions using the following syntax:

- file name: `ignore => ["path/to/header.hrl"]`
- whole module: `ignore => [mod]`
- functions (by name only): `ignore => [{mod, fun}]` (available for **`elvis_style`-based rules
only**)
- module, function and arity: `ignore => [{mod, fun, arity}]` (available for **`elvis_style`-based
rules only**)
- wildcard patterns: use the atom `'_'` in any position to match any module, function, or arity,
e.g. `ignore => [{mod, '_'}]` (all functions in a module), `ignore => [{'_', fun}]` (a function in
any module), `ignore => [{'_', '_'}]` (ignore everything), `ignore => [{mod, fun, '_'}]` (ignore a
function in a module for all arities)

## BEAM files

Specific rules (signaled with ![](https://img.shields.io/badge/BEAM-yes-orange)) allow you to
perform analysis directly on beam files (instead of source code).

To target these, specifiy `beam_files` (or `beam_files_strict`), instead of `erl_files` (or
`erl_files_strict`), as the target `ruleset`.

Though this analysis may be useful for pin-pointing certain elements, beware that, e.g., reported
line numbers will most surely not correspond with those in the source file.

## HRL files

Specific rules (signaled with ![](https://img.shields.io/badge/HRL--only-yes-magenta)) are reserved
for `.hrl` files.

## Example `elvis.config`

```erlang
[
    {config, [
        #{
            dirs => ["src/**", "test/**"],
            filter => "*.erl",
            ruleset => erl_files,
            % these are not enforced by default, so are added here for completeness
            rules => [
                {elvis_style, max_module_length, #{}},
                {elvis_style, no_common_caveats_call, #{}}
            ]
        },
        #{
            dirs => ["include/**"],
            filter => "*.hrl",
            ruleset => hrl_files
        },
        #{
            dirs => ["."],
            filter => "rebar.config",
            ruleset => rebar_config,
            rules => []
        },
        #{
            dirs => ["."],
            filter => ".gitignore",
            ruleset => gitignore
        }
    ]},
    {verbose, true}
].
```
