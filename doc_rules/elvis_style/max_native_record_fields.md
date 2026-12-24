# Max Native Record Fields [![](https://img.shields.io/badge/since-7.0.0-blue)](https://github.com/inaka/elvis_core/releases/tag/7.0.0) ![](https://img.shields.io/badge/BEAM-yes-orange)

The number of fields in a native record definition should be limited to a defined maximum.

This rule only checks native records, which were added in OTP 29.
For tuple records, see [Max Record Fields](max_record_fields.md).

## Avoid

```erlang
%% with #{max_fields => 2}
-record #user{name, email, age}.
```

## Prefer

```erlang
%% with #{max_fields => 2}
-record #contact{name, email}.
-record #user{contact, age}.
```

## Rationale

Limiting the number of fields in record definitions improves readability and
maintainability. Records with too many fields tend to represent too complex
structures that can generally be subdivided or split into more appropriate
ones that are easier to understand and work with.
Keeping records concise encourages clear,
focused logic and makes it easier to navigate the codebase.

## Options

- `max_fields :: non_neg_integer()`
  - default: `25`

## Example configuration

```erlang
{elvis_style, max_native_record_fields, #{max_fields => 30}}
```
