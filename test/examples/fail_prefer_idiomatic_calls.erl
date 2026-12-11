-module(fail_prefer_idiomatic_calls).

-export([
    variables/3, literals/0, nested_calls/1, updates/3, merges/1, matched_lookup/2,
    string_concat/2, string_equal/0, string_empty/0, list_append/2, small_mappings/2
]).

variables(Key, Value, Map) ->
    maps:put(Key, Value, Map).

literals() ->
    _ = maps:put(key, value, #{}),
    _ = maps:put({tag, -1}, #{nested => [1, <<"bytes">>]}, #{}),
    _ = maps:put(-1, -2.5, #{}),
    maps:put($a, -$b, #{}).

nested_calls(Map) ->
    _ = <<(map_size(maps:put(key, value, Map))):8>>,
    case maps:put(key, value, Map) of
        Updated -> Updated
    end.

updates(Key, Value, Map) ->
    _ = maps:update(Key, Value, Map),
    maps:update(key, <<1:8>>, #{key => old}).

merges(Map) ->
    _ = maps:merge(Map, #{key => value}),
    maps:merge(Map, #{first => 1, second => 2}).

matched_lookup(Key, Map) ->
    {ok, Value} = maps:find(Key, Map),
    Value.

string_concat(Left, Right) ->
    _ = string:concat(Left, Right),
    string:concat("left", "right").

string_equal() ->
    _ = string:equal("left", "right"),
    _ = string:equal([$a, $b], [97, 98]),
    string:equal(<<"left">>, <<"right">>).

string_empty() ->
    _ = string:is_empty(""),
    _ = string:is_empty([$a]),
    _ = string:is_empty(<<>>),
    string:is_empty(<<"text">>).

list_append(Left, Right) ->
    _ = lists:append(Left, Right),
    lists:append([first], [second]).

small_mappings(List, Tag) ->
    _ = lists:map(fun(X) -> X + 1 end, List),
    _ = lists:map(fun(X) -> {X, pending} end, List),
    _ = lists:map(fun(X) -> {X, X + 1} end, List),
    _ = lists:map(fun(X) -> tag(X, Tag) end, List),
    lists:map(fun(X) -> #{key => X} end, List).

tag(Item, Tag) ->
    {Tag, Item}.
