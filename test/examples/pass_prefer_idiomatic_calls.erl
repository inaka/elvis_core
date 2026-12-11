-module(pass_prefer_idiomatic_calls).

-export([
    alternative/3,
    non_literal_argument/0,
    conditional_map/3,
    computed_arguments/2,
    dynamic_calls/3,
    computed_update/1,
    dynamic_merges/2,
    lookup_case/2,
    returned_lookup/2,
    bound_lookup/2,
    computed_lookup/1,
    string_arguments/2,
    string_representations/0,
    other_string_calls/2,
    list_arguments/2,
    mapping_callbacks/2,
    mapping_clauses/1,
    large_mappings/1,
    computed_mapping_list/0
]).

alternative(Key, Value, Map) ->
    Map#{Key => Value}.

non_literal_argument() ->
    maps:put(owner, path(), #{}).

path() -> "/users".

conditional_map(Source, Cached, Stored) ->
    maps:put(
        status,
        ready,
        case Source of
            cache -> Cached;
            disk -> Stored
        end
    ).

computed_arguments(Map, List) ->
    maps:put(key, value, maps:new()),
    maps:put(length(List) + 1, value, Map),
    maps:put({tag, List}, value, Map),
    maps:put(key, #{nested => List}, Map),
    maps:put(key, Map#{key => other}, Map).

dynamic_calls(Module, Function, Map) ->
    _ = fun maps:put/3,
    _ = Module:put(key, value, Map),
    maps:Function(key, value, Map).

computed_update(Map) ->
    maps:update(key, path(), Map).

dynamic_merges(Map, Other) ->
    _ = maps:merge(Map, Other),
    _ = maps:merge(Map, #{}),
    _ = maps:merge(#{key => value}, Other),
    _ = maps:merge(Map, #{key => path()}),
    maps:merge(Map, #{key => Other}).

lookup_case(Key, Map) ->
    case maps:find(Key, Map) of
        {ok, Value} -> Value;
        error -> missing
    end.

returned_lookup(Key, Map) ->
    {ok, _Value} = maps:find(Key, Map).

bound_lookup(Key, Map) ->
    Result = {ok, Value} = maps:find(Key, Map),
    {Result, Value}.

computed_lookup(Map) ->
    {ok, Value} = maps:find(path(), Map),
    Value.

string_arguments(Left, Right) ->
    _ = string:equal(Left, Right),
    _ = string:equal("text", Right),
    _ = string:is_empty(Left),
    string:concat(path(), "suffix").

string_representations() ->
    _ = string:equal("a", <<"a">>),
    _ = string:equal(["a"], "a"),
    _ = string:equal(["a"], ["a"]),
    _ = string:equal([$a | <<"b">>], "ab"),
    _ = string:is_empty([[], <<>>]),
    _ = string:is_empty([""]),
    string:is_empty([<<"text">>]).

other_string_calls(Left, Right) ->
    _ = fun string:concat/2,
    _ = string:equal(Left, Right, false),
    string:equal(Left, Right, true, nfc).

list_arguments(Left, Right) ->
    _ = lists:append(path(), Right),
    _ = lists:append(Left, lists:reverse(Right)),
    _ = lists:append([Left], Right),
    lists:append([Left, Right]).

mapping_callbacks(List, Callback) ->
    _ = lists:map(fun erlang:abs/1, List),
    _ = lists:map(Callback, List),
    lists:map(fun(X) -> abs(X) end, List).

mapping_clauses(List) ->
    _ = lists:map(fun({_, Value}) -> Value end, List),
    _ = lists:map(fun(X) when is_integer(X) -> X + 1 end, List),
    _ = lists:map(
        fun
            ({ok, Value}) -> Value;
            ({error, _}) -> undefined
        end,
        List
    ),
    lists:map(fun(X) -> Value = abs(X), Value end, List).

large_mappings(List) ->
    _ = lists:map(fun(X) -> integer_to_list(abs(X), 16) end, List),
    _ = lists:map(fun(X) -> #{id => X, status => pending} end, List),
    lists:map(fun(X) -> <<X:16, 0:16>> end, List).

computed_mapping_list() ->
    lists:map(fun(X) -> X + 1 end, lists:seq(1, 3)).
