-module(filter_to_date_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

conversion_test() ->
    C = #context{},
    ?assertEqual({{2024,2,29},{0,0,0}}, filter_to_date:to_date(<<"2024-02-29">>, C)),
    ?assertEqual({{2024,2,29},{12,30,0}}, filter_to_date:to_date("2024-02-29 12:30:00", C)),
    ?assertEqual({{1970,1,1},{0,0,0}}, filter_to_date:to_date(0, C)),
    ?assertEqual({{1970,1,1},{0,0,0}}, filter_to_date:to_date(<<"0">>, C)),
    ?assertEqual({{2024,2,29},{0,0,0}}, filter_to_date:to_date({2024,2,29}, C)),
    lists:foreach(fun(Value) ->
        ?assertEqual(undefined, filter_to_date:to_date(Value, C))
    end, [undefined, <<>>, <<"not a date">>, <<"2023-02-29">>, {2023,2,29},
          {{2024,1,1},{24,0,0}}, #{}, false]).


yesterday_year_boundary_test() ->
    Now = {{2026,1,1},{12,30,0}},
    Yesterday = {{2025,12,31},{12,30,0}},
    ok = meck:new(calendar, [unstick, passthrough, no_link]),
    ok = meck:expect(calendar, universal_time, fun() -> Now end),
    try
        lists:foreach(fun(Value) ->
            ?assertEqual(Yesterday, z_datetime:to_datetime(Value)),
            ?assertEqual(Yesterday, filter_to_date:to_date(Value, #context{}))
        end, [<<"yesterday">>, "yesterday"])
    after
        meck:unload(calendar)
    end.
