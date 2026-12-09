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
