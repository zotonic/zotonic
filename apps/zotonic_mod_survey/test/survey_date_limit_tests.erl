-module(survey_date_limit_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

respondent_date_test() ->
    {ok, _} = application:ensure_all_started(qdate),
    NY = #context{tz = <<"America/New_York">>},
    Tokyo = #context{tz = <<"Asia/Tokyo">>},
    F = fun filter_survey_date_limit:survey_date_limit/2,
    ?assertEqual(<<"2026-12-22">>, F(<<"2026-12-22">>, NY)),
    ?assertEqual(<<"2026-12-22">>, F(<<"2026-12-22">>, Tokyo)),
    ?assertEqual(undefined, F(<<"2025-02-29">>, NY)),
    ?assertEqual(undefined, F(<<"invalid">>, NY)),
    ?assertEqual(undefined, F(<<>>, NY)),
    ok = meck:new(calendar, [unstick, passthrough, no_link]),
    try
        %% Still December in New York, already January in Tokyo.
        ok = meck:expect(calendar, universal_time, fun() -> {{2026,1,1},{2,30,0}} end),
        ?assertEqual(<<"2025-12-31">>, F(<<"today">>, NY)),
        ?assertEqual(<<"2007-12-31">>, F(<<"-18 years">>, NY)),
        ?assertEqual(<<"2008-01-01">>, F(<<"-18 years">>, Tokyo)),
        %% The next day has no 02:30 in New York. Its calendar date is valid.
        ok = meck:expect(calendar, universal_time, fun() -> {{2026,3,7},{7,30,0}} end),
        ?assertEqual(<<"2026-03-08">>, F(<<"+1 day">>, NY))
    after
        meck:unload(calendar)
    end.

date_input_test() ->
    C = z_context:set_tz(<<"America/New_York">>, z_context:new(zotonic_site_testsandbox)),
    Block = #{<<"name">> => <<"birth_date">>, <<"minval">> => <<"2000-01-01">>,
        <<"maxval">> => <<"2026-07-01">>},
    {Html, _} = z_template:render_to_iolist("blocks/_block_view_survey_short_answer_date.tpl",
        [{blk, Block}], C),
    Input = iolist_to_binary(Html),
    ?assertMatch({_, _}, binary:match(Input, <<"min=\"2000-01-01\"">>)),
    ?assertMatch({_, _}, binary:match(Input, <<"max=\"2026-07-01\"">>)).
