-module(survey_editor_validation_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

authorization_test() ->
    Path = [<<"validate">>, 1],
    Msg = #{payload => #{<<"expressions">> => [<<"country == 'us'">>]}},
    ?assertEqual({error, eacces}, m_survey_editor:m_get(Path, Msg, #context{})),
    ?assertEqual({error, eacces}, m_survey_editor:m_get(Path, Msg,
        #context{user_id = 1, acl_is_read_only = true})),
    ?assertMatch({ok, {[#{status := ok}], []}}, m_survey_editor:m_get(Path, Msg, #context{user_id = 1})),
    ?assertEqual({error, badarg}, m_survey_editor:m_get(Path, #{payload => #{}}, #context{user_id = 1})).

conditions_test() ->
    {ok, [Empty, Valid, Invalid, Unknown, Entities, Injected]} = survey_editor_validation:validate([
        <<"  ">>,
        <<"country == 'za' and consult_key == 'test'">>,
        <<"country ==">>,
        <<"country|filter_that_does_not_exist_7391">>,
        <<"country == &#39;za&#39;">>,
        <<"country }} ignored {{ other">>
    ]),
    ?assertEqual(unconditional, maps:get(status, Empty)),
    ?assertEqual(ok, maps:get(status, Valid)),
    ?assertEqual([<<"consult_key">>, <<"country">>], maps:get(variables, Valid)),
    ?assertEqual(error, maps:get(status, Invalid)),
    ?assertMatch([#{code := unknown_filter}], maps:get(diagnostics, Unknown)),
    ?assertEqual(ok, maps:get(status, Entities)),
    ?assertEqual(error, maps:get(status, Injected)).

filters_test() ->
    {module, filter_length} = code:ensure_loaded(filter_length),
    {ok, [Valid, WrongArity, Default]} = survey_editor_validation:validate([
        <<"answer|length > 2">>, <<"answer|length:1:2:3">>, <<"answer|default:'none' == 'none'">>
    ]),
    ?assertEqual(ok, maps:get(status, Valid)),
    ?assertMatch([#{code := filter_arguments}], maps:get(diagnostics, WrongArity)),
    ?assertEqual(ok, maps:get(status, Default)).

limits_test() ->
    ?assertEqual({error, badarg}, survey_editor_validation:validate(<<"not a list">>)),
    ?assertEqual({error, badarg}, survey_editor_validation:validate([1])),
    ?assertEqual({error, badarg}, survey_editor_validation:validate(lists:duplicate(129, <<>>))),
    ?assertEqual({error, badarg}, survey_editor_validation:validate([binary:copy(<<"a">>, 4097)])).

reference_variables_test() ->
    Cases = [
        {<<"profile.country == 1">>, [<<"profile">>]},
        {<<"profile.country == country">>, [<<"country">>, <<"profile">>]},
        {<<"answers[country].value == 1">>, [<<"answers">>, <<"country">>]},
        {<<"answers[profile.country] == 1">>, [<<"answers">>, <<"profile">>]},
        {<<"profile.country|default:country == 1">>, [<<"country">>, <<"profile">>]},
        {<<"profile['country'] == 'country'">>, [<<"profile">>]},
        {<<"country == &#39;za&#39;">>, [<<"country">>]}
    ],
    lists:foreach(fun({Expression, Variables}) ->
        ?assertMatch({ok, [#{status := ok, variables := Variables}]},
            survey_editor_validation:validate([Expression]))
    end, Cases).
