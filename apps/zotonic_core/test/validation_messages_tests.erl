-module(validation_messages_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

translated_defaults_test() ->
    Table = ets:new(validation_messages_test, [set, named_table]),
    ets:insert(Table, [
        {<<"Must not be less than {n} characters long.">>, [{nl, <<"Minimaal {n} tekens.">>}]},
        {<<"Must be a number.">>, [{nl, <<"Vul een getal in.">>}]}
    ]),
    Context = #context{language = [nl], translation_table = Table},
    try
        {_, LengthScript} = validator_base_length:render_validator(
            length, <<"field">>, <<"field">>, [{minimum, 6}], Context),
        ?assertNotEqual(nomatch, binary:match(iolist_to_binary(LengthScript), <<"Minimaal 6 tekens.">>)),
        {_, NumberScript} = validator_base_numericality:render_validator(
            numericality, <<"field">>, <<"field">>, [], Context),
        ?assertNotEqual(nomatch, binary:match(iolist_to_binary(NumberScript), <<"Vul een getal in.">>)),
        English = z_validation:rename_args(length, [{minimum, 6}], Context#context{language = [en]}),
        ?assertEqual(<<"Must not be less than 6 characters long.">>, proplists:get_value(tooShortMessage, English))
    after
        ets:delete(Table)
    end.

custom_messages_test() ->
    Args = z_validation:rename_args(length,
        [{too_short_message, <<"Custom">>}, {tooLongMessage, <<>>}, {minimum, 3}], #context{}),
    ?assertEqual([<<"Custom">>], proplists:get_all_values(tooShortMessage, Args)),
    ?assertEqual([<<>>], proplists:get_all_values(tooLongMessage, Args)),
    ?assertEqual([{failureMessage, <<"Custom">>}],
        z_validation:rename_args(custom, [{failure_message, <<"Custom">>}], #context{})).

other_defaults_test() ->
    lists:foreach(fun({Type, Message}) ->
        ?assertEqual(Message, proplists:get_value(failureMessage,
            z_validation:rename_args(Type, [], #context{})))
    end, [{date, <<"Incorrect date.">>}, {confirmation, <<"Does not match.">>},
          {acceptance, <<"Must be accepted.">>}]).
