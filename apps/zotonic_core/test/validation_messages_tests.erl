-module(validation_messages_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

translated_defaults_test() ->
    Table = ets:new(validation_messages_test, [set, named_table]),
    ets:insert(Table, [
        {{plural, <<"Must not be less than {n} character long.">>,
                   <<"Must not be less than {n} characters long.">>},
         [{nl, {template_compiler_plural:english(),
                {<<"Minimaal {n} teken.">>, <<"Minimaal {n} tekens.">>}}}]},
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

length_plural_defaults_test() ->
    lists:foreach(fun({Key, MessageKey, Prefix}) ->
        lists:foreach(fun({N, Suffix}) ->
            Args = z_validation:rename_args(length, [{Key, N}], #context{}),
            ?assertEqual(<<Prefix/binary, (integer_to_binary(N))/binary, Suffix/binary>>,
                proplists:get_value(MessageKey, Args))
        end, [{0, <<" characters long.">>}, {1, <<" character long.">>},
              {2, <<" characters long.">>}])
    end, [{is, wrongLengthMessage, <<"Must be ">>},
          {minimum, tooShortMessage, <<"Must not be less than ">>},
          {maximum, tooLongMessage, <<"Must not be more than ">>}]),
    ?assertEqual([], z_validation:rename_args(length, [], #context{})),
    BinaryCount = z_validation:rename_args(length, [{is, <<"1">>}], #context{}),
    ?assertEqual(<<"Must be 1 character long.">>, proplists:get_value(wrongLengthMessage, BinaryCount)),
    Decimal = z_validation:rename_args(numericality, [{minimum, 1.5}], #context{}),
    ?assertEqual(<<"Must not be less than 1.5.">>, proplists:get_value(tooLowMessage, Decimal)).
