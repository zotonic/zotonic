-module(z_mediaclass_tests).

-include_lib("eunit/include/eunit.hrl").

unknown_cast_test() ->
    State = {state, make_ref(), []},
    ?assertEqual(
        {stop, {unknown_cast, unexpected_message}, State},
        z_mediaclass:handle_cast(unexpected_message, State)
    ).
