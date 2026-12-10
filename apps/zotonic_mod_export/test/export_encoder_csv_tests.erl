-module(export_encoder_csv_tests).

-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

styled_cell_exports_plain_value_test() ->
    Context = #context{},
    {ok, State} = export_encoder_csv:init([{rsc_props, []}], Context),
    Cell = export_encoder:cell(2, #{ background_color => <<"#BBE1FA">> }),
    {ok, Encoded, _State} = export_encoder_csv:row([Cell, <<"Note">>], State, Context),
    ?assertEqual(<<"2,\"Note\"\r\n">>, Encoded).

resource_id_default_column_test() ->
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    Fields = export_value:rsc_props_default(C),
    ?assertEqual(<<"id">>, hd(Fields)),
    ?assertEqual(1, length([F || F <- Fields, F =:= <<"id">>])),
    ?assertEqual(1, export_value:value(1, <<"id">>, C)).
