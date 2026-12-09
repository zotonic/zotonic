-module(admin_block_name_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

block_name_roundtrip_test() ->
    C = z_acl:sudo(z_context:new(zotonic_site_testsandbox)),
    Name = <<"L'été & \"news\" <test>"/utf8>>,
    Stored = z_sanitize:escape_props(#{<<"blocks">> => [#{<<"name">> => Name, <<"type">> => <<"text">>}]}, C),
    [Block] = maps:get(<<"blocks">>, Stored),
    Content = z_template:render("_admin_edit_block_li.tpl", [{blk, Block}], C),
    {Html, _} = z_render:render_to_iolist(Content, C),
    {match, [Value]} = re:run(iolist_to_binary(Html),
        <<"name=\"blocks\\[\\]\\.name\"\\s+value=\"([^\"]*)\"">>, [{capture, [1], binary}]),
    ?assertEqual(Name, z_html:unescape(Value)),
    Resaved = z_sanitize:escape_props(#{<<"blocks">> => [Block#{<<"name">> => z_html:unescape(Value)}]}, C),
    ?assertEqual(Stored, Resaved).
