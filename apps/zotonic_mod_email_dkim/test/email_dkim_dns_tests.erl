-module(email_dkim_dns_tests).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("template_compiler/include/template_compiler.hrl").

record_comparison_test() ->
    Expected = <<"v=DKIM1; k=rsa; p=abcDEF==">>,
    ?assert(z_email_dkim_dns:matches(["v=DKIM1; p=abc", "DEF==; k=rsa;"], Expected)),
    ?assert(z_email_dkim_dns:matches(<<"p=abc\r\n DEF==">>, Expected)),
    lists:foreach(fun(Value) ->
        ?assertNot(z_email_dkim_dns:matches(Value, Expected))
    end, [<<"p=other">>, <<"p=">>, <<"p=abcDEF==; p=abcDEF==">>,
          <<"v=DKIM2; p=abcDEF==">>, <<"k=ed25519; p=abcDEF==">>, <<"broken">>]).

permissions_test() ->
    ?assertEqual({error, eacces}, m_email_dkim:check_dns(#context{})).

authoritative_lookup_test() ->
    meck:new(inet_res, [unstick, passthrough, no_link]),
    try
        meck:expect(inet_res, lookup, fun
            ("selector._domainkey.example.com", in, ns, [], 1500) -> [];
            ("_domainkey.example.com", in, ns, [], 1500) -> [];
            ("example.com", in, ns, [], 1500) -> ["ns.example.com"];
            ("ns.example.com", in, a, [], 1500) -> [{192,0,2,1}];
            ("ns.example.com", in, aaaa, [], 1500) -> []
        end),
        meck:expect(inet_res, resolve, fun(Name, in, txt, Options, 1500) ->
            ?assertEqual([{nameservers, [{{192,0,2,1},53}]}, {recurse,false}], Options),
            Header = inet_dns:make_header([{aa, true}]),
            RR = inet_dns:make_rr([{domain, Name}, {type, txt}, {class, in},
                {data, ["v=DKIM1; p=abc", "DEF=="]}]),
            {ok, inet_dns:make_msg([{header, Header}, {anlist, [RR]}])}
        end),
        ?assertEqual(ok, z_email_dkim_dns:check("selector._domainkey." ++ <<"example.com">>, <<"p=abcDEF==">>)),
        ?assertEqual({error, mismatch}, z_email_dkim_dns:check("selector._domainkey.example.com", <<"p=other">>)),
        meck:expect(inet_res, resolve, fun(_, _, _, _, _) -> {error, nxdomain} end),
        ?assertEqual({error, missing}, z_email_dkim_dns:check("selector._domainkey.example.com", <<"p=abc">>))
    after
        meck:unload(inet_res)
    end.

result_template_test() ->
    ok = z_sites_manager:await_startup(zotonic_site_testsandbox),
    C = z_context:set_language(en, z_context:new(zotonic_site_testsandbox)),
    Template = filename:join([code:priv_dir(zotonic_mod_email_dkim),
        "templates", "_email_dkim_dns_result.tpl"]),
    lists:foreach(fun({Result, Expected}) ->
        {Html, _} = z_template:render_to_iolist(#template_file{filename=Template, template = <<"_email_dkim_dns_result.tpl">>}, [{result, Result}], C),
        ?assertNotEqual(nomatch, binary:match(iolist_to_binary(Html), Expected))
    end, [{ok, <<"matches this site">>},
          {{error, missing}, <<"No DKIM TXT record">>},
          {{error, mismatch}, <<"does not match">>},
          {{error, multiple}, <<"More than one TXT">>},
          {{error, dns}, <<"could not be completed">>}]).
