%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2009-2026 Marc Worrell
%% @doc Server for matching the request path to correct site and dispatch rule.
%% @end

%% Copyright 2009-2026 Marc Worrell
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%     http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.

-module(z_sites_dispatcher).
-author("Marc Worrell <marc@worrell.nl>").

-behaviour(gen_server).
-behaviour(cowboy_middleware).


%% gen_server exports
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2, code_change/3]).
-export([start_link/0, start_link/1]).

%% cowboy middleware
-export([execute/2]).

%% interface functions
-export([
    dispatch/2,
    dispatch/5,
    dispatch_url/1,
    dispatch_path/2,
    dispatch_trace/2,
    dispatch_trace/3,
    get_fallback_site/0,
    get_site_for_hostname/1,
    match_site/1,
    get_site_for_url/1,
    update_hosts/0,
    update_dispatchinfo/0
]).

%% Exports for dispatch bindings
-export([
    is_bind_language/2
]).


-export([
    collect_dispatchrules/0,
    collect_dispatchrules/1,
    fetch_dispatchinfo/1
]).

-include_lib("zotonic.hrl").

-type site_dispatch_list() :: #site_dispatch_list{}.
-type dispatch_rule() :: dispatch_compiler:dispatch_rule()
                       | dispatch_rsc_rule().
-type dispatch_rsc_rule() :: {Name::atom(), RscName::atom(), Handler::any(), HandlerArgs::list()}.
-type binding() :: dispatch_compiler:binding() | {atom(), atom()}.
-type bindings() :: list(binding()).
-type hostname() :: binary() | string().

-record(state, {
    rules = [] :: list(dispatch_rule()),
    fallback_site = zotonic_site_status :: atom()
}).

-record(dispatch_nomatch, {
    site = undefined :: atom(),
    host = <<>> :: binary(),
    path_tokens = [] :: [binary()],
    bindings = [] :: bindings(),
    context = undefined :: #context{} | undefined
}).

-record(dispatch_controller, {
    dispatch_rule = undefined :: atom(),
    controller = undefined :: atom(),
    controller_options = [] :: list(),
    path_tokens = [] :: [binary()],
    bindings :: bindings(),
    context :: z:context()
}).

-record(redirect, {
    site :: atom(),
    location :: binary() | undefined,
    is_permanent :: boolean()
}).

-record(redirect_protocol, {
    site :: atom(),
    protocol :: http | https,
    host :: binary(),
    is_permanent :: boolean()
}).

-record(stop_request, {
    status :: pos_integer(),
    is_static = false :: boolean()
}).

-type redirect() :: #redirect{}.
-type redirect_protocol() :: #redirect_protocol{}.
-type stop_request() :: #stop_request{}.

-type dispatch() :: #dispatch_controller{}
                  | #dispatch_nomatch{}
                  | redirect()
                  | redirect_protocol()
                  | stop_request().

-type trace_step() :: undefined
                    | match
                    | try_match
                    | dispatch_rewrite
                    | forced_protocol_switch
                    | notify_dispatch
                    | rewrite_id
                    | rewrite_match
                    | rewrite_nomatch.

-type trace() :: #{
    path := binary() | [ binary() ] | undefined,
    step := trace_step(),
    args := proplists:proplist()
}.

-export_type([
    site_dispatch_list/0,
    dispatch/0,
    dispatch_rule/0,
    dispatch_rsc_rule/0,
    redirect/0,
    redirect_protocol/0,
    stop_request/0,
    hostname/0,
    trace_step/0,
    bindings/0,
    binding/0,
    trace/0
]).

%% ETS table holding the mapping from host names to sites.
-define(ETS_HOSTS, ?MODULE).

%% ETS table holding the mapping for resources to dispatch rules.
%% Index is a tuple {site, resource_name}. Value is the best dispatch rule.
%% Both the atom and binary value of the resource name is stored.
-define(ETS_RSC_TO_DISPATCH, z_sites_dispatcher_rsc2disp).


%%====================================================================
%% API
%%====================================================================

%% @doc Starts the server
-spec start_link() -> {ok, pid()} | ignore | {error, term()}.
start_link() ->
    start_link([]).

-spec start_link(list()) -> {ok, pid()} | ignore | {error, term()}.
start_link(Args) when is_list(Args) ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, Args, []).


%% @doc Collect dispatch information from all sites and recompiles the dispatch rules.
-spec update_dispatchinfo() -> ok.
update_dispatchinfo() ->
    gen_server:cast(?MODULE, update_dispatchinfo).


%% @doc Update the host/site mappings
-spec update_hosts() -> ok.
update_hosts() ->
    gen_server:cast(?MODULE, update_hosts).


%% @doc Cowboy middleware, route the new request. Continue with the cowmachine,
%%      requests a redirect or return a 400 on an unknown host.
%%      The cowmachine_proxy middleware must have been called before this.
-spec execute(Req, Env) -> Result when
    Req :: cowboy_req:req(),
    Env :: cowboy_middleware:env(),
    Result :: {ok, Req1, Env1}
            | {stop, Req1},
    Req1 :: cowboy_req:req(),
    Env1 :: cowboy_middleware:env().
execute(Req, Env) ->
    case dispatch(Req, Env) of
        #dispatch_controller{} = Match ->
            Context = Match#dispatch_controller.context,
            BindingsMap = maps:from_list( Match#dispatch_controller.bindings ),
            % Ensure that sensitive data is only traceable in development environment
            case m_site:environment(Context) of
                development -> ok;
                _ ->
                    case proplists:get_bool(sensitive, Match#dispatch_controller.controller_options) of
                        true -> erlang:process_flag(sensitive, true);
                        false -> ok
                    end
            end,
            Metrics = #{
                site => z_context:site(Context),
                peer_ip => m_req:get(peer_ip, Context),
                controller => Match#dispatch_controller.controller,
                controller_options => Match#dispatch_controller.controller_options,
                dispatch_rule => Match#dispatch_controller.dispatch_rule
            },
            cast_metrics_data(Metrics, Req),
            {ok, Req#{
                bindings => BindingsMap
            }, Env#{
                site => z_context:site(Context),
                cowmachine_controller => Match#dispatch_controller.controller,
                cowmachine_controller_options => Match#dispatch_controller.controller_options,
                cowmachine_context => Context,

                dispatch_rule => Match#dispatch_controller.dispatch_rule,
                path_tokens => Match#dispatch_controller.path_tokens,
                bindings => BindingsMap
            }};
        #dispatch_nomatch{site = Site, bindings = Bindings, context = Context} ->
            Metrics = #{
                site => z_context:site(Context)
            },
            cast_metrics_data(Metrics, Req),
            handle_error(404, cowboy_req:method(Req), Site, Req, Env, Bindings, Context);
        #redirect{ site = Site, location = undefined, is_permanent = IsPermanent } ->
            Metrics = #{
                site => Site
            },
            cast_metrics_data(Metrics, Req),
            case z_sites_manager:wait_for_running(Site) of
                ok ->
                    Uri = z_context:abs_url(raw_path(Req), z_context:new(Site)),
                    redirect(Uri, IsPermanent, Req);
                {error, _} ->
                    stop_request(503, Req, Env)
            end;
        #redirect{ site = Site, location = NewPathOrURI, is_permanent = IsPermanent} ->
            Metrics = #{
                site => Site,
                peer_ip => maps:get(cowmachine_remote_ip, Env)
            },
            cast_metrics_data(Metrics, Req),
            case z_sites_manager:wait_for_running(Site) of
                ok ->
                    Uri = z_context:abs_url(NewPathOrURI, z_context:new(Site)),
                    redirect(Uri, IsPermanent, Req);
                {error, _} ->
                    stop_request(503, Req, Env)
            end;
        #redirect_protocol{ protocol = Protocol, host = Host, is_permanent = IsPermanent } ->
            Uri = iolist_to_binary([
                        z_convert:to_binary(Protocol),
                        <<"://">>,
                        Host,
                        raw_path(Req)]),
            redirect(Uri, IsPermanent, Req);
        #stop_request{ status = RespCode, is_static = true } ->
            handle_error(RespCode, cowboy_req:method(Req), undefined, Req, Env, [], undefined);
        #stop_request{ status = RespCode } ->
            stop_request(RespCode, Req, Env)
    end.

cast_metrics_data(Metrics, Req) ->
    cowboy_req:cast({set_options, #{ metrics_user_data => Metrics }}, Req).

%% @doc Match the host and path to a dispatch rule.
-spec dispatch(cowboy_req:req(), cowboy_middleware:env()) -> dispatch().
dispatch(Req, Env) ->
    TempContext = #{ cowreq => Req, cowenv => Env },
    Host = cowmachine_req:host(TempContext),
    Scheme = cowmachine_req:scheme(TempContext),
    Path = cowboy_req:path(Req),
    Method = cowboy_req:method(Req),
    DispReq = #dispatch{
        host = Host,
        path = Path,
        method = Method,
        protocol = Scheme,
        tracer_pid = undefined
    },
    z_memo:enable(),
    dispatch_1(DispReq, Req, Env).


%% @doc Dispatch an URL, return the extracted dispatch information and bindings. Used
%% for matching URLs to dispatch rules and ids.
-spec dispatch_url( binary() | string() ) -> {ok, map()} | {error, non_neg_integer() | invalid}.
dispatch_url( Url ) ->
    case uri_string:parse( unicode:characters_to_binary(Url, utf8) ) of
        #{
            host := Host,
            path := Path,
            scheme := Scheme
        } when Scheme =:= <<"http">>; Scheme =:= <<"https">> ->
            Protocol = case Scheme of
                <<"https">> -> https;
                <<"http">> -> http
            end,
            DispReq = #dispatch{
                host = z_string:to_lower(Host),
                path = Path,
                method = <<"GET">>,
                protocol = Protocol
            },
            dispatch_dispreq(DispReq);
        _ ->
            {error, invalid}
    end.


%% @doc Dispatch a path for a host, return the extracted dispatch information and bindings. Used
%% for matching URLs to dispatch rules and ids.
-spec dispatch_path( binary() | string(), z:context() ) -> {ok, map()} | {error, non_neg_integer() | invalid}.
dispatch_path( Path, Context ) ->
    DispReq = #dispatch{
        host = z_context:hostname(Context),
        path = Path,
        method = <<"GET">>,
        protocol = https
    },
    dispatch_dispreq(DispReq).

dispatch_dispreq(DispReq) ->
    case dispatch_1(DispReq, undefined, undefined) of
        #dispatch_controller{} = Match ->
            Context = Match#dispatch_controller.context,
            BindingsMap = maps:from_list( Match#dispatch_controller.bindings ),
            {ok, #{
                site => z_context:site(Context),
                context => Context,
                controller => Match#dispatch_controller.controller,
                controller_options => Match#dispatch_controller.controller_options,
                dispatch_rule => Match#dispatch_controller.dispatch_rule,
                path_tokens => Match#dispatch_controller.path_tokens,
                bindings => BindingsMap
            }};
        #dispatch_nomatch{} ->
            {error, nomatch};
        #redirect{ site = Site, location = NewPathOrURI, is_permanent = IsPermanent } ->
            {ok, #{
                site => Site,
                redirect => NewPathOrURI,
                is_permanent => IsPermanent
            }};
        #redirect_protocol{ protocol = Protocol, host = Host, is_permanent = IsPermanent } ->
            {ok, #{
                redirect_protocol => Protocol,
                redirect_host => Host,
                is_permanent => IsPermanent
            }};
        #stop_request{ status = RespCode } ->
            {error, RespCode}
    end.


-spec dispatch( binary() | string(), binary() | string(), binary() | string(), boolean(), pid() | undefined ) -> dispatch().
dispatch(Method, Host, Path, IsSsl, OptTracerPid) when is_boolean(IsSsl) ->
    Protocol = case IsSsl of
        true -> https;
        false -> http
    end,
    DispReq = #dispatch{
        host = z_string:to_lower(z_convert:to_binary(Host)),
        path = z_convert:to_binary(Path),
        method = z_convert:to_binary(Method),
        protocol = Protocol,
        tracer_pid = OptTracerPid
    },
    dispatch_1(DispReq, undefined, undefined).


-spec dispatch_trace( binary(), z:context() ) -> {ok, [ trace() ]} | {error, timeout}.
dispatch_trace(Path, Context) ->
    dispatch_trace(https, Path, Context).

-spec dispatch_trace( http | https, binary(), z:context() ) -> {ok, [ trace() ]} | {error, timeout}.
dispatch_trace(Protocol, Path, Context) ->
    TracerPid = z_proc:spawn_link_md(fun tracer/0),
    AbsPath = ensure_abs(Path),
    dispatch(<<"GET">>, z_context:hostname(Context), AbsPath, Protocol =:= https, TracerPid),
    TracerPid ! {fetch, self()},
    receive
        {final_trace, Traces} ->
            {ok, Traces}
        after 5000 ->
            {error, timeout}
    end.

%% @doc Retrieve the fallback site.
-spec get_fallback_site() -> {ok, atom()} | undefined.
get_fallback_site() ->
    get_site_for_hostname('*').

%% @doc Fetch the site handling the given hostname (with optional port).
%% Exact hosts take precedence over wildcard aliases such as "*.example.com".
%% Wildcards match one DNS label. The global '*' fallback must be requested explicitly.
-spec get_site_for_hostname(string()|binary()|'*') -> {ok, atom()} | undefined.
get_site_for_hostname(Hostname) when is_list(Hostname) ->
    get_site_for_hostname(list_to_binary(Hostname));
get_site_for_hostname(Hostname) ->
    case match_site(Hostname) of
        {ok, Site, _Match} -> {ok, Site};
        undefined -> undefined
    end.

%% Return the configured name so TLS can distinguish wildcard matches.
-spec match_site(binary() | '*') -> {ok, atom(), binary() | '*'} | undefined.
match_site(Hostname) ->
    match_site(Hostname, ?ETS_HOSTS).

match_site(Hostname, Table) ->
    case lookup_host(Table, strip_port(Hostname)) of
        [{_, unavailable}] -> undefined;
        [{Match, Site, _Redirect}] -> {ok, Site, Match};
        [] -> undefined
    end.

%% Keep the alias redirect setting and the original request hostname intact.
-spec lookup_host(Table, Host) -> Matches when
    Table :: ets:table(),
    Host :: binary() | '*' | undefined,
    Matches :: [{binary(), unavailable} | {binary() | '*', atom(), binary() | undefined}].
lookup_host(Table, Host) ->
    case ets:lookup(Table, Host) of
        [] when is_binary(Host) ->
            lookup_wildcard(Table, binary:split(Host, <<".">>));
        Matches ->
            Matches
    end.

%% Only accept hostname labels, never arbitrary prefixes from a Host header.
lookup_wildcard(_, [<<"-", _/binary>>, _]) ->
    [];
lookup_wildcard(Table, [Label, Suffix]) when byte_size(Label) > 0, byte_size(Label) =< 63, Suffix =/= <<>> ->
    case is_label_tail(Label) of
        true -> ets:lookup(Table, <<"*.", Suffix/binary>>);
        false -> []
    end;
lookup_wildcard(_, _) ->
    [].

is_label_tail(<<>>) -> true;
is_label_tail(<<"-">>) -> false;
is_label_tail(<<C, Rest/binary>>) when C >= $a, C =< $z; C >= $0, C =< $9; C =:= $- ->
    is_label_tail(Rest);
is_label_tail(_) -> false.

%% @doc Only explicit hosts establish local URL trust (e.g. login redirects).
%% A wildcard may also cover subdomains delegated to other services.
-spec get_site_for_url( binary() | string() ) -> {ok, atom()} | undefined.
get_site_for_url(Url) ->
    get_site_for_url(Url, ?ETS_HOSTS).

get_site_for_url(Url, Table) ->
    UrlBin = unicode:characters_to_binary(Url, utf8),
    case uri_string:parse(UrlBin) of
        #{ host := Host } ->
            case ets:lookup(Table, strip_port(Host)) of
                [{_, unavailable}] -> undefined;
                [{<<"*.", _/binary>>, _, _}] -> undefined;
                [{_, Site, _}] -> {ok, Site};
                [] -> undefined
            end;
        #{} ->
            undefined;
        {error, invalid_uri, _Path} ->
            ?LOG_NOTICE(#{
                text => <<"Invalid URL, not site matched">>,
                url => UrlBin
            }),
            undefined
    end.


%%====================================================================
%% Internal functions
%%====================================================================

ensure_abs(<<>>) -> <<"/">>;
ensure_abs(<<$/, _/binary>> = P) -> P;
ensure_abs(P) -> <<$/, P/binary>>.

tracer() ->
    tracer_loop([]).

tracer_loop(Acc) ->
    receive
        #{ path := Path } = Trace when is_map(Trace) ->
            TraceFlatten = Trace#{
                path => maybe_flatten(Path)
            },
            tracer_loop([TraceFlatten|Acc]);
        {fetch, Pid} ->
            Acc1 = lists:reverse(Acc),
            Pid ! {final_trace, Acc1}
    end.

maybe_flatten(undefined) -> undefined;
maybe_flatten(Path) when is_binary(Path) -> Path;
maybe_flatten([X|_] = Path) when is_binary(X) -> Path;
maybe_flatten([X|_] = Path) when is_integer(X) -> z_convert:to_binary(Path);
maybe_flatten([]) -> <<>>.


set_server_header(Req) ->
    Server = z_context:trim_header_value(cowmachine_response:server_header()),
    cowboy_req:set_resp_header(<<"server">>, Server, Req).

raw_path(Req) ->
    Path = drop_extra_slashes(cowboy_req:path(Req)),
    case cowboy_req:qs(Req) of
        <<>> -> Path;
        Qs -> <<Path/binary, $?, Qs/binary>>
    end.

%% Prevent that if the path is "//example.com" that we will redirect to https://example.com.
%% As multiple '/' in front of the path is illegal, we just drop the extra '/'.
drop_extra_slashes(<<"//", Path/binary>>) ->
    drop_extra_slashes(<<"/", Path/binary>>);
drop_extra_slashes(Path) ->
    Path.

redirect(Uri, IsPermanent, Req) ->
    Location = z_context:trim_header_value(Uri),
    Req1 = cowboy_req:set_resp_header(<<"location">>, Location, set_server_header(Req)),
    {stop, cowboy_req:reply(case IsPermanent of true -> 301; false -> 302 end, Req1)}.

%% ---------------------------------------------------------------------------------------

stop_request(RespCode, Req, Env) ->
    Method = cowboy_req:method(Req),
    case ets:lookup(?ETS_HOSTS, '*') of
        [] ->
            handle_error(RespCode, Method, undefined, Req, Env, [], undefined);
        [{_, Site, _}] ->
            case z_sites_manager:wait_for_running(Site, 1) of
                ok ->
                    Context = z_context:set_reqdata(Req, z_context:new(Site)),
                    handle_error(RespCode, Method, Site, Req, Env, [], Context);
                {error, _} ->
                    handle_error(RespCode, Method, undefined, Req, Env, [], undefined)
            end
    end.


handle_error(RespCode, <<"GET">>, undefined, Req, _Env, _Bindings, _Context) ->
    send_static_response(RespCode, Req);
handle_error(RespCode, _Method, undefined, Req, _Env, _Bindings, _Context) ->
    {stop, cowboy_req:reply(RespCode, set_server_header(Req))};
handle_error(_RespCode, <<"CONNECT">>, _Site, Req, _Env, _Bindings, _Context) ->
    {stop, cowboy_req:reply(400, set_server_header(Req))};
handle_error(RespCode, Method, Site, Req, Env, Bindings, Context) when Method =:= <<"GET">>; Method =:= <<"POST">> ->
    BindingsMap = maps:from_list(Bindings),
    {ok, Req#{
        bindings => BindingsMap
    }, Env#{
        site => Site,
        cowmachine_controller => controller_http_error,
        cowmachine_controller_options => [ {http_status_code, RespCode} ],
        cowmachine_context => Context,
        path_tokens => [],
        bindings => BindingsMap
    }};
handle_error(RespCode, _Method, _Site, Req, _Env, _Bindings, _Context) ->
    {stop, cowboy_req:reply(RespCode, set_server_header(Req))}.

send_static_response(RespCode, Req) ->
    ErrorFile = filename:join(z_config:get(html_error_path), integer_to_list(RespCode)++".html"),
    case filelib:is_regular(ErrorFile) of
        true ->
            {ok, Html} = file:read_file(ErrorFile),
            Req1 = cowboy_req:set_resp_header(<<"content-type">>, <<"text/html; charset=utf8">>, Req),
            Req2 = cowboy_req:set_resp_body(Html, Req1),
            {stop, cowboy_req:reply(RespCode, set_server_header(Req2))};
        false ->
            {stop, cowboy_req:reply(RespCode, set_server_header(Req))}
    end.

%% ---------------------------------------------------------------------------------------

%% Always redirect to https
-spec dispatch_1( #dispatch{}, undefined | cowboy_req:req(), undefined | cowboy_middleware:env() ) -> dispatch().
dispatch_1(DispReq, OptReq, OptEnv) ->
    dispatch_host(lookup_host(?ETS_HOSTS, DispReq#dispatch.host), DispReq, OptReq, OptEnv).

%% Never pass the request or its cookies to another site's error handler.
dispatch_host([{_, unavailable}], _, _, _) ->
    #stop_request{status = 503, is_static = true};
dispatch_host(Matches, #dispatch{ protocol = http, host = Hostname } = DispReq, OptReq, OptEnv) when Hostname =/= undefined ->
    % If we redirect to https, then first check if we also have to change the hostname.
    % Otherwise we might have a mismatch between the certs and the requested hostname.
    case Matches of
        [] ->
            case find_no_host_match(DispReq, OptReq, OptEnv) of
                {fallback, FallbackSite} ->
                    redirect_protocol(FallbackSite, Hostname, DispReq#dispatch.tracer_pid, []);
                Other ->
                    Other
            end;
        [{_, Site, _}] ->
            redirect_protocol(Site, Hostname, DispReq#dispatch.tracer_pid, [])
    end;
dispatch_host(Matches, DispReq, OptReq, OptEnv) ->
    case Matches of
        [] ->
            % Check for fallback sites or other site handling this hostname
            case find_no_host_match(DispReq, OptReq, OptEnv) of
                {fallback, Site} ->
                    dispatch_site_if_running(DispReq, OptReq, OptEnv, Site, [{http_status_code, 400}]);
                Other ->
                    Other
            end;
        [{_, Site, undefined}] ->
            dispatch_site_if_running(DispReq, OptReq, OptEnv, Site, []);
        [{_, Site, _Redirect}] ->
            case DispReq#dispatch.path of
                <<"/.well-known/", _/binary>> ->
                    dispatch_site_if_running(DispReq, OptReq, OptEnv, Site, []);
                _ ->
                    redirect_to_site_if_running(DispReq, OptReq, OptEnv, Site, [])
            end
    end.

-spec redirect_to_site_if_running(Dispatch, Req, Env, Site, ExtraBindings) -> dispatch() when
    Dispatch :: #dispatch{},
    Req :: undefined | cowboy_req:req(),
    Env :: undefined | cowboy_middleware:env(),
    Site :: atom(),
    ExtraBindings :: proplists:proplist().
redirect_to_site_if_running(DispReq, OptReq, OptEnv, Site, ExtraBindings) ->
    case z_sites_manager:wait_for_running(Site) of
        ok ->
            Context = z_context:init_cowdata(OptReq, OptEnv, z_context:new(Site)),
            case z_notifier:first(#dispatch_host{
                    host = DispReq#dispatch.host,
                    path = DispReq#dispatch.path,
                    method = DispReq#dispatch.method,
                    protocol = DispReq#dispatch.protocol
                }, Context)
            of
                undefined ->
                    #redirect{
                        site = Site,
                        location = undefined,
                        is_permanent = true
                    };
                {ok, #dispatch_redirect{ location = Location, is_permanent = IsPermanent }} ->
                    #redirect{
                        site = Site,
                        location = Location,
                        is_permanent = IsPermanent
                    }
            end;
        {error, timeout} ->
            #stop_request{ status = 503 };
        {error, _} ->
            redirect_fallback(DispReq, OptReq, OptEnv, ExtraBindings)
    end.

-spec dispatch_site_if_running(Dispatch, Req, Env, Site, ExtraBindings) -> dispatch() when
    Dispatch :: #dispatch{},
    Req :: undefined | cowboy_req:req(),
    Env :: undefined | cowboy_middleware:env(),
    Site :: atom(),
    ExtraBindings :: proplists:proplist().
dispatch_site_if_running(DispReq, OptReq, OptEnv, Site, ExtraBindings) ->
    case z_sites_manager:wait_for_running(Site) of
        ok ->
            Context = z_context:init_cowdata(OptReq, OptEnv, z_context:new(Site)),
            case m_site:environment(Context) of
                backup ->
                    #stop_request{ status = 503 };
                _Env ->
                    dispatch_site(DispReq, Context, ExtraBindings)
            end;
        {error, timeout} ->
            #stop_request{ status = 503 };
        {error, _} ->
            redirect_fallback(DispReq, OptReq, OptEnv, ExtraBindings)
    end.

redirect_fallback(DispReq, OptReq, OptEnv, ExtraBindings) ->
    case ets:lookup(?ETS_HOSTS, '*') of
        [] ->
            #stop_request{ status = 400 };
        [{_Host, _Site, _Redirect}] ->
            #stop_request{ status = 503 };
        [{_Host, FallbackSite, undefined}] ->
            ExtraBindings1 = [
                {http_status_code, 400}
                | proplists:delete(http_status_code, ExtraBindings)
            ],
            dispatch_site_if_running(DispReq, OptReq, OptEnv, FallbackSite, ExtraBindings1);
        [{_Host, FallbackSite, _Redirect}] ->
            #redirect{
                site = FallbackSite,
                location = undefined,
                is_permanent = true
            }
    end.

-spec dispatch_site(Dispatch, Context, ExtraBindings) -> dispatch() when
    Dispatch :: #dispatch{},
    Context :: z:context(),
    ExtraBindings :: list().
dispatch_site(#dispatch{tracer_pid = TracerPid, path = Path, host = Hostname} = DispReq, Context, ExtraBindings) ->
    try
        {Tokens, IsDir} = split_path(Path),
        {TokensRewritten, Bindings} = dispatch_rewrite(Hostname, Path, Tokens, IsDir, TracerPid, Context),
        Bindings1 = [
            {zotonic_dispatch_path, TokensRewritten},
            {zotonic_site, z_context:site(Context)}
            | Bindings
        ],
        Bindings2 = ExtraBindings ++ Bindings1,
        trace(TracerPid, TokensRewritten, try_match, [{bindings, Bindings2}]),
        case dispatch_match(TokensRewritten, Context) of
            {ok, {DispatchRule, MatchBindings}} ->
                Bindings3 = Bindings2++fix_match_bindings(MatchBindings, IsDir),
                trace_final(
                        TracerPid,
                        do_dispatch_rule(DispatchRule, Bindings3, TokensRewritten, IsDir, DispReq, Context));
            fail ->
                trace_final(
                        TracerPid,
                        do_dispatch_fail(Bindings2, TokensRewritten, IsDir, DispReq, Context))
        end
    catch
        throw:{stop_request, RespCode} ->
            #stop_request{ status = RespCode }
    end.

-spec dispatch_match(Tokens, Context) -> {ok, {DispatchRule, Bindings}} | fail when
    Tokens :: list( binary() ),
    Context :: z:context(),
    DispatchRule :: dispatch_rule(),
    Bindings :: proplists:proplist().
dispatch_match(Tokens, Context) ->
    Module = z_utils:name_for_site(dispatch, z_context:site(Context)),
    try
        dispatch_compiler:match(Module, Tokens, Context)
    catch
        error:undef ->
            fail
    end.


%% @doc Fix bindings: values should be binaries and the '*' should be a binary
%% @todo Allow a match for list, so that we don't need to split again in the controller
fix_match_bindings(Ms, IsDir) ->
    [ fix_match_binding(M, IsDir) || M <- Ms ].

fix_match_binding({'*', List}, IsDir) when is_list(List) ->
    List1 = [ cow_qs:urlencode(B) || B <- List ],
    Path = lists:join($/, List1),
    case IsDir of
        true -> {'*', iolist_to_binary([Path, $/])};
        false -> {'*', iolist_to_binary(Path)}
    end;
fix_match_binding(NV, _IsDir) ->
    NV.

split_path(<<"/", P/binary>>) ->
    split_path(P);
split_path(Path) when is_binary(Path) ->
    Parts = binary:split(Path, <<"/">>, [global]),
    Parts1 = remove_dotdot(Parts),
    case [ unescape(Part) || Part <- Parts1 ] of
        [] ->
            {[], false};
        Parts2 ->
            case lists:last(Parts2) of
                <<>> -> {lists:sublist(Parts2, length(Parts2)-1), true};
                _ -> {Parts2, false}
            end
    end.

remove_dotdot(Parts) ->
    case remove_dotdot(Parts, []) of
        none -> Parts;
        Parts1 -> remove_dotdot(Parts1)
    end.

remove_dotdot([], _Acc) ->
    none;
remove_dotdot([_,<<"..">>|Rest], Acc) ->
    lists:reverse(Acc, Rest);
remove_dotdot([A|Rest], Acc) ->
    remove_dotdot(Rest, [A|Acc]).

unescape(P) ->
    Decoded = case binary:match(P, <<"%">>) of
        nomatch -> P;
        _ -> cow_qs:urldecode(P)
    end,
    validate_path_segment(Decoded),
    Decoded.

%% Reject invalid UTF-8 and characters 0..31 before dispatch observers can query with them.
%% Keep valid paths unchanged instead of stripping bytes from malformed paths.
validate_path_segment(<<>>) ->
    ok;
validate_path_segment(<<C/utf8, Rest/binary>>) when C >= 32 ->
    validate_path_segment(Rest);
validate_path_segment(_) ->
    throw({stop_request, 400}).

-spec dispatch_rewrite(binary(), binary(), list(), boolean(), pid(), z:context()) -> tuple().
dispatch_rewrite(Hostname, Path, Tokens0, IsDir, TracerPid, Context) ->
    {Tokens, Bindings} = rewrite_zotonic_accept(Tokens0, [], Path, TracerPid),
    {Tokens1, Bindings1} = z_notifier:foldl(
                            #dispatch_rewrite{is_dir = IsDir, path = Path, host = Hostname},
                            {Tokens, Bindings},
                            Context),
    case Tokens1 of
        Tokens -> nop;
        _ -> trace(TracerPid, Path, dispatch_rewrite, [{path,Tokens1},{bindings,Bindings1}])
    end,
    rewrite_zotonic_accept(Tokens1, Bindings1, Path, TracerPid).

rewrite_zotonic_accept([ <<"http-accept">>, Mime | Tokens ], Bindings, Path, TracerPid) ->
    Bindings1 = [ {zotonic_http_accept, Mime} | Bindings ],
    trace(TracerPid, Path, dispatch_rewrite, [ {path, Tokens}, {bindings,Bindings} ]),
    {Tokens, Bindings1};
rewrite_zotonic_accept(Tokens, Bindings, _Path, _TracerPid) ->
    {Tokens, Bindings}.

%% @doc Callback for the dispatch compiler, try to bind a language
is_bind_language(Match, _Context) ->
    z_language:is_valid(Match).


%%====================================================================
%% gen_server callbacks
%%====================================================================

-spec init(term()) -> {ok, term()} | {ok, term(), timeout() | hibernate} | ignore | {stop, term()}.
%%                     {ok, State, Timeout} |
%%                     ignore               |
%%                     {stop, Reason}
%% @doc Initiates the server.
init(_Args) ->
    ets:new(?ETS_HOSTS, [named_table, set, {keypos, 1}, protected, {read_concurrency, true}]),
    ets:new(?ETS_RSC_TO_DISPATCH, [named_table, set, {keypos, 1}, protected, {read_concurrency, true}]),
    {ok, #state{}}.


%%                                      {reply, Reply, State, Timeout} |
%%                                      {noreply, State} |
%%                                      {noreply, State, Timeout} |
%%                                      {stop, Reason, Reply, State} |
%%                                      {stop, Reason, State}
%% @doc Trap unknown calls
handle_call(Message, _From, State) ->
    {stop, {unknown_call, Message}, State}.

-spec handle_cast(term(), term()) -> {noreply, term()} | {noreply, term(), timeout() | hibernate} | {stop, term(), term()}.
%%                                  {noreply, State, Timeout} |
%%                                  {stop, Reason, State}
%% @doc Load all dispatch rules, if anything changed then recompile the dispatcher(s)
handle_cast(update_dispatchinfo, State) ->
    do_update_hosts(),
    NewRules = collect_dispatchrules(),
    do_compile_modified(State#state.rules, NewRules),
    erlang:garbage_collect(),
    {noreply, State#state{ rules = NewRules }};

%% @doc Fetch all active hostnames
handle_cast(update_hosts, State) ->
    do_update_hosts(),
    erlang:garbage_collect(),
    {noreply, State};

%% @doc Trap unknown casts
handle_cast(Message, State) ->
    {stop, {unknown_cast, Message}, State}.


%% @doc Handling all non call/cast messages
handle_info(_Info, State) ->
    {noreply, State}.

-spec terminate(term(), term()) -> ok.
%% @doc This function is called by a gen_server when it is about to
%% terminate. It should be the opposite of Module:init/1 and do any necessary
%% cleaning up. When it returns, the gen_server terminates with Reason.
%% The return value is ignored.
terminate(_Reason, _State) ->
    ok.

-spec code_change(term(), term(), term()) -> {ok, term()}.
%% @doc Convert process state when code is changed
code_change(_OldVsn, State, _Extra) ->
    {ok, State}.


%%====================================================================
%% support functions
%%====================================================================

%% @doc Update the ets table with all host/site mappings
do_update_hosts() ->
    {ok, SitesHosts} = z_sites_manager:get_sites_hosts(),
    update_host_table(?ETS_HOSTS, SitesHosts).

update_host_table(Table, SitesHosts) ->
    {Hosts, Reserved} = maps:fold(
        fun
            (_Site, {Status, Hs, _}, {Live, Blocked}) when Status =:= stopped; Status =:= removing ->
                Names = [strip_port(H) || {H, _} <- Hs],
                Exact = [H || H <- Names, is_exact_host(H)],
                {Live, Exact ++ Blocked};
            (_Site, {_State, [], _IsRedirect}, Acc) ->
                Acc;
            (Site, {_State, [{PrimaryHost, _} | _] = Hs, IsRedirect}, {Live, Blocked}) ->
                PrimaryHost1 = strip_port(PrimaryHost),
                Hs1 = lists:map(
                    fun
                        ({H, Prio}) when H =:= PrimaryHost ->
                            {Prio, strip_port(H), Site, undefined};
                        ({H, Prio}) when IsRedirect ->
                            {Prio, strip_port(H), Site, PrimaryHost1};
                        ({H, Prio}) ->
                            {Prio, strip_port(H), Site, undefined}
                    end,
                    Hs),
                {Hs1 ++ Live, Blocked}
        end,
        {[], []},
        SitesHosts),
    % Live exact mappings take priority over reservations for the same name.
    Mappings = lists:foldr(
        fun({_Prio, Host, Site, Redirect}, Acc) ->
            H1 = map_generic(Host),
            Acc#{H1 => {H1, Site, Redirect}}
        end,
        maps:from_list([{H, {H, unavailable}} || H <- Reserved]),
        lists:sort(Hosts)),
    HostList = maps:values(Mappings),
    % Replace changed mappings before deleting obsolete ones. A delete
    % followed by an insert would briefly expose the wildcard during a stop.
    Old = ets:tab2list(Table),
    ets:insert(Table, HostList -- Old),
    lists:foreach(fun(Entry) -> ets:delete_object(Table, Entry) end, Old -- HostList),
    ok.

is_exact_host(<<"*">>) -> false;
is_exact_host(<<"*.", _/binary>>) -> false;
is_exact_host(Host) -> is_binary(Host) andalso Host =/= <<>>.

map_generic("*") -> '*';
map_generic(<<"*">>) -> '*';
map_generic(H) -> H.

strip_port('*') -> '*';
strip_port(H) ->
    {H1, _} = split_host(H),
    H1.

do_compile_modified(OldDs, NewDs) ->
    Ds = NewDs -- OldDs,
    lists:foreach(fun do_compile/1, Ds).

do_compile(Disp) ->
    do_load_dispatch(Disp),
    do_load_page_paths(Disp).

do_load_dispatch(#site_dispatch_list{ site = Site, dispatch_list = DL }) ->
    dispatch_compiler:compile_load(z_utils:name_for_site(dispatch, Site), map_z_language(DL)).

%% @doc Add the resource page_path dispatch rules into the lookup table. The lookup table is
%% used to find the dispatch rule for a specifically named resource after the #dispatch
%% notification returns a resource id.
do_load_page_paths(#site_dispatch_list{ site = Site, page_paths = PagePaths }) ->
    OldDisps = ets:match_object(?ETS_RSC_TO_DISPATCH, {{Site, '_'}, '_'}),
    OldKeys = [ K || {K, _Disp} <- OldDisps ],
    NewKeys = maps:fold(
        fun(RscName, Disp, Acc) ->
            ets:insert(?ETS_RSC_TO_DISPATCH, {{Site, RscName}, Disp}),
            [ RscName | Acc ]
        end,
        [],
        PagePaths),
    DelKeys = OldKeys -- NewKeys,
    lists:foreach(fun(K) -> ets:delete(?ETS_RSC_TO_DISPATCH, K) end, DelKeys).


map_z_language(DL) ->
    [ map_z_language_1(Disp) || Disp <- DL ].

map_z_language_1({Name, Path, Controller, Opts}) ->
    Path1 = [ map_z_language_2(P) || P <- Path ],
    {Name, Path1, Controller, Opts}.

map_z_language_2(z_language) -> {z_language, {?MODULE, is_bind_language}};
map_z_language_2(X) -> X.


-spec do_dispatch_rule(dispatch_rule(), bindings(), list( binary() ), boolean(), #dispatch{}, z:context()) -> #dispatch_controller{}.
do_dispatch_rule({DispatchName, _, Mod, Props}, Bindings, Tokens, _IsDir, DispReq, Context) ->
    Bindings1 = [ {zotonic_dispatch, DispatchName} | Bindings ],
    trace(DispReq#dispatch.tracer_pid,
          Tokens,
          match,
          [ {dispatch, DispatchName},
            {controller, Mod},
            {controller_options, Props},
            {bindings, Bindings1}
          ]),
    #dispatch_controller{
        dispatch_rule = DispatchName,
        controller = Mod,
        controller_options = Props,
        path_tokens = Tokens,
        bindings = Bindings1,
        context = maybe_set_language(Bindings1, Context)
    }.

-spec redirect_protocol(Site, Hostname, TracerPid, Tokens) -> redirect_protocol() when
    Site :: atom(),
    Hostname :: binary() | undefined,
    TracerPid :: pid() | undefined,
    Tokens :: list().
redirect_protocol(Site, Hostname, TracerPid, Tokens) ->
    NewHostname = add_port(https, Hostname, z_config:get(ssl_port)),
    trace(TracerPid, Tokens, forced_protocol_switch, [{protocol, https}, {host, NewHostname}]),
    #redirect_protocol{
        site = Site,
        protocol = https,
        host = NewHostname,
        is_permanent = true
    }.

-spec do_dispatch_fail(bindings(), list( binary() ), boolean(), #dispatch{}, z:context()) -> dispatch().
do_dispatch_fail(Bindings, Tokens, _IsDir, DispReq, Context0) ->
    TokenPath = tokens_to_path(Tokens),
    trace(DispReq#dispatch.tracer_pid, DispReq#dispatch.path, notify_dispatch, []),
    Context = maybe_set_language(Bindings, Context0),
    Redirect = z_notifier:first(DispReq#dispatch{path=TokenPath}, Context),
    handle_rewrite(Redirect, DispReq, DispReq#dispatch.host, Tokens, Bindings, Context).

tokens_to_path([]) ->
    <<"/">>;
tokens_to_path(Ts) ->
    iolist_to_binary([ [ $/, T ] || T <- Ts ]).


%% Handle possible request rewrite; used when no dispatch rule matched
-spec handle_rewrite(DispatchResult, DispReq, MatchedHost, NonMatchedPathTokens, Bindings, Context) -> Dispatch when
    DispatchResult :: {ok, m_rsc:resource_id()}
                    | {ok, #dispatch_match{}}
                    | {ok, #dispatch_redirect{}}
                    | undefined,
    DispReq :: #dispatch{},
    MatchedHost :: binary(),
    NonMatchedPathTokens :: list( binary() ),
    Bindings :: bindings(),
    Context :: z:context(),
    Dispatch :: dispatch().
handle_rewrite({ok, Id, ExtraBindings}, DispReq, MatchedHost, NonMatchedPathTokens, Bindings, Context) when is_integer(Id) ->
    Bindings1 = ExtraBindings ++ Bindings,
    handle_rewrite({ok, Id}, DispReq, MatchedHost, NonMatchedPathTokens, Bindings1, Context);
handle_rewrite({ok, Id}, DispReq, MatchedHost, NonMatchedPathTokens, Bindings, Context) when is_integer(Id) ->
    %% Retry with the resource's default page uri
    case rsc_dispatch(Id, Context) of
        {ok, DispRule} ->
            Bindings1 = [ {id, Id} | Bindings ],
            do_dispatch_rule(DispRule, Bindings1, NonMatchedPathTokens, false, DispReq, Context);
        none ->
            UrlContext = case proplists:get_value(z_language, Bindings) of
                undefined -> z_context:set_language('x-default', Context);
                Lang -> z_context:set_language(Lang, Context)
            end,
            case m_rsc:p_no_acl(Id, default_page_url, UrlContext) of
                undefined ->
                    trace(DispReq#dispatch.tracer_pid, undefined, rewrite_id, [{id,Id}]),
                    #dispatch_nomatch{
                        site = z_context:site(Context),
                        host = MatchedHost,
                        path_tokens = NonMatchedPathTokens,
                        bindings = Bindings,
                        context = Context
                    };
                DefaultPagePath ->
                    trace(DispReq#dispatch.tracer_pid, undefined, rewrite_id, [{id,Id},{path,DefaultPagePath}]),
                    {Tokens, IsDir} = split_path(DefaultPagePath),
                    {TokensRewritten, BindingsRewritten} = dispatch_rewrite(DispReq#dispatch.host, DefaultPagePath, Tokens, IsDir, DispReq#dispatch.tracer_pid, Context),
                    BindingsRewritten1 = [
                        {zotonic_dispatch_path, TokensRewritten},
                        {zotonic_site, z_context:site(Context)}
                        | BindingsRewritten
                    ],
                    trace(DispReq#dispatch.tracer_pid, TokensRewritten, try_match, [{bindings, BindingsRewritten1}]),
                    case dispatch_match(TokensRewritten, Context) of
                        {ok, {DispatchRule, MatchBindings}} ->
                            set_dispatch_path(
                                do_dispatch_rule(
                                            DispatchRule,
                                            BindingsRewritten1++fix_match_bindings(MatchBindings, IsDir),
                                            TokensRewritten, IsDir, DispReq,
                                            Context),
                                NonMatchedPathTokens);
                        fail ->
                            trace(DispReq#dispatch.tracer_pid, undefined, rewrite_nomatch, []),
                            #dispatch_nomatch{
                                site = z_context:site(Context),
                                host = MatchedHost,
                                path_tokens = NonMatchedPathTokens,
                                bindings = Bindings,
                                context = Context
                            }
                    end
            end
    end;
handle_rewrite({ok, #dispatch_match{
                            dispatch_name=SDispatchName,
                            mod=SMod,
                            mod_opts=SModOpts,
                            path_tokens=SPathTokens,
                            bindings=SBindings}},
                DispReq, MatchedSite, _NonMatchedPathTokens, Bindings, Context) ->
    trace(DispReq#dispatch.tracer_pid,
          SPathTokens,
          rewrite_match,
          [ {dispatch,SDispatchName},
            {controller,SMod},
            {controller_options,SModOpts},
            {bindings,SBindings}
          ]),
    Bindings1 = [{zotonic_dispatch, SDispatchName},{zotonic_site, MatchedSite}|SBindings] ++ Bindings,
    #dispatch_controller{
        dispatch_rule=SDispatchName,
        controller=SMod,
        controller_options=SModOpts,
        path_tokens=SPathTokens,
        bindings=Bindings1,
        context=maybe_set_language(Bindings1,Context)
    };
handle_rewrite({ok, #dispatch_redirect{location=Location, is_permanent=IsPermanent}},
               _DispReq, _MatchedHost, _NonMatchedPathTokens, _Bindings, Context) ->
    #redirect{
        site = z_context:site(Context),
        location = Location,
        is_permanent = IsPermanent
    };
handle_rewrite(undefined, DispReq, MatchedHost, NonMatchedPathTokens, Bindings, Context) ->
    trace(DispReq#dispatch.tracer_pid, undefined, rewrite_nomatch, []),
    #dispatch_nomatch{
        site = z_context:site(Context),
        host = MatchedHost,
        path_tokens = NonMatchedPathTokens,
        bindings = Bindings,
        context = Context
    }.

%% @doc Check if there is a special dispatch rule for this resource.
rsc_dispatch(Id, Context) ->
    Site = z_context:site(Context),
    case m_rsc:p_no_acl(Id, <<"name">>, Context) of
        undefined ->
            none;
        Name ->
            case ets:lookup(?ETS_RSC_TO_DISPATCH, {Site, Name}) of
                [] -> none;
                [{_, DispRule}] -> {ok, DispRule}
            end
    end.

set_dispatch_path(Match, []) ->
    Match;
set_dispatch_path(#dispatch_controller{bindings = Bindings} = DispatchController, DispatchPath) ->
    Bindings1 = [
        {zotonic_dispatch_path, DispatchPath},
        {zotonic_dispatch_path_rewrite, proplists:get_value(zotonic_dispatch_path, Bindings)}
        | proplists:delete(zotonic_dispatch_path, Bindings)
    ],
    DispatchController#dispatch_controller{bindings = Bindings1}.


maybe_set_language(Bindings, Context) ->
    case language_from_bindings(Bindings) of
        {ok, Lang} -> z_context:set_language(Lang, Context);
        {error, _} -> Context
    end.

language_from_bindings(Bindings) ->
    language_from_bindings_1(lists:keyfind(z_language, 1, Bindings)).

language_from_bindings_1({z_language, Language}) ->
    z_language:to_language_atom(Language);
language_from_bindings_1(false) ->
    {error, not_a_language}.

%% @doc Try to find a site which says it can handle the host.
%%      This enables to have special (short) urls for deep pages.
find_no_host_match(DispReq, OptReq, OptEnv) ->
    Sites = z_sites_manager:get_sites(),
    DispHost = #dispatch_host{
                    host=DispReq#dispatch.host,
                    path=DispReq#dispatch.path,
                    method=DispReq#dispatch.method,
                    protocol=DispReq#dispatch.protocol
                },
    case first_site_match(Sites, DispHost, OptReq, OptEnv) of
        no_host_match ->
            % See if there is a site handling wildcard domains
            case ets:lookup(?ETS_HOSTS, '*') of
                [] ->
                    #stop_request{ status = 400 };
                [{_, FallbackSite, undefined}] ->
                    {fallback, FallbackSite};
                [{_, FallbackSite, _Redirect}] ->
                    #redirect{
                        site = FallbackSite,
                        location = undefined,
                        is_permanent = true
                    }
            end;
        Redirect->
            Redirect
    end.

first_site_match(Sites, DispHost, OptReq, OptEnv) ->
    maps:fold(
        fun
            (Site, running, no_host_match) ->
                case try z_notifier:first(DispHost, z_context:init_cowdata(OptReq, OptEnv, z_context:new(Site)))
                catch
                    throw:CatchReason -> CatchReason;
                    exit:CatchReason -> {'EXIT', CatchReason};
                    error:CatchReason:CatchStack -> {'EXIT', {CatchReason, CatchStack}}
                end of
                    {ok, #dispatch_redirect{location=PathOrURI, is_permanent=IsPermanent}} ->
                        #redirect{
                            site = Site,
                            location = PathOrURI,
                            is_permanent = IsPermanent
                        };
                    undefined ->
                        no_host_match;
                    Unexpected ->
                        ?LOG_ERROR(#{
                            text => <<"Dispatch_host for site returned unexpected value">>,
                            site => Site,
                            return => Unexpected,
                            host => DispHost
                        }),
                        no_host_match
                end;
            (_Site, _Status, Found) ->
                Found
        end,
        no_host_match,
        Sites).

%% @doc Collect all dispatch rules for all running sites, normalize and filter them.
collect_dispatchrules() ->
    maps:fold(
        fun
            (Site, running, Acc) ->
                [ collect_dispatchrules(Site) | Acc ];
            (_Site, _Status, Acc) ->
                Acc
        end,
        [],
        z_sites_manager:get_sites()).

%% @doc Collect all dispatch rules for all sites, normalize and filter them.
collect_dispatchrules(Site) ->
    case fetch_dispatchinfo(Site) of
        {ok, DispatchInfo} ->
            filter_rules(map_dispatch_templates(DispatchInfo), Site);
        {error, _} ->
            #site_dispatch_list{
                site=Site,
                hostname= <<"localhost">>,
                smtphost= <<"localhost">>,
                hostalias=[],
                redirect=false,
                dispatch_list=[]
            }
    end.

%% @doc Fetch dispatch rules for a specific site.
fetch_dispatchinfo(SiteOrContext) ->
    Name = z_utils:name_for_site(z_dispatcher, SiteOrContext),
    case z_dispatcher:dispatchinfo(Name) of
        {ok, #{
            site := Site,
            hostname := Hostname,
            smtphost := SmtpHost,
            hostalias := Hostalias,
            redirect := Redirect,
            dispatch_list := DispatchList,
            page_paths := PagePaths
        }} ->
            {ok, #site_dispatch_list{
                site = Site,
                hostname = Hostname,
                smtphost = SmtpHost,
                hostalias = Hostalias,
                redirect = Redirect,
                dispatch_list = DispatchList,
                page_paths = PagePaths
            }};
        {error, _} = Error ->
            Error
    end.

map_dispatch_templates(#site_dispatch_list{
        dispatch_list = DispatchList,
        page_paths = PagePaths
    } = DispatchInfo) ->
    DispatchInfo#site_dispatch_list{
        dispatch_list = [ map_dispatch_template_rule(R) || R <- DispatchList ],
        page_paths = maps:map(fun(_K, R) -> map_dispatch_template_rule(R) end, PagePaths)
    }.

map_dispatch_template_rule({Name, Path, Controller, Opts}) ->
    {Name, Path, Controller, map_dispatch_template_opts(Opts)}.

map_dispatch_template_opts(Opts) ->
    lists:map(
        fun
            ({template, Template}) ->
                {template, map_dispatch_template_option(Template)};
            (Opt) ->
                Opt
        end,
        Opts).

map_dispatch_template_option({cat, Template}) ->
    {cat, maybe_encode_template(Template)};
map_dispatch_template_option(Template) when is_list(Template) ->
    maybe_encode_template(Template);
map_dispatch_template_option(Template) ->
    Template.

maybe_encode_template(Template) ->
    try
        unicode:characters_to_binary(Template)
    catch
        _:_ ->
            Template
    end.
% @doc Split the optional port number from the host name
split_host(undefined) -> {<<>>, 80};
split_host(none) -> {<<>>, 80};
split_host("") -> {<<>>, 80};
split_host(<<>>) -> {<<>>, 80};
split_host(Host) when is_list(Host) ->
    split_host(unicode:characters_to_binary(Host));
split_host(Host) when is_binary(Host) ->
    case binary:split(z_string:to_lower(Host), <<":">>) of
        [H,P] -> {H, z_convert:to_integer(P)};
        [H] -> {H, 80}
    end.


%% @doc Filter all rules, also used to set/reset protocol (https) options.
filter_rules(Rules, Site) ->
    z_notifier:foldl(#dispatch_rules{rules=Rules}, Rules, z_context:new(Site)).

-spec trace( pid() | undefined, Path, atom(), proplists:proplist() ) -> ok
    when Path :: binary() | [ binary() ] | undefined.
trace(undefined, _PathTokens, _What, _Args) ->
    ok;
trace(TracerPid, PathTokens, What, Args) ->
    Trace = #{
        path => PathTokens,
        step => What,
        args => Args
    },
    TracerPid ! Trace,
    ok.

-spec trace_final(TracerPid, Dispatch) -> Dispatch when
    TracerPid :: undefined | pid(),
    Dispatch :: dispatch().
trace_final(TracerPid, #dispatch_controller{
            controller = Controller,
            controller_options = ControllerOptions,
            bindings = Bindings
        } = Match) when is_pid(TracerPid) ->
    trace(
        TracerPid,
        undefined,
        dispatch,
        [
            {controller, Controller},
            {controller_options, ControllerOptions},
            {bindings, Bindings}
        ]),
    Match;
trace_final(_TracerPid, RedirectOrHandled) ->
    RedirectOrHandled.

% add_port(http, Hostname, 80) ->
%     Hostname;
add_port(https, Hostname, 443) ->
    Hostname;
add_port(_, Hostname, Port) ->
    PortBin = z_convert:to_binary(Port),
    <<Hostname/binary, $:, PortBin/binary>>.

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

stopped_exact_host_test() ->
    Table = ets:new(hosts, [set, private]),
    Host = <<"billing.example.org">>,
    Alias = <<"pay.example.org">>,
    Wild = <<"*.example.org">>,
    Sites = #{tenant => {running, [{<<"example.org">>, 1}, {Wild, 2}], false}},
    Billing = fun(Status) ->
        Sites#{billing => {Status, [{Host, 1}, {<<"PAY.example.org:443">>, 2}], true}}
    end,
    try
        update_host_table(Table, Billing(running)),
        ?assertEqual({ok, billing, Host}, match_site(Host, Table)),
        lists:foreach(fun(Status) ->
            update_host_table(Table, Billing(Status)),
            ?assertEqual(undefined, get_site_for_url(<<"https://billing.example.org/">>, Table)),
            ?assertEqual({ok, tenant, Wild}, match_site(<<"shop.example.org">>, Table)),
            lists:foreach(fun(H) ->
                ?assertEqual(undefined, match_site(H, Table)),
                lists:foreach(fun(Protocol) ->
                    Req = #dispatch{host = H, protocol = Protocol},
                    ?assertMatch(#stop_request{status = 503, is_static = true},
                        dispatch_host(lookup_host(Table, H), Req, undefined, undefined))
                end, [http, https])
            end, [Host, Alias])
        end, [stopped, removing]),
        % A live exact mapping still wins when two sites share an alias.
        update_host_table(Table, (Billing(stopped))#{other => {running, [{Alias, 1}], false}}),
        ?assertEqual({ok, other, Alias}, match_site(Alias, Table)),
        update_host_table(Table, Billing(running)),
        ?assertEqual({ok, billing, Alias}, match_site(Alias, Table)),
        update_host_table(Table, Sites),
        ?assertEqual({ok, tenant, Wild}, match_site(Host, Table))
    after
        ets:delete(Table)
    end.

wildcard_host_test() ->
    Table = ets:new(hosts, [set, private]),
    Exact = {<<"www.example.com">>, www, undefined},
    Alias = {<<"*.example.com">>, tenants, undefined},
    Redirect = {<<"*.shop.example.com">>, shop, <<"shop.example.com">>},
    Fallback = {'*', fallback, undefined},
    try
        ets:insert(Table, [Exact, Alias, Redirect, Fallback]),
        ?assertEqual({ok, www}, get_site_for_url(<<"https://WWW.example.com:8443/path">>, Table)),
        ?assertEqual(undefined, get_site_for_url(<<"https://tenant.example.com/">>, Table)),
        ?assertEqual(undefined, get_site_for_url(<<"//tenant.example.com/">>, Table)),
        ?assertEqual(undefined, get_site_for_url(<<"https://*.example.com/">>, Table)),
        ?assertEqual([Exact], lookup_host(Table, <<"www.example.com">>)),
        ?assertEqual([Alias], lookup_host(Table, strip_port(<<"Tenant-1.Example.com:8443">>))),
        ?assertEqual([Alias], lookup_host(Table, <<(binary:copy(<<"a">>, 63))/binary, ".example.com">>)),
        ?assertEqual([Redirect], lookup_host(Table, <<"a.shop.example.com">>)),
        ?assertEqual([Fallback], lookup_host(Table, '*')),
        lists:foreach(
            fun(Host) -> ?assertEqual([], lookup_host(Table, Host)) end,
            [ <<"example.com">>, <<"a.b.example.com">>, <<"a.example.org">>,
              <<"localhost">>, <<".example.com">>, <<"-a.example.com">>,
              <<"a-.example.com">>, <<"a/b.example.com">>, undefined,
              <<(binary:copy(<<"a">>, 64))/binary, ".example.com">> ])
    after
        ets:delete(Table)
    end.

invalid_path_test_() ->
    Controls = lists:seq(0, 31),
    RawPaths = [ <<"/foo", C, "bar">> || C <- Controls ],
    EncodedPaths = [
        iolist_to_binary(io_lib:format("/foo%~2.16.0Bbar", [C]))
        || C <- Controls
    ],
    Paths = RawPaths ++ EncodedPaths ++ [
        <<"/%FF">>,
        <<"/", 255>>,
        <<"/%C0%AF">>, % Overlong encoding
        <<"/%ED%A0%80">>, % Surrogate
        <<"/%F4%90%80%80">>, % Above the Unicode range
        <<"/%E2%82">> % Incomplete sequence
    ],
    % No context is needed: reject before rewriting, matching or querying.
    [ ?_assertEqual(
        #stop_request{status = 400},
        dispatch_site(#dispatch{path = Path}, undefined, []))
      || Path <- Paths ].

valid_path_test_() ->
    [ ?_assertEqual({[<<"caf", 16#e9/utf8>>], false}, split_path(<<"/caf%C3%A9">>)),
      ?_assertEqual({[<<16#1f600/utf8>>], false}, split_path(<<"/%F0%9F%98%80">>)),
      ?_assertEqual({[<<"caf", 16#e9/utf8>>], false}, split_path(<<"/caf", 16#e9/utf8>>)),
      ?_assertEqual({[<<"foo bar">>], true}, split_path(<<"/foo%20bar/">>)),
      ?_assertEqual({[<<"foo%00bar">>], false}, split_path(<<"/foo%2500bar">>)) ].

-endif.
