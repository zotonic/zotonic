%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2016-2025 Marc Worrell
%% @doc Middleware for cowmachine, extra Context based initializations.
%% This starts the https request processing after the site and dispatch rule
%% have been selected by the z_sites_dispatcher middleware.
%% @end

%% Copyright 2016-2025 Marc Worrell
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

-module(z_cowmachine_middleware).
-author("Marc Worrell <marc@worrell.nl").

-behaviour(cowboy_middleware).

-export([
    execute/2,
    set_accept_context/2
]).

-include_lib("../../include/zotonic.hrl").

%% @doc Call cowmachine to handle the request with the given controller. Prepare the
%%      metadata for logger and set the relevant Context arguments.
-spec execute(Req, Env) -> {ok, Req, Env} | {stop, Req}
    when Req::cowboy_req:req(), Env::cowboy_middleware:env().
execute(Req, #{cowmachine_context := C, cowmachine_controller := Controller} = Env) ->
    case {z_maintenance:state(C), cowboy_req:method(Req), Controller} of
        {normal, Method, _} when Method =:= <<"GET">>; Method =:= <<"HEAD">>; Method =:= <<"OPTIONS">> ->
            request(Req, Env);
        {normal, _, _} ->
            case z_maintenance:run(http, fun() -> request(Req, Env) end, C) of
                {error, maintenance} -> unavailable(Req);
                Response -> Response
            end;
        {_, _, controller_backup_transfer} -> request(Req, Env);
        {_, _, controller_mqtt_transport} -> request(Req, Env);
        {_, _, controller_authentication} -> request(Req, Env);
        {offline, <<"GET">>, controller_template} ->
            case cowboy_req:path(Req) of
                <<"/logon">> -> request(Req, Env);
                _ -> maintenance_page(Req, C)
            end;
        {offline, <<"GET">>, controller_logon_done} -> request(Req, Env);
        {offline, <<"GET">>, controller_lib} -> request(Req, Env);
        {offline, <<"GET">>, controller_admin} ->
            case cowboy_req:path(Req) of
                <<"/admin/maintenance">> -> request(Req, Env);
                _ -> maintenance_page(Req, C)
            end;
        {offline, <<"GET">>, _} -> maintenance_page(Req, C);
        {offline, _, _} -> unavailable(Req);
        {_, Method, _} when Method =:= <<"GET">>; Method =:= <<"HEAD">>; Method =:= <<"OPTIONS">> ->
            request(Req, Env);
        _ -> unavailable(Req)
    end.

%% Site templates may override the page. A restore can temporarily make
%% even the template index unavailable, so keep a static fallback.
maintenance_page(Req, Context) ->
    Body = try
        {ok, _} = z_module_indexer:find(template, <<"maintenance.tpl">>, Context),
        {Html, _} = z_template:render_to_iolist("maintenance.tpl", [], Context),
        iolist_to_binary(Html)
    catch _:_ -> <<>>
    end,
    case Body of
        <<>> -> unavailable(Req);
        _ ->
            {stop, cowboy_req:reply(503, #{
                <<"retry-after">> => <<"60">>,
                <<"cache-control">> => <<"no-store">>,
                <<"content-type">> => <<"text/html; charset=utf-8">>
            }, Body, Req)}
    end.

unavailable(Req) ->
    Headers = #{<<"retry-after">> => <<"60">>, <<"cache-control">> => <<"no-store">>,
                <<"content-type">> => <<"text/plain; charset=utf-8">>},
    {stop, cowboy_req:reply(503, Headers, <<"Site under maintenance. Please try again later.">>, Req)}.

request(Req, #{ cowmachine_controller := Controller, cowmachine_controller_options := ControllerOpts } = Env) ->
    Req1 = maybe_overrule_req_headers(Req),
    Context = maps:get(cowmachine_context, Env),
    exometer:update([zotonic, z_context:site(Context), http, requests], 1),
    Context1 = z_context:set([ {is_http_request, true} | ControllerOpts ], Context),
    Context2 = z_context:set_controller_module(Controller, Context1),
    Context3 = z_context:init_cowdata(Req1, Env, Context2),
    Context4 = z_context:set_csp_nonce(Context3),
    Context5 = z_context:set_security_headers(Context4),
    Options = #{
        on_request => fun(Ctx) ->
            erlang:erase(is_dbtrace),
            Ctx1 = case z_context:get_cookie(<<"cotonic-sid">>, Ctx) of
                undefined -> Ctx;
                Sid -> z_context:set_session_id(Sid, Ctx)
            end,
            z_context:logger_md(Ctx1),
            z_notifier:foldl(#middleware{ on = request }, Ctx1, Ctx1)
        end,
        on_welformed => fun(Ctx) ->
            Ctx1 = z_context:ensure_qs(Ctx),
            Ctx2 = case z_context:get_q(<<"zotonic_http_accept">>, Ctx1) of
                undefined -> Ctx1;
                HttpAccept -> set_accept_context(HttpAccept, Ctx1)
            end,
            Ctx3 = z_context:set(is_crawler,
                z_user_agent:is_crawler(cowmachine_req:get_req_header(<<"user-agent">>, Ctx2)), Ctx2),
            z_memo:enable(Ctx3),
            z_notifier:foldl(#middleware{ on = welformed }, Ctx3, Ctx3)
        end,
        on_handled => fun(Ctx) ->
            z_context:set_req_metrics(#{
                    user_id => z_acl:user(Ctx),
                    session_id => case z_context:session_id(Ctx) of {ok, SessionId} -> SessionId; _ -> undefined end,
                    language => z_context:language(Ctx),
                    timezone => z_context:tz(Ctx)
                }, Ctx),
            z_notifier:foldl(#middleware{ on = handled }, Ctx, Ctx)
        end
    },
    %% Guard observers may reject before controller callbacks/rendering. Initialize
    %% proxy/cookie metadata, but restore the original environment for Cowmachine.
    GuardContext = guard_context(Context5, Req1, Env),
    case z_context:get(request_guard_response, GuardContext) of
        {Status, Body} when is_integer(Status), Status >= 400, Status =< 599, is_binary(Body) ->
            %% Rejection observers are informational. Neither a changed context nor
            %% an observer exception may affect the admission decision or response.
            try z_notifier:foldl(#middleware{on = rejected}, GuardContext, GuardContext)
            catch _:_ -> ok end,
            {stop, cowboy_req:reply(Status, #{}, Body, z_context:get_reqdata(GuardContext))};
        _ -> cowmachine:request(cowmachine_req:set_env(Env, GuardContext), Options)
    end.

guard_context(Context, Req, Env) ->
    try
        Ctx = cowmachine_req:set_env(cowmachine_req:init_env(Req, Env), Context),
        z_notifier:foldl(#middleware{on = guard}, Ctx, Ctx)
    catch
        %% Let Cowmachine perform its normal malformed-request/error handling.
        throw:{stop_request, _} -> Context;
        throw:{stop_request, _, _} -> Context;
        throw:invalid_percent_encoding -> Context;
        throw:invalid_qs_name -> Context
    end.

maybe_overrule_req_headers(#{ bindings := Bindings } = Req) ->
    case maps:get(zotonic_http_accept, Bindings, undefined) of
        undefined -> Req;
        Mime -> set_accept(map_mime(Mime), Req)
    end.

set_accept_context(HttpAccept, Context) ->
    Req = z_context:get_reqdata(Context),
    Req1 = set_accept(map_mime(HttpAccept), Req),
    z_context:set_reqdata(Req1, Context).

set_accept(Value, #{ headers := Headers } = Req) ->
    Hs1 = Headers#{ <<"accept">> => Value },
    Req#{ headers => Hs1 }.


map_mime(<<"ubf">>)  -> <<"text/x-ubf">>;
map_mime(Mime) ->
    case binary:match(Mime, <<"/">>) of
        nomatch -> hd(mimetypes:ext_to_mimes(Mime));
        _ -> Mime
    end.
