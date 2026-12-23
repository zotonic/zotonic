%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2020-2026 Marc Worrell, Maas-Maarten Zeeman
%% @doc Serialize certificate requests and DNS tests and report issuance failures.
%% @end

%% Copyright 2020-2026 Marc Worrell, Maas-Maarten Zeeman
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

-module(z_letsencrypt_job).

-export([
    request/5,
    request_process/5,
    send_admin/3
    ]).

-include_lib("kernel/include/logger.hrl").


%% @doc Request a certificate for the primary hostname and selected aliases.
-spec request( pid(), binary(), list( binary() ), list(), z:context()) -> {ok, pid()} | {error, overload}.
request(ModulePid, Hostname, SANs, LetsOpts, Context) ->
    true = z_letsencrypt_utils:check_host(Hostname),
    true = lists:all(fun z_letsencrypt_utils:check_san/1, SANs),
    z_sidejob:start(?MODULE, request_process, [ ModulePid, Hostname, SANs, LetsOpts, Context ]).

request_process(ModulePid, Hostname, SANs, LetsOpts, Context) ->
    z_context:logger_md(Context),
    case global:trans(
        {?MODULE, self()},
        fun() ->
            case z_letsencrypt_dns_config:load_routes(Context) of
                {ok, Routes} ->
                    CertOpts = #{san => SANs, context => Context, dns_routes => Routes, async => false},
                    Result = issue(Hostname, CertOpts, LetsOpts),
                    gen_server:cast(ModulePid, {complete, Result, self()}),
                    case Result of
                        {ok, _} -> ok;
                        {error, _} = Error -> Error
                    end;
                {error, Reason} -> {error, {dns_config, Reason}}
            end
        end)
    of
        ok ->
            ok;
        {error, Reason} = Error ->
            ?LOG_ERROR(#{
                in => zotonic_mod_ssl_letsencrypt,
                text => <<"LetsEncrypt process error">>,
                result => error,
                reason => Reason,
                hostname => Hostname,
                sans => SANs
            }),
            send_admin(Reason, Hostname, Context),
            Error;
        aborted ->
            ?LOG_ERROR(#{
                in => zotonic_mod_ssl_letsencrypt,
                text => <<"LetsEncrypt process aborted">>,
                result => error,
                reason => aborted,
                hostname => Hostname,
                sans => SANs
            }),
            send_admin(aborted, Hostname, Context),
            {error, aborted}
    end.

%% Let the DNS cleanup handlers run even if the linked state machine exits
%% while activating or checking challenges. Keep ACME key data out of errors.
issue(Hostname, CertOpts, LetsOpts) ->
    process_flag(trap_exit, true),
    case z_letsencrypt:start(LetsOpts) of
        {ok, Pid} ->
            try z_letsencrypt:make_cert(Hostname, CertOpts)
            catch _:_ -> {error, acme_failed}
            after
                try gen_statem:stop(Pid)
                catch exit:_ -> ok end
            end;
        {error, _} -> {error, acme_start_failed}
    end.

send_admin(Reason, Hostname, Context) ->
    Subject = <<"LetsEncrypt error on ", Hostname/binary>>,
    Message = unicode:characters_to_binary([
        <<"There was an error requesting a certificate for ", Hostname/binary, ". Reason:\n\n">>,
        io_lib:format("~tp", [ Reason ])
    ]),
    z_email:send_admin(Subject, Message, Context).
