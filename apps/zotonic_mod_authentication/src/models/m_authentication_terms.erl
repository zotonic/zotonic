%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Renewed agreement to published terms and privacy policies
%% @end

%% Copyright 2026 Marc Worrell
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

-module(m_authentication_terms).
-behaviour(zotonic_model).
-moduledoc(#{zotonic_keywords => ["reference", "model", "authentication", "privacy_and_consent"]}).
-moduledoc("""
Opt-in renewed agreement, enabled by `mod_authentication.tos_update_agree`.
The published, visible `signup_tos` and `signup_privacy` resources are identified
by their ids and publication_start dates. Change the publication date to request
renewed agreement; ordinary edits do not change the agreement revision.

Model API:

* GET `status`: current user's `required`, `user_id`, `revision`, `token` and
  `documents`. Anonymous and disabled checks return `required: false`.
* GET `prompt`: status plus translated dialog HTML when agreement is needed.
* GET `signup_token`: public signed snapshot for the standard signup form.
* POST `accept`: authenticated only; payload `token` and `agree: true`.
  The token is bound to the current user and the currently published revisions.
  Stale tokens return `terms_changed`; malformed tokens return `invalid_token`.

Acceptance is stored in a `terms_agreement` identity with the revision snapshot
and server timestamp, separate from user-editable resource properties. There is
no user-id argument on the write API. Signup helpers are server-only and accept
only snapshots with the separate signup purpose.

This is a website agreement prompt, not an API access restriction. Sites needing
an access gate can use `is_agreed/1` at their own authorization boundaries.
No automatic acceptance is inferred from account creation dates.
""").

-export([m_get/3, m_post/3, status/1, is_agreed/1, signup_token/1,
    validate_signup/2, accept_signup/2, accept/2]).
-include_lib("zotonic_core/include/zotonic.hrl").

-spec m_get(list(), zotonic_model:opt_msg(), z:context()) -> zotonic_model:return().
m_get([<<"status">> | Rest], _Msg, Context) ->
    {ok, {status(Context), Rest}};
m_get([<<"prompt">> | Rest], _Msg, Context) ->
    Status = status(Context),
    Result = case Status of
        #{required := true} ->
            {Html, _} = z_template:render_to_iolist("_dialog_authentication_terms.tpl", [{terms, Status}], Context),
            Status#{html => iolist_to_binary(Html), title => ?__("Updated terms", Context)};
        _ -> Status
    end,
    {ok, {Result, Rest}};
m_get([<<"signup_token">> | Rest], _Msg, Context) ->
    {ok, {signup_token(Context), Rest}};
m_get(_, _, _) ->
    {error, unknown_path}.

-spec m_post(list(binary()), zotonic_model:opt_msg(), z:context()) -> zotonic_model:post_return().
m_post([<<"accept">>], #{payload := #{<<"agree">> := true, <<"token">> := Token}}, Context) ->
    accept(Token, Context);
m_post([<<"accept">>], _, _) ->
    {error, agreement_required};
m_post(_, _, _) ->
    {error, unknown_path}.

-spec status(z:context()) -> map().
status(Context) ->
    UserId = z_acl:user(Context),
    case is_integer(UserId) andalso enabled(Context) of
        false -> #{required => false, user_id => UserId};
        true ->
            Revisions = revisions(Context),
            Required = Revisions =/= [] andalso not has_agreement(UserId, Revisions, Context),
            #{required => Required, user_id => UserId,
                revision => revision_key(Revisions),
                documents => [Id || {Id, _} <- Revisions],
                token => z_crypto:pickle({terms_agreement, UserId, Revisions}, Context)}
    end.

-spec is_agreed(z:context()) -> boolean().
is_agreed(Context) ->
    not maps:get(required, status(Context)).

-spec signup_token(z:context()) -> binary().
signup_token(Context) ->
    case enabled(Context) of
        true -> z_crypto:pickle({terms_signup, revisions(Context)}, Context);
        false -> <<>>
    end.

-spec validate_signup(term(), z:context()) -> ok | {error, term()}.
validate_signup(Token, Context) ->
    case enabled(Context) of
        false -> ok;
        true ->
            case decode(Token, Context) of
                {terms_signup, Revisions} -> check_current(Revisions, Context);
                _ -> {error, invalid_token}
            end
    end.

%% Called only after the standard signup form's checkbox and token were checked,
%% with the newly authenticated user's context. Never exposed as a model write.
-spec accept_signup(term(), z:context()) -> ok | {error, term()}.
accept_signup(Token, Context) ->
    case {enabled(Context), z_acl:user(Context)} of
        {false, _} -> ok;
        {true, UserId} when is_integer(UserId) ->
            case decode(Token, Context) of
                {terms_signup, Revisions} -> store_current(UserId, Revisions, Context);
                _ -> {error, invalid_token}
            end;
        _ -> {error, eacces}
    end.

-spec accept(term(), z:context()) -> ok | {error, term()}.
accept(Token, Context) ->
    case z_acl:user(Context) of
        UserId when is_integer(UserId) ->
            case {enabled(Context), decode(Token, Context)} of
                {true, {terms_agreement, UserId, Revisions}} ->
                    store_current(UserId, Revisions, Context);
                {false, _} -> {error, disabled};
                _ -> {error, invalid_token}
            end;
        _ -> {error, eacces}
    end.

store_current(_UserId, _Revisions, #context{acl_is_read_only=true}) ->
    {error, eacces};
store_current(UserId, Revisions, Context) ->
    case check_current(Revisions, Context) of
        ok ->
            %% The user is authenticated above; only their own acceptance is written.
            Props = [{propb, {term, #{revisions => Revisions, agreed_at => calendar:universal_time()}}}],
            case m_identity:insert(UserId, terms_agreement, revision_key(Revisions), Props, Context) of
                {ok, _} -> ok;
                {error, _} = Error -> Error
            end;
        {error, _} = Error -> Error
    end.

check_current(Revisions, Context) ->
    case revisions(Context) of
        Revisions -> ok;
        _ -> {error, terms_changed}
    end.

has_agreement(UserId, Revisions, Context) ->
    %% Removing/unpublishing a policy must not invalidate acceptance of the
    %% remaining unchanged policies. Every currently required revision must
    %% occur in a recorded snapshot; new or republished revisions still prompt.
    Identities = m_identity:get_rsc_by_type(UserId, terms_agreement, Context),
    Accepted = lists:flatmap(fun(Identity) ->
        case proplists:get_value(propb, Identity) of
            #{revisions := Rs} when is_list(Rs) -> Rs;
            _ -> []
        end
    end, Identities),
    lists:all(fun(Revision) -> lists:member(Revision, Accepted) end, Revisions).

enabled(Context) ->
    m_config:get_boolean(mod_authentication, tos_update_agree, Context).

revisions(Context) ->
    lists:filtermap(fun(Name) ->
        case m_rsc:rid(Name, Context) of
            undefined -> false;
            Id ->
                case m_rsc:is_published_date(Id, Context) andalso m_rsc:is_visible(Id, Context) of
                    true ->
                        case m_rsc:p(Id, publication_start, Context) of
                            {{_, _, _}, {_, _, _}} = Date -> {true, {Id, Date}};
                            _ -> false
                        end;
                    false -> false
                end
        end
    end, [signup_tos, signup_privacy]).

revision_key(Revisions) ->
    binary:encode_hex(crypto:hash(sha256, term_to_binary(Revisions)), lowercase).

decode(Token, Context) when is_binary(Token), byte_size(Token) =< 8192 ->
    try z_crypto:depickle(Token, Context) catch _:_ -> invalid end;
decode(_, _) -> invalid.
