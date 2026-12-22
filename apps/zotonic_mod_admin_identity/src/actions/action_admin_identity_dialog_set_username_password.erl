%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2009-2026 Marc Worrell
%% @doc Open a dialog with some fields to add or change a username/password identity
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

-module(action_admin_identity_dialog_set_username_password).
-moduledoc(#{
    zotonic_keywords => ["reference", "frontend_developer", "wire_action", "identity_and_accounts", "edit"]
}).
-moduledoc("
Show a dialog for setting a username / password on the given [resource](/id/doc_glossary#term-resource) (which is
usually a person).

The required `id` argument accepts a resource id or name. `on_delete` can be
repeated to run actions after the account's username is removed. The built-in
administrator account cannot be changed with this action.

The dialog can change only the username by leaving the password empty, or set
both username and password. An administrator may optionally send the welcome
email. The separate “Send welcome email” button resends the saved account
details without saving the form or changing credentials. Administrators and the
user editing their own account are authorized to set credentials; username deletion has stricter safeguards.

```django
{% button text=\"Set login\" action={dialog_set_username_password id=id on_delete={reload}} %}
```
").
-author("Marc Worrell <marc@worrell.nl>").

%% interface functions
-export([
    render_action/4,
    event/2
]).

-include_lib("zotonic_core/include/zotonic.hrl").

render_action(TriggerId, TargetId, Args, Context) ->
    Id = m_rsc:rid(proplists:get_value(id, Args), Context),
    case Id of
        undefined ->
            ?LOG_WARNING(#{
                in => zotonic_mod_admin_identity,
                text => <<"Set username/password for unknown resource">>,
                result => error,
                reason => admin_user,
                id => Id
            }),
            {<<>>, Context};
        ?ACL_ADMIN_USER_ID ->
            ?LOG_ERROR(#{
                in => zotonic_mod_admin_identity,
                text => <<"Set username/password not allowed for the admin user">>,
                result => error,
                reason => admin_user
            }),
            {<<>>, Context};
        UserId ->
            OnDelete = proplists:get_all_values(on_delete, Args),
            Postback = {set_username_password, UserId, OnDelete},
        	{PostbackMsgJS, _PickledPostback} = z_render:make_postback(Postback, click, TriggerId, TargetId, ?MODULE, Context),
        	{PostbackMsgJS, Context}
    end.


%% @doc Fill the dialog with the new page form. The form will be posted back to this module.
-spec event(term(), z:context()) -> z:context().
event(#postback{message={set_username_password, Id, OnDelete}}, Context) ->
    case can_edit(Id, Context) of
        true ->
            Vars = [
                {delegate, atom_to_binary(?MODULE, 'utf8')},
                {id, Id},
                {username, m_identity:get_username(Id, Context)},
                {on_delete, OnDelete}
            ],
            z_render:dialog(?__("Set username / password", Context), "_action_dialog_set_username_password.tpl", Vars, Context);
        false ->
            z_render:growl_error(?__("You are not allowed to edit identities.", Context), Context)
    end;

event(#postback{message={delete_username, Args}}, Context) ->
    Id = m_rsc:rid(proplists:get_value(id, Args), Context),
    case {z_acl:is_read_only(Context), z_acl:is_allowed(use, mod_admin_identity, Context), z_acl:user(Context)} of
        {true, _, _} ->
            z_render:growl_error(?__("Only an administrator or the user him/herself can set a password.", Context), Context);
        {false, _, Id} ->
            z_render:growl_error(?__("Sorry, you cannot remove your own username.", Context), Context);
        {false, true, _} when Id =:= 1 ->
            z_render:growl_error(?__("The admin user cannot be removed.", Context), Context);
        {false, true, _} ->
            case m_identity:delete_username(Id, Context) of
                ok ->
                    Context1 = z_render:growl(?__("Deleted the user account.", Context), Context),
                    z_render:wire(proplists:get_all_values(on_delete, Args), Context1);
                {error, _} ->
                    z_render:growl_error(?__("You are not allowed to delete this user account.", Context), Context)
            end;
        {false, false, _} ->
            z_render:growl_error(?__("Only an administrator or the user him/herself can set a password.", Context), Context)
    end;

event(#postback{message={send_welcome, Args}}, Context) ->
    Id = proplists:get_value(id, Args),
    case m_admin_identity:send_welcome(Id, Context) of
        {ok, _} -> z_render:growl(?__("The welcome email has been queued.", Context), Context);
        {error, no_email} -> z_render:growl_error(?__("This user has no email address.", Context), Context);
        {error, no_username} -> z_render:growl_error(?__("This user has no username.", Context), Context);
        {error, eacces} -> z_render:growl_error(?__("You are not allowed to send a welcome email to this user.", Context), Context);
        {error, _} -> z_render:growl_error(?__("The welcome email could not be queued. Please try again later.", Context), Context)
    end;

event(#submit{message={set_username_password, [{id, Id}]}}, Context) when is_integer(Id) ->
    % Bind the target to the signed dialog postback, including on account pages.
    Username = z_context:get_q_validated(<<"new_username">>, Context),
    Password = z_context:get_q_validated(<<"new_password">>, Context),
    case can_edit(Id, Context) of
        true ->
            case Password of
                <<>> ->
                    % Only change the username
                    case m_identity:set_username(Id, Username, Context) of
                        ok ->
                            z_render:wire([
                                {dialog_close, []},
                                {growl, [{text, ?__("Changed the username.", Context)}]}
                                ], Context);
                        {error, eexist} ->
                            z_render:wire({growl, [{text, ?__("The username is already in use, please try another.", Context)},{type, "error"}]}, Context);
                        {error, _} ->
                            z_render:growl_error(?__("Could not change the username.", Context), Context)
                    end;
                _Password ->
                    case m_identity:set_username_pw(Id, Username, Password, Context) of
                        {error, _} ->
                            %% Assume duplicate key violation, user needs to pick another username.
                            z_render:growl_error(?__("The username is already in use, please try another.", Context), Context);
                        ok ->
                            case z_convert:to_bool(z_context:get_q(<<"send_welcome">>, Context)) of
                                true ->
                                    Vars = [{id, Id},
                                            {username, Username}],
                                    z_email:send_render(m_rsc:p(Id, email_raw, Context), "email_admin_new_user.tpl", Vars, Context);
                                false ->
                                    nop
                            end,
                            z_render:wire([
                                {dialog_close, []},
                                {growl, [{text, ?__("The new username/ password has been set.", Context)}]}
                                ], Context)
                    end
            end;
        false ->
            z_render:growl_error(?__("Only an administrator or the user him/herself can set a password.", Context), Context)
    end.

can_edit(Id, Context) ->
    is_integer(Id) andalso Id > 1
        andalso not z_acl:is_read_only(Context)
        andalso z_acl:rsc_editable(Id, Context)
        andalso (z_acl:is_allowed(use, mod_admin_identity, Context) orelse z_acl:user(Context) =:= Id).
