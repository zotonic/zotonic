%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2009-2022 Marc Worrell
%% @doc Allow editing and inserting config keys with string values.
%% @end

%% Copyright 2009-2022 Marc Worrell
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

-module(mod_admin_config).
-moduledoc(#{
    zotonic_keywords => ["reference", "site_administrator", "module", "configuration", "configure"]
}).
-moduledoc("
Add support for editing the site’s configuration values, as accessed through `model#config`.

The page in the admin is a list of every configuration module, key and textual value. Entries can be added, removed, and
edited, if the user has the permission to do so.

When a value is longer than 65 characters, it will be truncated in the admin config list view. To view the whole value,
click the row.



SSL certificates configuration
------------------------------

Via the menu System > Configuration > SSL Certificates all available certificates can be viewed.

The SSL modules add a panel here using a template `_admin_config_ssl_panel.[module_name].tpl`. Only the SSL modules
providing a certificate are listed.

Here the module `mod_ssl_letsencrypt` lets you request a free certificate from the LetsEncrypt service.



Privacy configuration
---------------------

Configuration > Privacy groups optional module panels via
`_admin_config_privacy_panel.tpl`. Each module owns its settings, validation and
ACL checks. `mod_media_exif` contributes upload metadata retention/stripping;
analytics, cookie consent and user-group ACL modules link to their existing controls.

Email configuration
-------------------

The System > Configuration > Email configuration page groups the settings used for outgoing e-mail. It also provides a form for sending
a test message, which is useful for checking the effective SMTP configuration.

Other e-mail modules can add their own settings panel by providing an `_admin_config_email_panel.tpl` template. The page
uses an `all include`, so every matching module template is rendered. Configuration values shown by those panels are
available through `model#config`.


Accepted Events
---------------

This module handles the following notifier callbacks:

- `observe_admin_menu`: Add site-configuration menu entries for editable config sections.

Delegate callbacks:

- `event/2` with `submit` messages: `config_save`, `test_email`.
- `event/2` with the `regenerate_self_signed` postback: Replace Zotonic’s fallback certificate for the site hostname.

").
-author("Marc Worrell <marc@worrell.nl>").

-mod_title("Admin config support").
-mod_description("Allow admins to edit the system configuration.").
-mod_prio(800).
-mod_depends([admin]).
-mod_provides([]).


%% interface functions
-export([
    observe_admin_menu/3,
    event/2,
    collect_configs/1
]).

-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_mod_admin/include/admin_menu.hrl").


observe_admin_menu(#admin_menu{}, Acc, Context) ->
    [
        #menu_item{ id=admin_config_group,
                    parent=admin_system,
                    sort=200,
                    label=?__("Configuration", Context)},
        #menu_item{ id=admin_config_email,
                    sort = 30,
                    parent=admin_config_group,
                    label=?__("Email configuration", Context),
                    url={admin_config_email},
                    visiblecheck={acl, use, mod_admin_config}},
        #menu_item{ id=admin_config_privacy,
                    sort = 35,
                    parent=admin_config_group,
                    label=?__("Privacy", Context),
                    url={admin_config_privacy},
                    visiblecheck={acl, use, mod_admin_config}},
        #menu_item{ id=admin_config_ssl,
                    sort = 40,
                    parent=admin_config_group,
                    label=?__("SSL Certificates", Context),
                    url={admin_config_ssl},
                    visiblecheck={acl, use, mod_admin_config}},
        #menu_item{ id=admin_config,
                    sort = 10,
                    parent=admin_config_group,
                    label=?__("Config", Context),
                    url={admin_config},
                    visiblecheck={acl, use, mod_admin_config}}

     |Acc].


event(#submit{ message = {config_save, Args} }, Context) ->
    case z_acl:is_admin_editable(Context) of
        true ->
            Module = z_convert:to_atom( proplists:get_value(module, Args, undefined) ),
            Qs = z_context:get_q_all_noz(Context),
            lists:foreach(
                fun({Key, Value}) ->
                    {M, K} = split_key(Module, Key),
                    m_config:set_value(M, K, Value, Context)
                end,
                Qs),
            Context1 = z_render:growl("Saved the configuration.", Context),
            z_render:wire(proplists:get_all_values(on_success, Args), Context1);
        false ->
            z_render:growl_error("Only administrators can update configurations.", Context)
    end;
event(#submit{ message = {test_email, []} }, Context) ->
    Email = z_string:trim( z_context:get_q(<<"email">>, Context) ),
    case z_context:get_q(<<"send">>, Context) of
        <<>> ->
            {ok, MsgNr} = z_email:send(#email{
                    to = Email,
                    html_tpl = "email_test.tpl",
                    vars = []
                }, Context),
            Context1 = z_render:update(
                "email_test_result",
                #render{
                    template = "_admin_config_email_test_result.tpl",
                    vars = [
                        {email, Email},
                        {msg_nr, MsgNr}
                    ]
                },
                Context),
            z_render:growl([
                ?__("Sent email to", Context), " ", z_html:escape(Email)
                ], Context1);
        undefined ->
            z_render:dialog(
                ?__("View email status", Context),
                "_dialog_email_status.tpl",
                [ {email, Email} ],
                Context)
    end;
event(#postback{ message = {regenerate_self_signed, []} }, Context) ->
    case z_acl:is_admin(Context) of
        true ->
            Hostname = z_context:hostname(Context),
            case z_ssl_certs:regenerate_self_signed(Hostname) of
                {ok, _} ->
                    Context1 = z_render:growl(
                        ?__("Generated a new self-signed certificate.", Context),
                        Context),
                    z_render:wire({reload, []}, Context1);
                {error, Reason} ->
                    ?LOG_ERROR(#{
                        text => <<"Could not regenerate self-signed certificate">>,
                        in => zotonic_mod_admin_config,
                        result => error,
                        reason => Reason,
                        hostname => Hostname
                    }),
                    z_render:growl_error(
                        ?__("Could not generate a new self-signed certificate.", Context),
                        Context)
            end;
        false ->
            z_render:growl_error(
                ?__("Only administrators can regenerate the self-signed certificate.", Context),
                Context)
    end.

split_key(Module, Key) ->
    case binary:split(Key, <<".">>) of
        [ M, K ] ->
            {M, K};
        [ K ] ->
            {Module, K}
    end.


collect_configs(Context) ->
    Modules = lists:sort(z_module_manager:active(Context)),
    Modules1 = case lists:member(mod_base, Modules) of
        true -> [ mod_base | Modules -- [ mod_base ] ];
        false -> Modules
    end,
    Cfgs = lists:map(
        fun(Module) ->
            z_module_manager:mod_config(Module)
        end,
        Modules1),
    lists:flatten(Cfgs).
