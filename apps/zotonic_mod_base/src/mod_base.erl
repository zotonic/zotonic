%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2009-2026 Marc Worrell
%% @doc The base module, implementing basic Zotonic scomps, actions, models and validators.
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

-module(mod_base).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "frontend_developer", "module", "user_interface_and_interaction",
        "dispatch_rule", "wire_action", "scomp"
    ]
}).
-moduledoc("
mod_base is the base module, which acts as a container module holding most of Zotonic basic [dispatch
rules](/id/dispatch), [Actions](/id/template_action#actions) and [Module tags](/id/template_tag#scomps).

Note that the amount of templates has been kept to a minimum in this module, so that sites are free to implement
whatever templates they want.
Core base module providing fundamental dispatch rules, actions, and template components used across sites.

Theme initialization
--------------------

The selected UI theme depends on the site.ui_theme configuration. If the config is set
to 'user' then the user can select a theme, and if they did not select one then the
theme defaults to 'auto'.  Any other ui_theme ('auto', 'dark', or 'light') fixes that
theme and disables the theme selector in the admin interface.

The common HTML head includes `_html_head_theme_init.tpl`. This template runs a
small inline script before the main CSS is applied, so pages start with the right
theme and avoid a light/dark flash during rendering.

The template is included from both `_html_head.tpl` and `_html_head_admin.tpl`,
so it is applied to normal site pages and admin pages that use the standard
Zotonic head templates.

The script sets two attributes on `document.documentElement`:

- `data-zotonic-theme`: the selected theme preference, one of `light`, `dark` or `auto`.
- `data-bs-theme`: the resolved Bootstrap theme, either `light` or `dark`. When the
  selected preference is `auto`, this follows `prefers-color-scheme: dark`.

The selected preference is stored in `localStorage` under the key
`zotonic-theme`. The stored value is JSON encoded, for example `\"dark\"`, so it
can also be read and written through Cotonic `model/localStorage`. If the value is
missing, invalid JSON, or not a supported theme, templates and client-side code
fall back to `auto`.

External links in rich text
---------------------------

The shared link policy distinguishes editors who can approve URLs from users
without that permission. Approval requires permission to edit the resource and
its `link_follow_url_list` property; the property permission defaults to
`use.mod_admin` and can be overridden with `acl_is_allowed_prop`.

| Setting | Default | Behavior |
| --- | --- | --- |
| `site.link_nofollow` | `true` | Default for new external URLs inserted by editors with approval rights. `true` leaves **Allow search engines to follow this URL** unchecked; `false` checks it. These editors can override the default per URL. |
| `site.link_noreferrer` | `true` | Add `noreferrer` to external rich-text links for all users, independently of approval. Configure this on the Privacy page. Disabling it leaves the page's referrer policy in control; opener protection remains enabled. |

Users without approval rights see link status but no approval checkbox. Their
new, unapproved external URLs always receive `nofollow`, even when
`site.link_nofollow=false`. Previously approved URLs remain approved when such
users edit the resource. Merely opening an editor or saving a resource does not
approve its existing URLs.

The empty-URL link dialog initially shows the approval checkbox checked for
eligible editors. This is not an approval: entering an external URL recalculates
the checkbox using the setting and existing approvals. An existing external
link reflects its stored approval, not the default for new links.

Approvals apply to every occurrence of the exact URL throughout the resource,
including translations and blocks, and are saved with the resource. Configuration
changes affect subsequent sanitization; use `m_link_policy:resanitize/2` to apply
current policy explicitly to historical content.

CAFS configuration
------------------

The base module lists the core content-addressable file storage settings in the
admin configuration catalog. These are per-site `m_config` settings in the `site`
namespace; they do not require `mod_filestore` or a separate CAFS module.

| Key | Default | Description |
| --- | --- | --- |
| `site.cafs_preview_retention_days` | `90` | Grace period for obsolete previews, in days. Valid values are 1 through 3650; invalid values use 90. Cleanup is lazy, and other valid usages preserve shared output. Requests do not extend the grace period. |
| `site.cafs_renderer_version` | `1` | Additional image renderer version. Change after rendering changes not already captured in the generation key, then call `z_file_sup:refresh/0` to invalidate running file entries. New previews are generated on demand. |

See `model#m_cafs` for source recovery retention, shared preview collection, and
remote storage behavior.


Accepted Events
---------------

This module handles the following notifier callbacks:

- `observe_content_types_dispatch`: Add an extra content-type to the 'id' controller using `controller_api:content_types_provided`.
- `observe_dispatch`: Check if there is a controller or template matching the path using `z_url:url_path_encode`.
- `observe_edge_delete`: If an edge is deleted, then force a repivot of the subject using `z_pivot_rsc:insert_queue`.
- `observe_edge_insert`: If an edge is inserted, then force a repivot of the subject using `z_pivot_rsc:insert_queue`.
- `observe_hierarchy_updated`: Renumber category ranges after hierarchy edits so tree lookups remain consistent.
- `observe_media_stillimage`: Return the filename of a still image to be used for image tags using `z_media_preview:can_generate_preview`.
").
-author("Marc Worrell <marc@worrell.nl>").

-mod_title("Zotonic Base").
-mod_description("Base supplies all basic scomps, actions and validators.").
-mod_prio(9999).
-mod_depends([]).
-mod_provides([base]).
-mod_schema(3).
-mod_config([
        #{module => site, key => link_nofollow, type => boolean, default => true,
          description => "Default for new external URLs inserted by editors with URL-approval rights (normally use.mod_admin): "
                         "true leaves Allow search engines to follow this URL unchecked; false checks it. "
                         "These editors can override the default. Users without approval rights cannot change approvals; "
                         "their unapproved URLs always receive nofollow. Existing URL approvals are preserved."},
        #{module => site, key => link_noreferrer, type => boolean, default => true,
          description => "Add noreferrer to external rich-text links. Disable to use the page referrer policy. Applies on save or re-sanitization."},
        #{
            module => site,
            key => cafs_preview_retention_days,
            type => integer,
            default => 90,
            description => "Grace period in days for obsolete CAFS previews after source removal, mediaclass changes, or image-edit changes. "
                           "Accepts 1 to 3650; invalid values use 90. Collection is lazy and preserves shared output still in use. "
                           "Requests do not extend the obsolete preview's grace period."
        },
        #{
            module => site,
            key => cafs_renderer_version,
            type => string,
            default => "1",
            description => "Additional version included in CAFS image-preview generation keys. "
                           "Change after rendering changes not represented by the operations or renderer identity. "
                           "Call z_file_sup:refresh/0 afterwards to invalidate running file entries; previews regenerate on demand."
        },
        #{
            module => site,
            key => title,
            type => string,
            default => "",
            description => "The title of the site, used in the HTML <title> tag and in the header."
        },
        #{
            module => site,
            key => subtitle,
            type => string,
            default => "",
            description => "The sub-title of the site, can used in the HTML <title> tag and in the header."
        },
        #{
            module => site,
            key => ui_theme,
            type => string,
            default => <<"light">>,
            description => "Set to 'auto', 'light' or 'dark' to fix the UI theme. Set to 'user' to let the user select their theme."
        },
        #{
            module => site,
            key => chart_palette,
            type => string,
            default => "",
            description => "Optional comma or whitespace separated hexadecimal RGB colors used as the default chart palette."
        },
        #{
            module => site,
            key => pagelen,
            type => integer,
            default => 20,
            description => "The default page length of paginated searches. Default is 20 items per page."
        },
        #{
            module => site,
            key => session_expire_inactive,
            type => integer,
            default => 14_400,
            description => "The time in seconds after which an inactive session expires. Default is 14400 seconds (4 hours)."
        },
        #{
            module => site,
            key => autologon_expire,
            type => integer,
            default => 15_552_000,
            description => "The time in seconds after which an autologon cookie expires. Default is 15552000 seconds (180 days)."
        },
        #{
            module => site,
            key => password_force_different,
            type => boolean,
            default => false,
            description => "If true, a user must choose a different password when changing their password."
        },
        #{
            module => site,
            key => state_cookie_secret,
            type => string,
            default => "",
            description => "The secret used to encrypt the state cookie with application state data remembered between page reloads. "
                           "It is automatically set, and must be a random string that is kept secret."
        },
        #{
            module => site,
            key => security_expires,
            type => string,
            default => "+1 month",
            description => "The relative time after which the .well-known/security.txt expires. Default is '+1 month'."
        },
        #{
            module => site,
            key => security_email,
            type => string,
            default => "",
            description => "The contact email address for security issues, used in the .well-known/security.txt file. "
                           "Defaults to the Zotonic config security_email, and if not set to the public mail_email address of the admin (id 1) user."
        },
        #{
            module => site,
            key => security_url,
            type => string,
            default => "",
            description => "The URL to the security contact, used in the .well-known/security.txt file. "
                           "Defaults to the URL of the page_security_contact page, and if not set to the Zotonic config security_url."
        },
        #{
            module => site,
            key => security_policy_url,
            type => string,
            default => "",
            description => "The URL to the security policy, used in the .well-known/security.txt file."
                           "Defaults to the URL of the page_security_policy page, and if not set to the Zotonic config security_policy_url."
        },
        #{
            module => site,
            key => security_hiring_url,
            type => string,
            default => "",
            description => "The URL to the security hiring, used in the .well-known/security.txt file."
                           "Defaults to the URL of the page_security_hiring page, and if not set to the Zotonic config security_hiring_url."
        },
        #{
            module => site,
            key => smtphost,
            type => string,
            default => "",
            description => "The domain used for the 'from' when sending email and the SMTP hostname used for receiving email. "
                           "Defaults to the site's configured hostname."
        },
        #{
            module => site,
            key => bounce_email_override,
            type => string,
            default => "",
            description => "If set, this email address is used as the envelop address on emails and will receive bounced emails. "
                           "Defaults to the Zotonic config smtp_bounce_email_override, and if not set to the noreply with the smtphost as the domain."
        },
        #{
            module => site,
            key => email_from,
            type => string,
            default => "",
            description => "The email address used as the 'from' address when sending emails. "
                           "Defaults to noreply with the smtphost as the domain."
        },
        #{
            module => site,
            key => email_override,
            type => string,
            default => "",
            description => "If set, all outgoing email will be sent to this address. Useful on development systems to catch all email. "
                           "The Zotonic config email_override always takes precedence over this setting."
        },
        #{
            module => site,
            key => email_override_exceptions,
            type => string,
            default => "",
            description => "Comma or space separated list of email addresses and @domains that are not overridden by the email_override. "
                           "Useful to allow some emails to be sent to their original destination, while others are caught by the email_override."
        },
        #{
            module => site,
            key => client_smtphost,
            type => string,
            default => "",
            description => "The domain hostname as identification when sending email to other SMTP servers. "
                           "Defaults to the site's configured hostname."
        },
        #{
            module => site,
            key => smtp_relay,
            type => boolean,
            default => false,
            description => "If true, the site will relay email through the SMTP server configured in smtp_relay_host. "
                           "If false, the site will send email directly to the recipient's mail server."
        },
        #{
            module => site,
            key => smtp_relay_host,
            type => string,
            default => "",
            description => "If smtp_relay is set, the hostname of the SMTP server to relay email through. "
                           "Defaults to localhost."
        },
        #{
            module => site,
            key => smtp_relay_port,
            type => integer,
            default => 25,
            description => "If smtp_relay is set, the port of the SMTP server to relay email through. "
                           "Defaults to 25 or 587, depending on smtp_relay_ssl."
        },
        #{
            module => site,
            key => smtp_relay_ssl,
            type => boolean,
            default => false,
            description => "If smtp_relay is set, always use SSL/TLS when connecting to the relaying SMTP server. "
                           "Defaults to false, which means STARTTLS is only used if supported by the relaying server."
        },
        #{
            module => site,
            key => smtp_relay_username,
            type => string,
            default => "",
            description => "If smtp_relay is set, the username to authenticate with the relaying SMTP server. "
                           "Defaults to an empty string, which means no authentication is used."
        },
        #{
            module => site,
            key => smtp_relay_password,
            type => string,
            default => "",
            description => "If smtp_relay is set, the password to authenticate with the relaying SMTP server. "
        },
        #{
            module => site,
            key => hsts,
            type => boolean,
            default => false,
            description => "If true, the site will send the Strict-Transport-Security header to enforce HTTPS connections. "
                           "Defaults to false."
        },
        #{
            module => site,
            key => hsts_maxage,
            type => integer,
            default => 17_280_000,
            description => "The maximum age in seconds for the Strict-Transport-Security header. "
                           "This is only useful if hsts is also set to true. Defaults to 17280000 seconds (200 days)."
        },
        #{
            module => site,
            key => hsts_include_subdomains,
            type => boolean,
            default => false,
            description => "If true, the Strict-Transport-Security header will include the 'includeSubDomains' directive. "
                           "This is only useful if hsts is also set to true. Defaults to false."
        },
        #{
            module => site,
            key => hsts_preload,
            type => boolean,
            default => false,
            description => "If true, the site will include the 'preload' directive in the Strict-Transport-Security header. "
                           "This is only useful if hsts is also set to true. Defaults to false."
        }
    ]).

-include_lib("zotonic_core/include/zotonic.hrl").

%% interface functions
-export([
    observe_content_types_dispatch/3,
    observe_edge_insert/2,
    observe_edge_delete/2,
    observe_media_stillimage/2,
    observe_media_update_done/2,
    observe_dispatch/2,
    observe_hierarchy_updated/2,
    manage_schema/2
]).

%% @doc Queue the source placeholder after uploads and extracted-preview updates.
observe_media_update_done(#media_update_done{action = delete}, _Context) -> ok;
observe_media_update_done(#media_update_done{id = Id}, Context) ->
    m_media_placeholder:queue(Id, Context).

%% @doc Add an extra content-type to the 'id' controller.
observe_content_types_dispatch(#content_types_dispatch{ id = _Id }, Acc, Context) ->
    {ContentTypes, _} = controller_api:content_types_provided(Context),
    Dispatch = lists:map(
        fun
            ({<<"application">>, <<"json">>, _} = CT) ->
                {CT, {api_rsc_export, []}};
            ({A, B, _} = CT) ->
                {CT, {api_rsc_export, [ {zotonic_http_accept, <<A/binary, $/, B/binary>>} ]}}
        end,
        ContentTypes),
    Dispatch ++ Acc.


%% @doc If an edge is inserted, then force a repivot of the subject
observe_edge_insert(#edge_insert{ subject_id=SubjectId }, Context) ->
    z_pivot_rsc:insert_queue(SubjectId, Context),
    ok.

%% @doc If an edge is deleted, then force a repivot of the subject
observe_edge_delete(#edge_delete{ subject_id=SubjectId }, Context) ->
    z_pivot_rsc:insert_queue(SubjectId, Context),
    ok.

%% @doc Return the filename of a still image to be used for image tags.
-spec observe_media_stillimage(term(), z:context()) ->
    undefined | {ok, file:filename_all()} | {ok, {filepath, file:filename_all(), file:filename_all()}}.
observe_media_stillimage(#media_stillimage{props=Props}, Context) ->
    case maps:get(<<"preview_filename">>, Props, undefined) of
        None when None =:= <<>>; None =:= undefined ->
            case maps:get(<<"mime">>, Props, undefined) of
                undefined -> undefined;
                [] -> undefined;
                <<>> -> undefined;
                Mime ->
                    case z_media_preview:can_generate_preview(Mime) of
                        true ->
                            %% Let media preview handle this.
                            undefined;
                        false ->
                            %% Serve an icon representing the mime type.
                            [ A, B ] = binary:split(Mime, <<"/">>),
                            Files = [
                                <<"images/mimeicons/", A/binary, $-, B/binary, ".png">>,
                                <<"images/mimeicons/", A/binary, ".png">>,
                                <<"images/mimeicons/application-octet-stream.png">>
                            ],
                            lists:foldl(
                                fun(F, undefined) ->
                                        case z_module_indexer:find(lib, F, Context) of
                                            {ok, #module_index{filepath=_File}} -> {ok, <<"lib/", F/binary>>};
                                            {error, enoent} -> undefined
                                        end;
                                   (_F, Result) ->
                                       Result
                                end,
                                undefined,
                                Files)
                    end
            end;
        PreviewFilename ->
            {ok, z_convert:to_list(PreviewFilename)}
    end.

%% @doc Check if there is a controller or template matching the path.
observe_dispatch(#dispatch{path=Path}, Context) ->
    EncodedPagePath = z_url:url_path_encode(Path),
    case m_rsc:page_path_to_id(EncodedPagePath, Context) of
        {ok, Id} ->
            maybe_page_path_language(Id, EncodedPagePath, Context);
        {redirect, Id} ->
            {ok, #dispatch_match{
                    mod=controller_redirect,
                    mod_opts=[{id, Id}, {is_permanent, true}]}};
        {error, _} ->
            SlashPath = case Path of
                <<>> -> <<"/">>;
                <<"/", _/binary>> -> Path;
                _ -> <<"/", Path/binary>>
            end,
            case filename:extension(SlashPath) of
                <<".tpl">> ->
                    undefined;
                _ ->
                    find_static_file(SlashPath, Context)
            end
    end.

maybe_page_path_language(Id, RequestedPagePath, Context) ->
    case m_req:get(raw_path, Context) of
        RequestedPagePath ->
            % This is the original request path - assume no language rewrite done
            case z_context:get_q(<<"z_language">>, Context) of
                undefined ->
                    % No language override in the URL
                    % Check the language matching the found page_path.
                    case m_rsc:p_no_acl(Id, <<"page_path">>, Context) of
                        #trans{ tr = Tr } ->
                            Langs = lists:filtermap(
                                fun
                                    ({Lang, P}) when P =:= RequestedPagePath -> {true, Lang};
                                    (_) -> false
                                end,
                                Tr),
                            if
                                Langs =:= [] ->
                                    {ok, Id};
                                true ->
                                    case lists:member(z_context:language(Context), Langs) of
                                        true -> {ok, Id};
                                        false ->
                                            % Select best language for the current context
                                            Lang = z_trans:lookup_fallback_language(Langs, Context),
                                            {ok, Id, [ {z_language, Lang} ]}
                                    end
                            end;
                        _ ->
                            {ok, Id}
                    end;
                _QLang ->
                    {ok, Id}
            end;
        _OtherPath ->
            % Assume language was in the URL and there was a rewrite for the language
            {ok, Id}
    end.


find_static_file(SlashPath, Context) ->
    Lang = z_convert:to_binary(z_context:language(Context)),
    Files = case last(SlashPath) of
        $/ ->
            [
                <<"static/", Lang/binary, SlashPath/binary, "index.tpl">>,
                <<"static", SlashPath/binary, "index.tpl">>
            ];
        _ ->
            [
                <<"static/", Lang/binary, SlashPath/binary, ".tpl">>,
                <<"static", SlashPath/binary, ".tpl">>,
                <<"static/", Lang/binary, SlashPath/binary>>,
                <<"static", SlashPath/binary>>,
                <<"static/", Lang/binary, SlashPath/binary, "/index.tpl">>,
                <<"static", SlashPath/binary, "/index.tpl">>
            ]
    end,
    find_static_files_first(Files, Context).

find_static_files_first([], _Context) ->
    undefined;
find_static_files_first([F|Fs], Context) ->
    case z_module_indexer:find(template, F, Context) of
        {ok, #module_index{ filepath = Filepath }} ->
            case filename:extension(F) of
                <<".tpl">> ->
                    {ok, #dispatch_match{
                        mod = controller_template,
                        mod_opts = [ {template, F} ],
                        bindings = []
                    }};
                _ ->
                    {ok, #dispatch_match{
                        mod = controller_static_pages,
                        mod_opts = [ {fullpath, Filepath} ],
                        bindings = []
                    }}
            end;
        {error, _} ->
            find_static_files_first(Fs, Context)
    end.

last(<<>>) -> $/;
last(Path) -> binary:last(Path).


observe_hierarchy_updated(#hierarchy_updated{ root_id = <<"$category">> }, Context) ->
    % Something changed to the category hierarchy - let m_category resync the pivot
    m_category:renumber(Context);
observe_hierarchy_updated(#hierarchy_updated{ root_id = _ }, _Context) ->
    ok.

manage_schema(_, _Context) ->
    #datamodel{
        categories = [
            {organization, undefined, #{
                <<"title">> => #trans{
                    tr =[
                        {en, <<"Organization">>},
                        {nl, <<"Organisatie">>}
                    ]}
            }}
        ]
    }.
