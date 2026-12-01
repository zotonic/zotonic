%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Configure uploaded media privacy settings.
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

-module(m_media_privacy).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "model", "configuration", "media_management", "metadata", "privacy"
    ]
}).
-moduledoc("
Read and save the site's uploaded media privacy policy. Administrators can
configure this policy under Configuration > Privacy > Uploaded media.

Read the validated settings map in a template:

```django
{% with m.media_privacy.settings as policy %}
    {% if policy.strip %}Metadata stripping is enabled.{% endif %}
{% endwith %}
```

The `settings` model path requires an editable administrator context, returning
`{error, eacces}` otherwise. Unknown paths return `{error, unknown_path}`. This
model has no write path; the administration form calls the Erlang API.

Settings use binary keys:

| Key | Values | Default |
| --- | --- | --- |
| `strip` | Boolean; strip embedded metadata from supported uploads | `false` |
| `retain` | `all`, `selected`, `none` | `all` |
| `fields` | List of selected metadata groups | `title`, `description`, `copyright`, `focus_point` |
| `location` | `exact`, `rounded`, `remove` | `exact` |
| `precision` | Decimal places for rounded coordinates, from 0 to 6 | `3` |
| `import_title`, `import_summary`, `import_body` | Boolean; import into empty resource fields | `true` |

Selectable groups are `title`, `description`, `creator`, `copyright`,
`capture_date`, `camera`, `location`, `focus_point`, `keywords`, `credit_source`,
and `license`. Keywords retain the complete keyword list. Credit/source keeps
credit text, source text and source URL; license keeps the license identifier or
URL, usage terms and rights-statement URL. With `mod_copyright` enabled, retained
credit/source and recognized licenses populate its properties on new media resources.
Focus point retention
keeps the EXIF subject area and the derived point used for cropping. Camera
retention includes make/model, lens information, focal length, aperture, shutter
speed, ISO, metering, flash and related exposure settings; serial numbers and
unique image identifiers are excluded. Retained location coordinates supply the
created media resource's GPS location unless editorial coordinates are supplied.
Retention controls stored metadata;
removing metadata from the uploaded file also requires `strip`. See
`mod_media_exif` for supported formats and stripping behavior.

From Erlang, `policy(Context)` returns `{ok, Settings}` or
`{error, metadata_privacy_config}`. It supplies defaults when configuration is
absent. This is an internal upload-policy read and does not check ACLs.

`save(Settings, Context)` requires an editable administrator context, validates
the supplied map, fills omitted keys with defaults, and stores the complete
policy atomically as JSON in `mod_media_exif.metadata_privacy`. It returns `ok`,
`{error, eacces}`, or a validation/storage error. To change one setting while
preserving the others, read the current policy first:

```erlang
{ok, Settings} = m_media_privacy:policy(Context),
m_media_privacy:save(Settings#{<<\"precision\">> => 2}, Context).
```

`from_form(Qs)` parses the administration form's binary-keyed proplist and
returns `{ok, Settings}` or `{error, metadata_privacy_config}`. It neither saves
settings nor checks permissions; the caller must use `save/2` to persist them.
").
-behaviour(zotonic_model).
-export([m_get/3, policy/1, save/2, from_form/1]).
-include_lib("zotonic_core/include/zotonic.hrl").

-spec m_get(list(binary()), zotonic_model:opt_msg(), z:context()) -> zotonic_model:return().
m_get([<<"settings">> | Rest], _Msg, Context) ->
    case z_acl:is_admin_editable(Context) of
        true -> case policy(Context) of {ok, P} -> {ok, {P, Rest}}; Error -> Error end;
        false -> {error, eacces}
    end;
m_get(_, _, _) -> {error, unknown_path}.

-spec policy(z:context()) -> {ok, map()} | {error, metadata_privacy_config}.
policy(Context) ->
    case m_config:get_value(mod_media_exif, metadata_privacy, Context) of
        undefined -> {ok, z_media_metadata_privacy:defaults()};
        <<>> -> {ok, z_media_metadata_privacy:defaults()};
        JSON ->
            try z_media_metadata_privacy:validate(z_json:decode(JSON))
            catch _:_ -> {error, metadata_privacy_config} end
    end.

-spec save(map(), z:context()) -> ok | {error, term()}.
save(Settings, Context) ->
    case z_acl:is_admin_editable(Context) of
        true ->
            case z_media_metadata_privacy:validate(Settings) of
                {ok, P} -> m_config:set_value(mod_media_exif, metadata_privacy, z_json:encode(P), Context);
                Error -> Error
            end;
        false -> {error, eacces}
    end.

%% Only explicit server-known form fields enter configuration; no atom creation.
-spec from_form(list()) -> {ok, map()} | {error, metadata_privacy_config}.
from_form(Qs) ->
    try
        Bools = maps:from_list([{K, proplists:get_value(K, Qs) =:= <<"1">>} ||
            K <- [<<"strip">>, <<"import_title">>, <<"import_summary">>, <<"import_body">>]]),
        z_media_metadata_privacy:validate(Bools#{
            <<"retain">> => proplists:get_value(<<"retain">>, Qs),
            <<"location">> => proplists:get_value(<<"location">>, Qs),
            <<"precision">> => z_convert:to_integer(proplists:get_value(<<"precision">>, Qs)),
            <<"fields">> => [F || F <- z_media_metadata_privacy:fields(),
                proplists:get_value(<<"field_", F/binary>>, Qs) =:= <<"1">>]
        })
    catch _:_ -> {error, metadata_privacy_config} end.
