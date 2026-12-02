%% @copyright 2024-2026 Driebit BV
%% @doc Add a panel to the admin to manage the copyright and
%% attribution and provenance of resources.
%% @end

%% Copyright 2024-2026 Driebit BV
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

-module(mod_copyright).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "content_editor", "module", "copyright_and_licensing", "media_resource", "metadata"
    ]
}).
-moduledoc("
Module for copyright metadata, rights statements, attribution, and source provenance.

The admin panel manages `rights`, `rights_attribution`, `rights_year`,
`provenance_html`, and `provenance_url` on each resource. Attribution is the
credit line; provenance describes where the material came from, such as a
collection, archive reference, or publication.

In the resource editor, open **Settings & more** and expand **Rights, attribution
and provenance** to edit these fields.

![The expanded copyright admin panel with license, attribution, year, provenance editor, and source URL fields.](../priv/doc/admin-copyright.jpg)

`provenance_html` is optional rich text and supports the resource's languages.
Templates use the normal resource language fallback when a translation is missing.
`provenance_url` is an optional, language-independent link to the original source
record. The standard resource property handling sanitizes HTML and URLs.

Include `{% include \"_provenance.tpl\" id=id %}` to display source provenance.
It is separate from `_copyright.tpl` and has no site-wide default values.

On new image/PDF uploads, `observe_media_upload_rsc_props` uses retained canonical
media metadata to fill empty `rights_attribution`, `provenance_html`,
`provenance_url`, and `rights` properties. `mod_media_exif` normalizes IPTC/XMP
credit, source and license metadata and applies the configured retention policy
before this notification. The modules communicate through medium properties;
there is no direct dependency between them.

Only supported rights codes, exact short names, or URLs for the built-in license
and rights-statement lists populate `rights`. HTTP/HTTPS and trailing slashes are
normalized, but license versions are never changed. Unknown license/usage text
remains in medium metadata. Source URLs must use HTTP or HTTPS. Source text is
escaped into provenance HTML. Existing editorial values and replacement uploads
are preserved by default, and no copyright year is inferred. Replacement uploads
with `{media_metadata_update, true}` overwrite attribution, provenance and rights
only where usable retained metadata is present.

").

-mod_title("Copyright").
-mod_description("Add copyrights, attribution and provenance to resources").
-mod_prio(500).
-mod_config([
        #{
            key => rights,
            type => string,
            default => "CR",
            description => "The default copyrights for this site. Defaults to CR (All Rights Reserved)."
        },
        #{
            key => attribution,
            type => string,
            default => "",
            description => "The default copyright attribution for this site. Defaults to the title of the site."
        },
        #{
            key => year,
            type => integer,
            default => "",
            description => "The default copyright year for this site. Defaults to the current year."
        }
    ]).

-export([observe_media_upload_rsc_props/3]).
-include_lib("zotonic_core/include/zotonic.hrl").

%% Replacements import retained rights metadata only with explicit opt-in.
-spec observe_media_upload_rsc_props(Event, Props, Context) -> Updated when
    Event :: #media_upload_rsc_props{}, Props :: map(), Context :: z:context(), Updated :: map().
observe_media_upload_rsc_props(#media_upload_rsc_props{id = insert_rsc, mime = Mime, medium = Medium}, Props, _Context)
        when Mime =:= <<"application/pdf">>; binary_part(Mime, 0, 6) =:= <<"image/">> ->
    z_copyright_metadata:import(Medium, Props);
observe_media_upload_rsc_props(#media_upload_rsc_props{mime = Mime, medium = Medium, options = Options}, Props, _Context)
        when Mime =:= <<"application/pdf">>; binary_part(Mime, 0, 6) =:= <<"image/">> ->
    case proplists:get_value(media_metadata_update, Options, false) of
        true -> maps:merge(Props, z_copyright_metadata:import(Medium, #{}));
        _ -> Props
    end;
observe_media_upload_rsc_props(_, Props, _) -> Props.
